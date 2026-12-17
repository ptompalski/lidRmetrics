# Plan — additional forest structural complexity metrics

Status: **box dimension, multiscale occupied-box counts, optional ENL and standalone lacunarity in development**. The owner approved an ALS default for box sizes, asked to reuse the occupied grid for ENL and approved exposing per-scale counts from box dimension.
Primary plan: [PLAN.md](PLAN.md). Existing metric sets and default voxel semantics are outside this scope. Direct lasR integration is a separate future decision.

## 1. Motivation

Most lidRmetrics metrics describe the vertical distribution of returns. Existing rumple, voxel filling ratios and Lefsky canopy-volume classes add spatial information, but do not explicitly characterize how occupied space or gaps change across scales. New metrics could complement those measures in forest inventory, biodiversity, growth/productivity, disturbance and multitemporal ALS studies. The portable C++ kernels developed during the refactor should make these additions more efficient.

The initial motivation is Seidel (2018) [1]. That study introduces box dimension for individual TLS-derived trees; it does not introduce a complete new suite of metrics. It compares the index with conventional structural measurements from earlier studies: crown base height, height of maximum crown projection area, live crown ratio, crown length, crown surface area, crown volume, mean branch length and angle, and competition metrics including cumulative crown surface area. The paper reports differences among species, growing conditions and neighbourhood composition, and a positive association with one-year relative diameter increment in 23 beech trees. This is exploratory evidence of a structure–growth link, not proof of general predictive utility for ALS.

Crown cross-sectional profiles, crown volume and surface area may be useful at individual-tree scale; crown base and live crown ratio require defensible crown delineation. Branch metrics need sufficiently detailed point clouds, generally not conventional area-based ALS. Competition measures require neighbouring trees and are not simple standalone pixel metrics. These are lower priority than the occupancy-based metrics below.

## 2. Candidate metrics and priorities

| Priority | Metric | Proposed function | Effort | Status |
|---|---|---|---|---|
| 1 | Box-counting dimension | metrics_boxdim() | Low–medium | Implemented |
| 2 | Effective number of layers (ENL) | metrics_voxels(..., enl = TRUE) | Low | Optional ENL2 output |
| 3 | Multiscale voxel occupancy | metrics_boxdim(..., counts = TRUE) | Low | Optional per-scale counts |
| 4 | Lacunarity | metrics_lacunarity() | Medium–high | Standalone raw per-scale output |
| 5 | Height Gini coefficient | metrics_gini() | Low | Evaluate |
| 6 | Normalized rumple | TBD | Low once definition selected | Evaluate |
| 7 | Canopy entropy | metrics_canopyentropy() | Medium–high | Later |
| 8 | Crown cross-sectional profile | TBD | Medium | Individual trees; evaluate |
| 9 | Crown volume and surface area | TBD | Medium–high | Individual trees; evaluate |
| 10 | Stand structural complexity index (SSCI) | TBD | High | Lower priority; TLS viewing geometry |

All names, outputs and defaults are proposals. For candidates 5–10, perform a focused literature and existing-software review before committing to a definition; the table is not a finalized specification or an assertion of novelty. Compare added information against existing height entropy, VCI, LAD, canopy density, rumple and voxel metrics. Do not change sets 1–3; potentially introduce an opt-in metrics_complexity() combining approved metrics with shared calculations.

## 3. Box dimension (highest priority)

### Definition and evidence

The box-counting (Minkowski–Bouligand) dimension describes the rate at which the number of boxes intersecting an object grows as box size decreases. Ideal lines, planes and filled three-dimensional volumes have dimensions 1, 2 and 3 respectively. Trees are irregular and only partially fill space.

For cubic boxes of edge length r, count N(r), the number containing at least one retained point. Fit ordinary least squares with intercept:

    log(N(r)) = a + Db * log(1/r) + error

Db is the fitted slope. Changing units consistently changes the intercept, not the slope. With finite samples this is an empirical finite-scale estimate of sampled structure; a finite point set has mathematical limiting dimension zero. Do not imply that a fitted slope proves fractality or measures actual filled vegetation volume.

Published applications:

- Seidel (2018) [1]: illustrative 29.95 m beech tree, about 205,000 TLS returns, box edges from 30 m to 0.1 m, Db = 1.78.
- Seidel et al. (2020) [2]: 66 German 1-ha plots; normalized vegetation returns; initial 100 m cube, successive halving, 0.5 m lower cutoff; average density about 36 points/m² (13 pulses/m²). Important ALS-specific precedent.
- Deng et al. (2025) [3]: repeat UAV LiDAR on 482 forest biodiversity experiment plots; 30 m initial cube, successive halving, 0.5 m lower cutoff, density above 105.9 points/m². Links canopy structure and productivity; not evidence that these settings transfer to lower-density ALS.
- Capturing trends (2025) [4]: voxel proportion and box dimension sensitive to differences in density/sensor; gap fraction and Shannon entropy more consistent.
- Liu et al. (2022) [5]: cautions against treating individual-tree and stand-level dimensions as interchangeable or aggregating tree values as stand values. Investigates improved estimation using entropy and the problem of scaling between trees and stands.
- Reuter et al. (2026) [6]: comparison with canopy entropy, useful for understanding methodological differences.

### First implementation

```r
metrics_boxdim(
  x, y, z,
  box_sizes = c(2, 4, 8, 16),
  zmin = NA,
  origin = c(0, 0, 0)
)

lidR::pixel_metrics(las, ~metrics_boxdim(X, Y, Z, zmin = 2), res = 20)
```

Fit every supplied size with a common origin in metres. For the initial area-based default, a Megaplot trial compared 0.5–16, 1–16, 2–16 and 1–8 m at dyadic scales in 20 and 40 m cells. Nearly every retained return occupied its own 0.5 m box at full density. Of the four ranges, 2–16 m had the smallest median slope change in both 20 and 40 m cells after 50% thinning. Density effects remained substantial. This one-cloud result supports a starting default and warrants broader sensitivity testing. Adaptive bounding-cube scales remain a possible extension for trees.

The named scalar list contains `Db`, `Db_r2`, `Db_rmse`, `Db_nscales` and `Db_intercept`. The intercept uses the physical edge length in metres. RMSE divides the sum of squared log-count residuals by the number of fitted scales. Require at least three distinct sizes. An empty or all-filtered cloud returns zero fitted scales and `NA` fit statistics. Constant counts give a zero slope and RMSE and undefined R-squared. Section 5 describes the optional per-scale count outputs.

### Implementation

Use an independent R reference in tests with an explicit grid origin, floor-based voxel indices and unique occupied triples at each requested resolution. The grid is unbounded and each cube is half-open, inclusive at the lower face. The first implementation counts boxes independently at each scale and tests the fit against R's `lm()`.

For dyadic, consistently aligned, nested grids, compute occupied fine voxels once and map unique integer keys to parent cells using floor division; deduplicate at each coarser scale. This is exact only if grids share an origin and nesting/boundary convention. Existing lidRmetrics rounding-to-centre semantics cannot automatically be reused for nested floor-index grids; preserve legacy metrics unchanged and use a clearly specified occupancy mode for new metrics. Arbitrary scales require independent voxel counting or another validated exact algorithm. Use checked integer coordinates and overflow-safe keys, avoid dense 3D arrays, and keep C++ core independent of R. Do not count empty voxels for Db. No implicit point thinning, rotation or smoothing.

Use rTwig::box_dimension() [10] as a comparison where scale and origin conventions match; inspect source and licence before reuse (reference comparison does not require copying code).

### Interpretation and limitations

At fine scales occupied cells saturate near the number of unique sampled points and the slope can flatten; very coarse scales can also distort the fitted relationship. A high R² does not ensure valid scaling or comparable estimates. Sampling density, pulse density, scan angle, occlusion, leaf state, sensor type, filtering and noise, ground normalization, footprint and grid placement all affect the result. Db is not necessarily monotonic with ecological complexity for all stand configurations. Do not label unsampled voxels as confirmed empty vegetation. Evaluate direct plot-level estimates and individual-tree estimates separately.

## 4. Effective number of layers (ENL)

Ehbrecht et al. (2016) [7] use Hill-number diversity to quantify vertical vegetation structure from TLS; the inverse-Simpson version (order 2) is used in Seidel et al. (2020) [2]. For horizontal layers with occupancy mass m_i, let p_i = m_i / sum(m_i).

    ENL_0 = number of non-empty layers
    ENL_1 = exp(-sum(p_i * log(p_i)))   [sum over p_i > 0]
    ENL_2 = 1 / sum(p_i^2)

ENL_2 equals 1 for a single occupied layer and k for k equally occupied layers; it is a useful effective layer count rather than an arbitrary entropy scale. Consider exposing the three Hill orders, with order 2 as the primary metric. Distinguish occupancy-weighted ENL from return-count or LAD-weighted variants; these are different metrics. A voxel-based ALS adaptation should be explicitly labelled, not asserted identical to the original TLS method until the layer sampling and normalization protocol is replicated.

The first implementation adds `ENL2` to `metrics_voxels()` when `enl = TRUE`. Each horizontal row of the existing rounded grid is a layer of thickness `vox_size`, so the default 1 m voxels give 1 m layers. The denominator is all occupied voxels after the existing filter on rounded heights, and each occupied voxel counts once. Empty selections yield missing values when ENL is requested. Only order 2 is exposed. Comparing with zentropy, VCI, LAD and other voxel metrics across ALS acquisitions remains future work.

## 5. Multiscale occupancy

Set `counts = TRUE` in `metrics_boxdim()` to append one occupied-box count per distinct size in ascending order. The output names encode the edge length in metres, for example `Nbox_2m` and `Nbox_2.5m`. These are the counts used in the fit, with the same grid, origin and height filter. An empty or all-filtered cloud has zero occupied boxes at every size. Use a dense synthetic grid and independent floor-based grouping to verify counts.

Occupancy fractions remain a possible extension. They require an agreed denominator, such as a fixed plot footprint and height extent, a per-cloud bounding volume or a canopy-conditioned volume.

## 6. Lacunarity

Lacunarity captures how heterogeneous spatial gaps/occupancy are at a given scale; two patterns with similar fractal dimensions can have different lacunarity. Use the 3D gliding-box formulation of Allain & Cloitre (1991) [8], as implemented for forest point clouds in Smeds et al. (2025) [9]:

    Lambda(r) = E[M_r^2] / E[M_r]^2
              = 1 + Var_population(M_r) / E[M_r]^2

M_r is occupied voxel mass within each overlapping box of size r. Under uniform nonzero mass, Lambda = 1; greater variation raises the value. Empty windows must be included according to the chosen domain and boundary rule. Use population variance for this moment-ratio definition, and verify the exact convention of any external comparator. Define undefined zero-mean cases. Distinguish binary occupancy from return-density weights.

`metrics_lacunarity(x, y, z, vox_size, box_sizes, zmin = NA, origin = c(0, 0, 0), dimensions = NULL)` uses the same half-open voxel indexing as box dimension. The base voxel edge length is in metres, and window edge lengths are whole numbers of voxels. The stride is one voxel. Only windows fully inside the rectangular domain contribute. Empty windows contribute zero mass. By default the domain bounds the retained occupied voxels. With explicit dimensions, the origin is the lower domain corner, and points outside the domain are excluded. Fixed domains let plots and surveys include the same footprint and vertical extent.

The named scalar output contains one raw value per requested scale, such as `Lac_2vox`. Zero mean occupancy and windows larger than any domain dimension yield `NA`. An exact summed-volume grid gives constant-time mass queries and has a 256 MiB allocation limit for its padded array. Use the fixed-boundary raw output of `lacunr` [9] on an identical binary domain for reference comparisons. Footprint, height extent, terrain, occlusion and empty regions outside sampled domains can affect the result. Normalized lacunarity, periodic boundaries and curve summaries are possible extensions requiring separate decisions.

## 7. Canopy entropy (later)

Liu et al. (2022) [11] introduce a canopy entropy metric for multiplatform lidar that uses projected 2D kernel density estimates on XY, XZ and YZ, combined with a sampling-density bias mitigation procedure. Reuter et al. (2026) [6] compare it with Db.

For the XY projection, CE_xy = -integral integral p(x,y) log(p(x,y)) dx dy, with analogous terms for XZ and YZ; the combined index is:

    CE = sqrt(CE_xy^2 + CE_xz^2 + CE_yz^2)

This is not simply Shannon entropy of a 3D voxel histogram. Reproduce the original nearest-neighbour layer analysis, Mann–Kendall test/resampling scheme, KDE bandwidth, grid, integration and coordinate-unit conventions before naming an implementation as the published CE. A simpler voxel entropy would be a distinct candidate. Continuous density entropy depends on scale/units and bandwidth. Consider separate planar values and CE as named scalars, but do not finalize API until the method is independently replicated. Review the original full methods and any released code; quantify cost and robustness relative to simpler metrics. Do not claim sensor independence.

## 8. Testing, benchmarking and ALS research experiment

Separate computational correctness from sensitivity and ecological validity.

- Synthetic exact geometries: aligned dense lines, planes and filled cubes over appropriate finite scales (slopes near 1, 2 and 3), duplicates, negative XYZ, points on boundaries, translations/rotations, empty or all-filtered point clouds, constant coordinates, insufficient distinct scales. Include known clustered and dispersed patterns with identical Z distributions, simple layered clouds, and uniform/heterogeneous lacunarity examples. Check integer counts against brute force; compare regression to R lm(); test sparse/dyadic and independent counts against each other under identical grids.
- Real data: lidR Megaplot.laz and other redistributable fixtures; representative local boreal/temperate ALS tiles and segmented trees as available. Use TLS/UAV examples only when permitted; do not commit restricted data.
- Factorial design in stages: pixel sizes 10, 20, 25, 30, 50 and 100 m; densities 1, 5, 10, 25, 50 and 100 pts/m²; zmin NA, 0, 2 and 5 m; candidate dyadic scales and lower cutoffs; voxel sizes 0.25, 0.5, 1, 2 m where supported. Start with representative combinations. Use repeated random thinning at several target densities (fixed seeds), including pulse-preserving thinning when pulse identifiers are available; point and pulse thinning are not equivalent. Record actual post-filter density and scale range.
- Compare fixed and adaptive domains, grid origins (including offsets), orientations, acquisition geometry, terrain normalization, leaf-on/off and repeat surveys. Simulated thinning only tests density loss, not changes in visibility or sensor geometry. Use true multitemporal data to assess acquisition effects versus actual structural change.
- Plot scale-count curves and residuals, identify fine-scale saturation and coarse-scale effects, quantify bias, variance, rank stability and agreement across acquisitions. Report R² and RMSE as diagnostics, not evidence of density independence.
- Assess redundancy/correlation with existing metrics, added predictive value for inventory attributes or growth using independent/spatially blocked validation, and practical interpretability. Do not equate predictive gain with ecological validity.
- Record runtime, allocations, peak RSS, hardware, software, compiler, parameters and accuracy using the refactor's benchmark framework. Test single-threaded kernels and existing lidR parallel workflows; keep outputs and tests deterministic. Add reference citations in roxygen2 and vignettes; document scale/density limitations prominently.

## 9. Implementation checklist

- [ ] Gate: existing refactor complete and reviewed; owner authorizes this plan.
- [ ] Verify primary methods, reference implementations and licence/attribution; settle APIs, definitions and edge-case conventions.
- [x] Implement box dimension reference, synthetic tests, exact C++ kernel and R wrapper/shortcut; compare with rTwig where compatible.
- [x] Implement inverse-Simpson ENL with explicit occupancy and layer definitions, hand-computed tests and lidR integration.
- [x] Expose optional multiscale occupied-box counts from the existing fit and verify them against synthetic grids and lidR pixel metrics.
- [ ] Run ALS sensitivity and benchmark experiments for these initial metrics; document results and review defaults with owner.
- [x] Implement fixed-boundary lacunarity with a brute-force reference and a validated summed-volume kernel. Raw results matched `lacunr` exactly at 481 scales across 100 synthetic grids and at all four scales in 134 Megaplot pixels with retained returns. The other 22 pixels returned missing values. Tests cover the dense-grid limit, face inclusion and empty windows. Broader ALS sensitivity remains open.
- [ ] Review height Gini, normalized rumple and canopy entropy methods; prioritize on evidence. Crown metrics and SSCI remain optional.
- [ ] Consider opt-in metrics_complexity() only after standalone functions are stable; never expand sets 1–3 without an explicit compatibility decision.
- [ ] Complete tests, R CMD check, CI, roxygen docs, vignette, NEWS and performance report. Review release separately.

## 10. References and implementation resources

DOIs/links below were checked when preparing this plan. These are starting references, not an exhaustive systematic review. Before implementation, inspect full methods and supplements; some references were verified through abstracts/indexed material only.

1. Seidel, D. (2018). A holistic approach to determine tree structural complexity based on laser scanning data and fractal analysis. *Ecology and Evolution*, 8, 128–134. https://doi.org/10.1002/ece3.3661
2. Seidel et al. (2020). Deriving Stand Structural Complexity from Airborne Laser Scanning Data—What Does It Tell Us about a Forest? *Remote Sensing*, 12, 1854. https://doi.org/10.3390/rs12111854
3. Deng, X., et al. (2025). Forest biodiversity increases productivity via complementarity from greater canopy structural complexity. *PNAS*, 122, e2506750122. https://doi.org/10.1073/pnas.2506750122 (open full text: https://pmc.ncbi.nlm.nih.gov/articles/PMC12519217/)
4. Capturing trends in forest structural complexity development using laser scanning techniques (2025). *Trees, Forests and People*, 21, 100954. https://doi.org/10.1016/j.tfp.2025.100954 — particularly important for repeat ALS; verified title and findings via indexed highlights; retrieve full text for detailed protocol.
5. Liu, X., et al. (2022). Nonscalability of Fractal Dimension to Quantify Canopy Structural Complexity from Individual Trees to Forest Stands. *Journal of Remote Sensing*. https://doi.org/10.34133/remotesensing.0001
6. Reuter, T., et al. (2026). Comparing Two Novel LiDAR-Based Indices for Quantifying Forest Structural Complexity. *Ecology and Evolution*. https://doi.org/10.1002/ece3.73605
7. Ehbrecht, M., Schall, P., Juchheim, J., Ammer, C., & Seidel, D. (2016). Effective number of layers: A new measure for quantifying three-dimensional stand structure based on sampling with terrestrial LiDAR. *Forest Ecology and Management*. https://doi.org/10.1016/j.foreco.2016.09.003
8. Allain, C., & Cloitre, M. (1991). Characterizing the lacunarity of random and deterministic fractal sets. *Physical Review A*, 44, 3552–3558. https://doi.org/10.1103/PhysRevA.44.3552 (original reference identified via [9]).
9. Smeds et al. (2025). lacunr: Efficient 3D lacunarity for voxelized LiDAR data from forested ecosystems. *Methods in Ecology and Evolution*. https://doi.org/10.1111/2041-210X.70126 ; package: https://cran.r-project.org/package=lacunr ; source: https://github.com/ElliottSmeds/lacunr ; example data: https://doi.org/10.5281/zenodo.16116069
10. rTwig R package, box_dimension() documentation: https://aidanmorales.github.io/rTwig/reference/box_dimension.html ; vignette: https://cran.r-project.org/web/packages/rTwig/vignettes/Box-Dimension.html
11. Liu, X., et al. (2022). A novel entropy-based method to quantify forest canopy structural complexity from multiplatform lidar point clouds. *Remote Sensing of Environment*, article 113280. https://doi.org/10.1016/j.rse.2022.113280

## 11. Decision log

2026-12-12: owner confirmed sequence: finish existing code refactor first, then add new metrics. This plan captures the literature findings and candidate methods for later review. No implementation or change to the existing plan's scope is authorized. Proposed priorities and interfaces require confirmation when this work is activated.

2026-12-15: owner requested user-specified sizes and an ALS default for standalone box dimension. The first implementation uses 2, 4, 8 and 16 m after the Megaplot comparison described above. A source comparison with rTwig matched counts and slopes on 100 clouds using the same sizes and grid origin.

2026-12-16: owner requested integrating ENL into the voxel metric to avoid repeated voxelization. The first ALS adaptation uses the grid and cutoff of `metrics_voxels()` and exposes order 2 as an opt-in output.

2026-12-16: simplified the opt-in to `enl = TRUE`. Each horizontal voxel row is one ENL layer, with thickness set by `vox_size`.

2026-12-16: approved returning multiscale occupied-box counts from `metrics_boxdim(..., counts = TRUE)` using the counts already computed for the fit. Each requested scale gets a scalar output for use in lidR formulas.
