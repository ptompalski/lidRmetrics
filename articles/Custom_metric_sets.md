# Custom metric sets

``` r

library(lidR)
library(lidRmetrics)
```

The lidRmetrics package is designed to provide a collection of functions
for calculating point cloud metrics. Each function is specialized in
computing metrics that characterize a specific aspect of the point cloud
structure. This modular approach allows users to select and combine
functions to create a custom set of metrics tailored to their specific
needs.

The package includes three sets of predefined metrics, but users are
encouraged to develop their own. The following examples demonstrate how
to do this.

The exported formulas `.metrics_set1`, `.metrics_set2`, and
`.metrics_set3` use their respective function’s defaults. Use a formula
with a function call to customize arguments. A `zmin` cutoff in a height
metric such as
[`metrics_basic()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_basic.md)
or
[`metrics_percentiles()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_percentiles.md)
keeps heights strictly above the cutoff. In
[`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md),
the voxel component applies the cutoff after rounding heights and the
rumple component uses the full cloud. The `metrics_sets` help page lists
each component and its arguments.

We’ll begin with a simple example by combining metrics_basic() and
metrics_percentiles():

``` r

my_metric_set <- function(z) {
  
  m_basic   <- lidRmetrics::metrics_basic(z=z)
  m_prctls  <- lidRmetrics::metrics_percentiles(z=z)
  
  m <- c(m_basic, m_prctls)
  
  return(m)
}
```

It’s important to note that each function is explicitly called with the
lidRmetrics package prefix. This practice is crucial when processing
data on multiple cores using the future package.

Let’s test the function and examine the outputs:

``` r

LASfile <- system.file("extdata", "Megaplot.laz", package="lidR")
las <- readLAS(LASfile, select = "*")
```

``` r


my_metrics <- pixel_metrics(las, ~my_metric_set(Z), res = 20)

head(as.data.frame(my_metrics),1)
#>     n zmax zmin  zmean     zvar      zsd      zcv      zskew    zkurt zq1   zq5
#> 1 215   22    0 12.328 49.89655 7.063749 57.29842 -0.4854592 1.756451   0 0.178
#>   zq10 zq15  zq20  zq25  zq30   zq35   zq40   zq45  zq50   zq55   zq60   zq65
#> 1 1.34 3.21 3.784 4.745 6.658 10.693 12.368 13.649 14.66 15.561 16.764 17.512
#>     zq70   zq75   zq80   zq85   zq90   zq95    zq99
#> 1 17.738 18.225 18.672 19.048 19.704 21.029 21.9334
```

Now, let’s consider a more complex scenario. Suppose we want to
calculate metrics_basic() and metrics_percentiles(), but for each
metric, we want to consider two different scenarios: with and without a
height cutoff of 2 meters (zmin). We can easily adapt the previous
function to calculate both variants of each metric:

``` r


my_metric_set <- function(z) {
  
  # set the height threshold
  zmin <- 2
  
  # define the text that will be appended to metric names calculated with height threshold. This is to avoid duplicated metric names.
  zmin_label <- paste0(".above",zmin)
  
  # metrics_basic without height threshold
  m_basic   <- lidRmetrics::metrics_basic(z=z)
  
  # metrics_basic with height threshold. To make metric names unique, `zmin_label` is appended.
  m_basic_2   <- lidRmetrics::metrics_basic(z=z, zmin=zmin)
  names(m_basic_2) <- paste0(names(m_basic_2),zmin_label)
  
  # the same for metrics_percentiles
  m_prctls  <- lidRmetrics::metrics_percentiles(z=z)
  m_prctls_2  <- lidRmetrics::metrics_percentiles(z=z, zmin=zmin)
  names(m_prctls_2) <- paste0(names(m_prctls_2),zmin_label)
  
  m <- c(m_basic, m_prctls, m_basic_2, m_prctls_2)
  return(m)
}
```

The output of the function above will look as follows:

``` r

head(as.data.frame(my_metrics),1)
#>     n zmax zmin  zmean     zvar      zsd      zcv      zskew    zkurt zq1   zq5
#> 1 215   22    0 12.328 49.89655 7.063749 57.29842 -0.4854592 1.756451   0 0.178
#>   zq10 zq15  zq20  zq25  zq30   zq35   zq40   zq45  zq50   zq55   zq60   zq65
#> 1 1.34 3.21 3.784 4.745 6.658 10.693 12.368 13.649 14.66 15.561 16.764 17.512
#>     zq70   zq75   zq80   zq85   zq90   zq95    zq99 n.above2 zmax.above2
#> 1 17.738 18.225 18.672 19.048 19.704 21.029 21.9334      190          22
#>   zmin.above2 zmean.above2 zvar.above2 zsd.above2 zcv.above2 zskew.above2
#> 1        2.02     13.88742    35.42876   5.952206   42.86041   -0.6709472
#>   zkurt.above2 zq1.above2 zq5.above2 zq10.above2 zq15.above2 zq20.above2
#> 1     2.114684     2.0389       3.26       3.894      4.7285       6.088
#>   zq25.above2 zq30.above2 zq35.above2 zq40.above2 zq45.above2 zq50.above2
#> 1     10.0225      11.684     13.1725      13.818     15.0515       15.87
#>   zq55.above2 zq60.above2 zq65.above2 zq70.above2 zq75.above2 zq80.above2
#> 1     16.8795      17.426     17.6985      18.082     18.4225       18.74
#>   zq85.above2 zq90.above2 zq95.above2 zq99.above2
#> 1     19.1765      20.406     21.1955     21.9611
```

Finally, metrics can be calculated for different echo types (e.g., for
first returns only, for all returns, etc.). This can be achieved using
the built-in functionality of the lidR package:

``` r

my_metrics <- pixel_metrics(las, ~my_metric_set(Z), res = 20, by_echo = c("first", "all"))
```

The output will include the results of metrics_basic() and
metrics_percentiles(), calculated for the following scenarios: all
returns with no height threshold, all returns above 2 meters, first
returns only with no height threshold, and finally, first returns above
2 meters. Since point cloud subsetting is performed during metric
calculation, it is important to avoid applying any filtering when
loading the point cloud data or creating the catalog.

``` r

head(as.data.frame(my_metrics),1)
#>     n zmax zmin  zmean     zvar      zsd      zcv      zskew    zkurt zq1   zq5
#> 1 215   22    0 12.328 49.89655 7.063749 57.29842 -0.4854592 1.756451   0 0.178
#>   zq10 zq15  zq20  zq25  zq30   zq35   zq40   zq45  zq50   zq55   zq60   zq65
#> 1 1.34 3.21 3.784 4.745 6.658 10.693 12.368 13.649 14.66 15.561 16.764 17.512
#>     zq70   zq75   zq80   zq85   zq90   zq95    zq99 n.above2 zmax.above2
#> 1 17.738 18.225 18.672 19.048 19.704 21.029 21.9334      190          22
#>   zmin.above2 zmean.above2 zvar.above2 zsd.above2 zcv.above2 zskew.above2
#> 1        2.02     13.88742    35.42876   5.952206   42.86041   -0.6709472
#>   zkurt.above2 zq1.above2 zq5.above2 zq10.above2 zq15.above2 zq20.above2
#> 1     2.114684     2.0389       3.26       3.894      4.7285       6.088
#>   zq25.above2 zq30.above2 zq35.above2 zq40.above2 zq45.above2 zq50.above2
#> 1     10.0225      11.684     13.1725      13.818     15.0515       15.87
#>   zq55.above2 zq60.above2 zq65.above2 zq70.above2 zq75.above2 zq80.above2
#> 1     16.8795      17.426     17.6985      18.082     18.4225       18.74
#>   zq85.above2 zq90.above2 zq95.above2 zq99.above2 n.first zmax.first zmin.first
#> 1     19.1765      20.406     21.1955     21.9611     130         22        0.7
#>   zmean.first zvar.first zsd.first zcv.first zskew.first zkurt.first zq1.first
#> 1    16.02069   26.02263  5.101239  31.84156   -1.530577    4.653931     1.097
#>   zq5.first zq10.first zq15.first zq20.first zq25.first zq30.first zq35.first
#> 1    3.6525      6.081     12.534     13.788     14.685     15.377    16.3565
#>   zq40.first zq45.first zq50.first zq55.first zq60.first zq65.first zq70.first
#> 1     17.004     17.511      17.64     17.869      18.13    18.3655       18.7
#>   zq75.first zq80.first zq85.first zq90.first zq95.first zq99.first
#> 1    19.0125      19.22    20.3165     20.895    21.5815    21.9671
#>   n.above2.first zmax.above2.first zmin.above2.first zmean.above2.first
#> 1            128                22              2.02           16.25992
#>   zvar.above2.first zsd.above2.first zcv.above2.first zskew.above2.first
#> 1          22.68315         4.762683         29.29093          -1.536635
#>   zkurt.above2.first zq1.above2.first zq5.above2.first zq10.above2.first
#> 1           4.821897            2.408            4.093              9.76
#>   zq15.above2.first zq20.above2.first zq25.above2.first zq30.above2.first
#> 1           12.7385            13.998           14.9775            15.434
#>   zq35.above2.first zq40.above2.first zq45.above2.first zq50.above2.first
#> 1            16.486             17.02             17.53            17.675
#>   zq55.above2.first zq60.above2.first zq65.above2.first zq70.above2.first
#> 1             17.87             18.17           18.4085              18.7
#>   zq75.above2.first zq80.above2.first zq85.above2.first zq90.above2.first
#> 1            19.035             19.24           20.3795            20.905
#>   zq95.above2.first zq99.above2.first
#> 1           21.5945           21.9673
```
