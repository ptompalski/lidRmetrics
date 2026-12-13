# Measured refactor performance

These Windows results come from paired runs for the listed workloads. The
reports identify the commits, commands, inputs, package and compiler versions,
repetitions, allocation method and comparison tolerances. Each row compares
the candidate with that phase's baseline. The baselines differ across phases.

| Workload | Baseline median | Candidate median | Report |
| --- | ---: | ---: | --- |
| 2,000-point voxels at 1 m | 110 ms | 0.809 ms | [Phase 1 versus pinned R](PHASE1.md) |
| 40,000-point set 1 | 14.990 ms | 5.422 ms | [Phase 2 versus Phase 1](PHASE2.md) |
| Megaplot set 2 at 20 m | 453.0 ms | 208.3 ms | [Phase 3 versus Phase 2](PHASE3.md) |
| 40,000-point rumple with 1 m subcells | 7.12 ms | 2.58 ms | [Phase 5A versus Phase 4](PHASE5A.md) |
| Megaplot set 3 at 20 m | 1.084 s | 0.726 s | [Phase 5A versus Phase 4](PHASE5A.md) |
| 40,000-point set 3, first focused pair | 13.93 ms | 11.78 ms | [Phase 5B versus Phase 5A](PHASE5B.md) |
| 40,000-point default texture with 1 m cells | 26.48 ms | 0.49 ms | [Phase 6 versus Phase 5B](PHASE6.md) |
| Megaplot texture with 1 m CHM cells | 3.72 s | 2.55 s | [Phase 6 versus Phase 5B](PHASE6.md) |
| Megaplot texture with 0.25 m CHM cells | 5.71 s | 4.79 s | [Phase 6 versus Phase 5B](PHASE6.md) |
| Megaplot texture with 1 m CHM cells | 2.85 s | 0.36 s | [Phase 8 versus Phase 7](PHASE8.md) |
| Megaplot rumple with 0.25 m subcells | 599 ms | 391 ms | [Phase 8 versus Phase 7](PHASE8.md) |
| Megaplot set 3 with 0.25 m subcells | 915 ms | 684 ms | [Phase 8 versus Phase 7](PHASE8.md) |

The [Phase 0 report](BASELINE.md) describes the original R reference.
[Phase 4](PHASE4.md) compares integrated sets and catalog workloads against
both Phase 3 and the pinned R implementation. The catalog results varied
between runs. In [Phase 6](PHASE6.md), the completed build passed all 72
reference comparisons with a largest absolute difference of about
`3.53e-13`. Three isolated runs per build measured a drop in median peak
working set for 1 m Megaplot texture from 818.57 MiB to 715.86 MiB.

The [benchmark guide](README.md) gives commands for reproducing the tests
and comparing future builds on the same data and toolchain.
