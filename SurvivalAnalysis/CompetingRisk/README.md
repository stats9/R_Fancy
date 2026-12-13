# Doubly robust lower predictive bounds under competing risks

Reproduction code for H. Ezzatabadipour and R. Delino, *Doubly robust calibration of lower predictive bounds for a cause-specific event time under competing risks*.

Everything is in one script:

```sh
Rscript cr_all.R 4      # 4 = number of cores; about 50 minutes
```

or `source("cr_all.R")` in a fresh R session.

**Requirements:** R (≥ 4.2) with cairo support, `survival` and `randomForestSRC`. The paper used R 4.6.0, survival 3.8-6 and randomForestSRC 3.10.0 on Windows 11.

**Output** (folder `out_cr/`):

| Files | In the paper |
|---|---|
| `summary_main.csv`, `figs/Fig1` | Table 1, Figure 1 |
| `summary_nsweep.csv`, `figs/Fig2` | Figure 2 |
| `summary_rf.csv`, `figs/Fig4` | Scenario S6, appendix figure |
| `app_mgus2_alpha*.rds`, `figs/Fig3` | Section 6, Figure 3, Table 2 |
| `ALL_RESULTS.txt` | all printed results, including the appendix table, and `sessionInfo()` |

Every replication and data split has its own seed, so results do not depend on the number of cores. The application uses the `mgus2` data of the `survival` package.
