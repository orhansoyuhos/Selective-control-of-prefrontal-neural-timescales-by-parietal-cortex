# Selective control of prefrontal neural timescales by parietal cortex

<p align="center">
  <img src="required_packages.PNG" width="600"/>
</p>

This repository contains the R code used to perform all statistical analyses and generate all figures for the manuscript listed below. An executable version of this code with all data is also available on Code Ocean.

## Citation

> Soyuhos, O., Zirnsak, M., Chaudhuri, R., & Chen, X. (2026). Selective control of prefrontal neural timescales by parietal cortex. *Nature Communications*. https://doi.org/10.1038/s41467-026-70326-1

## Code Ocean

A fully reproducible, executable capsule (including all data) is available at:
https://codeocean.com/capsule/0814945/tree/v2

## Repository Structure

```
├── R_code.Rmd                  # Main script — run this to reproduce all figures
└── helper_fun/
    ├── 01_core_utilities/      # Spike data loading, plot themes, utilities
    ├── 02_timescale_analysis/  # Tau estimation (exponential decay fitting), categorization
    ├── 03_regression_analysis/ # Robust regression (RLM), permutation tests, AV plots
    ├── 04_decoding_analysis/   # SVM-based neuron-dropping decoding pipeline
    ├── 05_statistical_analysis/# Wilcoxon tests, bootstrap CIs, effect sizes
    └── 06_plotting/            # All figure-generating functions
```

## Data

The data required to run this code are available on Code Ocean (link above). Place the data files in a `data/` directory alongside the code. The following files are required:

| File | Description |
|------|-------------|
| `df_neurons.csv` | Per-neuron metadata: timescale values (tau), visual indices, monkey ID, channel |
| `ac_control.csv` | Autocorrelation matrices — control condition (neurons × time lags) |
| `ac_inact.csv` | Autocorrelation matrices — inactivation condition |
| `spikeData_InOut.json` | Spike counts sorted by In-RF vs. Out-RF stimulus position |
| `spikeData_loc.json` | Spike counts sorted by stimulus location (4 locations) |
| `data/decodingResults/` | Pre-computed decoding results (see note below) |

**Note on decoding analyses:** The SVM neuron-dropping decoding (Figures 3, 5, S9, S12) is computationally intensive. By default the script loads pre-computed results (`run_analysis <- FALSE`). To rerun from scratch, set these flags to `TRUE` in the relevant code chunks.

## Requirements

- R (v4.0.0 or later)
- RStudio (recommended)

### R Packages

```r
install.packages(c(
  "boot", "broom", "car", "cowplot", "cramer", "dplyr", "e1071",
  "ggplot2", "ggbeeswarm", "ggnewscale", "ggsignif", "grid", "gt",
  "jsonlite", "knitr", "MASS", "minpack.lm", "multimode", "parallel",
  "patchwork", "pbapply", "png", "rstudioapi", "readr", "stats",
  "stringr", "svglite", "tibble", "webshot2", "tidyr"
))
```

## How to Run

1. Clone this repository.
2. Download the data from [Code Ocean](https://codeocean.com/capsule/0814945/tree/v2) and place it in a `data/` directory at the same level as `R_code.Rmd`.
3. Open `R_code.Rmd` in RStudio and update the `capsule_path` variable in the "Directories" chunk to point to your local root directory.
4. Knit or run the script chunk by chunk. Figures are saved to a `figures/` directory.
