# Image Segmentation via Spectral Clustering and Linear Spectral Clustering

STAT 4060J final project (SJTU, Fall 2026) — Ferdinand Brausewetter, Marie Carlander, Pierre Dessauw.

We implement normalized spectral clustering on pixel graphs and Linear Spectral
Clustering (LSC) superpixels from scratch in R, compare them in segmentation
quality, runtime and storage, and present the results in a Shiny dashboard.

## Structure

```
R/                  Algorithms and shared helpers (all .R files here are sourced)
  spectral.R                            Spectral clustering (segment_spectral)
  lsc.R                                 LSC superpixels (segment_lsc)
  io.R                                  Image loading and downscaling (load_img)
  plot.R                                Boundary / mean-colour plots, figure grids
  benchmark.R                           Timing and storage estimates (run_timed, storage_estimate)
  *.Rmd                                 Original development notebooks for both algorithms
app/app.R           Shiny dashboard
experiments/        One script per experiment
data/images/        Data set - images used in experiments
figures/            Figures used in the report
results/            Saved experiment results (.rds / .csv)
```

Both segmentation functions take an RGB image array (H x W x 3, values in [0,1])
and return an H x W matrix of segment labels.

## Requirements

R 4.6 with the packages:

```r
install.packages(c("jpeg", "png", "colorspace", "ggplot2", "shiny", "shinythemes"))
```

## Usage

Run everything from the project root (the folder containing this README).

**Dashboard**

```r
shiny::runApp("app")
```

**Experiments**

| Script | Output | Runtime |
|---|---|---|
| `experiments/exp_compare.R` | `figures/fig_compare.png`, `results/compare.rds` | ~1 min |
| `experiments/exp_sweeps.R`  | `figures/fig_K.png`, `figures/fig_ratio.png`, `results/sweep_*.rds` | ~1 min |
| `experiments/exp_runtime.R` | `figures/fig_runtime.png`, `results/runtime*.{rds,csv}` | 10+ min |

```r
source("experiments/exp_compare.R")
```

`exp_runtime.R` also produces the data shown in the dashboard's Performance tab.

## Data

`data/images/` contains three photographs taken by the authors (iPhone 16 Pro,
Oct 2026) and one stock photograph (123RF, image ID 70167899) used to run experiments on.
