# Figure-wise R analysis repository

This repository is organized figure by figure. Each figure folder contains:
- `analysis.R` — the R analysis/plotting script for that figure, derived from the provided source
- `data/README.md` — describes which underlying tables should be uploaded for that figure
## Figure folders
- `Figure_01C
- `Figure_02_
- `Figure_04a
- `Figure_04bc
- `Figure_04d
- `Figure_05
- `Figure_06a
- `Figure_06b
- `Figure_16c

## Figure export
`R/build_figure.R` contains a simple `build_figure()` function. Call it after analysis and plotting are complete. The function does not hard-code figure dimensions, resolution, or manuscript paths; those can be adjusted separately from analysis and figure layout.

## Data handling
Each figure's data should be uploaded to its own `data/` folder. Input filenames in the scripts are anonymized. Replace the generic relative paths with the local names of the uploaded files (or keep the generic aliases consistently).

## Notes
Some source sections contain overlapping/alternate versions of analyses; these are retained as separate figure scripts instead of silently merged. 