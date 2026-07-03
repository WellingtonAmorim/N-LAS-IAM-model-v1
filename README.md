# N-LAS-IAM — BoP-Constrained Growth + Climate Model

Replication code for the manuscript *[FULL PAPER TITLE]*, submitted to **Ecological Economics** ([AUTHORS], [YEAR]).

The model is a balance-of-payments-constrained growth model for a developing (Latin American) economy coupled with the K+S/DSK climate module (carbon cycle, ocean heat layers, temperature anomaly). It simulates the interaction between climate damages, sovereign risk (EMBI), the *original sin* of external indebtedness (OSIN), structural change toward green exports, and R&D-driven emission intensity over 2025–2100 (900 monthly periods).

> **Archived version:** [ZENODO DOI BADGE / LINK — create a GitHub release and mint the DOI via the GitHub–Zenodo integration]

## Repository structure

| File | Purpose |
|---|---|
| `FGV_CAIXA_DSK.R` | **Main driver.** Runs the three scenarios (Baseline, High and Low climate damage), the 500-run Monte Carlo ensemble, and generates all manuscript figures (`fig*.tiff`, saved to the repository root). |
| `roda_comparacao_GE1.R` | Model-comparison exercise: runs the manuscript model (`simulacao_GE1.R`) against the alternative-closure variant (`simulacao_revised.R`) under identical deterministic scenarios (seed = 42). Outputs to `comparacao_GE1/`. |
| `src/simulacao_GE1.R` | Model implementation following the manuscript equations (parameters, climate box, simulator). |
| `src/simulacao_revised.R` | Alternative variant (exchange-rate closure and stabilizing anchors) used in the comparison exercise. |
| `src/analises.R` | Monte Carlo engine, summary statistics, diagnostics. |
| `src/plots.R` | Plot theme and figure-generating functions. |

## Requirements

- **R ≥ 4.0**
- Packages: `ggplot2`, `dplyr`, `tidyr`, `scales`, `patchwork`

```r
install.packages(c("ggplot2", "dplyr", "tidyr", "scales", "patchwork"))
```

## How to reproduce the results

All scripts assume the working directory is the **repository root** (in RStudio, open the folder as a project or use *Session → Set Working Directory*).

**1. Manuscript scenarios, Monte Carlo and figures:**

```sh
Rscript FGV_CAIXA_DSK.R
```

Runs the deterministic scenarios and the Monte Carlo ensemble (`N_mc = 500` per scenario; adjust `N_mc` at the top of the script for a faster test run). Figures are written as `.tiff` files in the repository root.

**2. Model-comparison exercise:**

```sh
Rscript roda_comparacao_GE1.R
```

Deterministic (seed = 42), so results are exactly reproducible. Writes `tabela_terminal.csv`, sanity checks and overlay plots to `comparacao_GE1/`.

## Scenarios

| Scenario | Description |
|---|---|
| Baseline | Standard damage calibration (`d1_dam = 0.5`, `phi4 = 0.5`) |
| High climate damage | Damage sensitivity and climate–EMBI transmission doubled |
| Low climate damage | Damage sensitivity and transmission halved |

## Citation

If you use this code, please cite the paper:

> [AUTHORS] ([YEAR]). [TITLE]. *Ecological Economics*. [DOI]

## License

[Choose a license — MIT or GPL-3 are common for academic code — and add a `LICENSE` file.]
