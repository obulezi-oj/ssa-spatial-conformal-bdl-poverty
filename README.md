# Mapping the Margins of Error: Spatial Conformal Prediction and Bayesian Deep Learning for Equitable Poverty Estimation Across Sub-Saharan Africa

**Author:** Dr. O. J. Obulezi  
**Language:** R (with `torch` / LibTorch backend)

## Overview

This repository contains a fully reproducible R pipeline for uncertainty-aware, subnational poverty mapping across Sub-Saharan Africa (2010–2024). It integrates local Global Subnational Atlas of Poverty (GSAP) multi-year panels, spatial boundaries, and external attributes with live macroeconomic and satellite-derived wealth APIs. The workflow benchmarks seven predictive architectures, decomposes predictive variance into epistemic and aleatoric components, enforces distribution-free coverage equity via conformal prediction, evaluates spatial domain shift, and simulates SDG 1 social protection targeting.

Running the script automatically generates **35 CSV summary tables** and **35 high-resolution (300 DPI) publication figures**.

---

## Data Sources

### Local Inputs (Not Included in Repo)
Place the following files in your project root (or a subfolder—the script locates them recursively):
1. `AM26 - GSAP data.xlsx` — Multi-year subnational poverty panel (`Data 20XX` sheets)
2. `GSAP_AM26_{2010,2013,2019,2021,2023}.shp` (plus companion `.dbf`, `.shx`, `.prj` files) — Subnational administrative boundaries
3. `GSAP_lineup{2010,2013,2019,2021,2023}_external.dta` — External Stata lineup attributes

### Live APIs (Automatically Fetched & Cached)
Fetched via `jsonlite` (no `httr2`/`rlang` dependency conflicts) and cached in `data/01_ssa_api_cache/`:
1. **World Bank Indicators API (2010–2025):**
   - `EG.ELC.ACCS.ZS` — Electricity access (%)
   - `SP.RUR.TOTL.ZS` — Rural population share (%)
   - `NY.GDP.PCAP.KD` — GDP per capita (constant USD)
   - `SI.POV.DDAY` — Extreme poverty headcount (%)
2. **Humanitarian Data Exchange (HDX) CKAN API:**
   - Meta Relative Wealth Index (RWI) tile summaries across Sub-Saharan African countries

---

## Methodology & Pipeline Workflow

The script executes nine sequential steps (`set.seed(2026)` / `torch_manual_seed(2026)`):

1. **API Ingestion & Caching:** Downloads and imputes World Bank panel covariates and aggregates Meta RWI tiles to country summaries.
2. **Data Fusion & Splitting:** Harmonizes GSAP Excel panels, shapefile centroids (`sf_use_s2(FALSE)`), `.dta` attributes, and API data into a unified corpus, split **60% / 20% / 20%** (Train / Calibration / Test).
3. **Baselines, GAMLSS & Ablation Study:** Fits OLS, Elastic Net (`glmnet`), distributional GAMLSS ($\mu, \sigma$), Random Forest, Quantile Regression Forest (`ranger`), and a 5-way multi-modal feature ablation study.
4. **Bayesian Deep Learning (BDL):** Trains a 3-seed PyTorch heteroscedastic neural network (`BayesPovertyNet`: LayerNorm, GELU, Dropout) with AdamW and Gaussian NLL loss, performing 20 MC Dropout passes per model (60 total forward passes) to separate **epistemic** and **aleatoric** uncertainty.
5. **Spatial GP Residual Smoothing:** Smooths BDL residuals via a Gaussian Process GAM (`mgcv::gam(..., bs = "gp", k = 40)`) and evaluates spatial autocorrelation with global Moran's $I$ (`spdep`).
6. **Conformal Prediction Suite ($\alpha = 0.10$):** Computes **Global CP**, **Spatially-Weighted CP**, **Mondrian Region CP** (West, East, Central, Southern Africa), and **CQR** (QRF-based Conformalized Quantile Regression), scored using PICP, MPIW, Winkler Score, Gaussian CRPS, and Coverage Equity Gap.
7. **Explainability, Non-Stationarity & Policy Simulation:** Runs model-agnostic permutation importance and ALE curves (`iml`), adaptive bisquare Geographically Weighted Regression (`GWmodel`), Leave-One-Region-Out (LORO) spatial domain-shift CV, and an SDG 1 targeting simulation comparing deterministic point estimates against uncertainty-aware UCB ranking.
8. **Table Export:** Writes `Table_01_*.csv` through `Table_35_*.csv` to `ssa_conformal_bdl_outputs/tables/`.
9. **Figure Rendering:** Exports `Fig_01_*.png` through `Fig_35_*.png` (including the 6-panel master synthesis plate) at 300 DPI to `ssa_conformal_bdl_outputs/figures/`.

---

## Requirements & Installation

- **R** (>= 4.2 recommended)
- **Required CRAN packages** (auto-installed if missing):
  `tidyverse`, `jsonlite`, `data.table`, `readxl`, `haven`, `janitor`, `sf`, `ranger`, `glmnet`, `mgcv`, `gamlss`, `torch`, `spdep`, `iml`, `sp`, `GWmodel`, `patchwork`, `ggsci`, `scales`, `viridis`, `Metrics`
- **LibTorch backend:** Automatically installed on first run via `torch::install_torch()` if not already present.

---

## Usage

1. Clone this repository:
   ```bash
   git clone [https://github.com/](https://github.com/)<your-username>/ssa-spatial-conformal-bdl-poverty.git
   cd ssa-spatial-conformal-bdl-poverty
   ```
2. Place the local GSAP files (`.xlsx`, `.shp`, `.dta`) inside the project directory.
3. Open `"script for mapping poverty in Africa.R"` and update `project_dir` (line 20) to match your local working directory.
4. Run the pipeline:
   ```r
   source("script for mapping poverty in Africa.R")
   ```

---

## Output Structure

```text
├── data/
│   └── 01_ssa_api_cache/
│       ├── wb_ssa_macro_2010_2025.csv
│       ├── hdx_meta_rwi_ssa_summary.csv
│       └── ssa_fused_modeling_corpus.csv
└── ssa_conformal_bdl_outputs/
    ├── tables/    # Table_01 to Table_35 (CSV)
    └── figures/   # Fig_01 to Fig_35 (300 DPI PNG)
```

---

## Notes
- The script disables S2 spherical geometry (`sf::sf_use_s2(FALSE)`) and applies planar buffering (`st_buffer(..., 0)`) to avoid self-intersection errors when computing centroids from GSAP shapefiles.
- `httr2` is intentionally omitted in favor of `jsonlite` to prevent Windows `rlang.dll` file-lock issues.

## Citation
If you use this code in your research, please cite:
> Obulezi, O. J. (2026). *Mapping the Margins of Error Using Spatial Conformal Prediction and Bayesian Deep Learning for Equitable Poverty Estimation Across Sub-Saharan Africa*. GitHub repository.
````[cite: 36]
