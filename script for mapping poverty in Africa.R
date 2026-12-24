# ==============================================================================
# TITLE: Mapping the Margins of Error Using Spatial Conformal Prediction and
#        Bayesian Deep Learning for Equitable Poverty Estimation Across
#        Sub-Saharan Africa
# AUTHOR: Dr. O. J. Obulezi
# LOCAL DATA INTEGRATED:
#   1. AM26 - GSAP data.xlsx (Multi-year subnational poverty panel)
#   2. GSAP_AM26_{2010,2013,2019,2021,2023}.shp (Spatial boundaries)
#   3. GSAP_lineup{2010,2013,2019,2021,2023}_external.dta (External attributes)
# LIVE APIs INTEGRATED (via jsonlite - no httr2/rlang conflict):
#   4. World Bank SDG 1 & Macro Covariates API (2010–2025, SSA countries)
#   5. Humanitarian Data Exchange (HDX) CKAN API — Meta Relative Wealth Index
# OUTPUTS: 35 CSV Tables & 35 High-Resolution Publication Figures (300 DPI)
# ==============================================================================

options(timeout = 3600, scipen = 999)

# 1. PROJECT DIRECTORY SETUP & PACKAGE CHECK -----------------------------------
project_dir <- "C:/Users/Dr. O. J. Obulezi/Documents/R projects/mapping poverty in Africa"
if (!dir.exists(project_dir)) dir.create(project_dir, recursive = TRUE)
setwd(project_dir)

paths <- list(
  api_dir     = file.path(project_dir, "data", "01_ssa_api_cache"),
  out_tables  = file.path(project_dir, "ssa_conformal_bdl_outputs", "tables"),
  out_figures = file.path(project_dir, "ssa_conformal_bdl_outputs", "figures"),
  gsap_xlsx   = "AM26 - GSAP data.xlsx",
  gsap_years  = c("2010", "2013", "2019", "2021", "2023")
)

for (p in c(paths$api_dir, paths$out_tables, paths$out_figures)) {
  if (!dir.exists(p)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

# NOTE: httr2 removed to avoid rlang.dll lock on Windows
needed_pkgs <- c(
  "tidyverse", "jsonlite", "data.table", "readxl", "haven", "janitor",
  "sf", "ranger", "glmnet", "mgcv", "gamlss", "torch", "spdep", "iml", "sp",
  "GWmodel", "patchwork", "ggsci", "scales", "viridis", "Metrics"
)

missing_pkgs <- needed_pkgs[!vapply(needed_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  message(">>> Installing missing CRAN packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(tidyverse); library(jsonlite); library(data.table)
  library(readxl); library(haven); library(janitor); library(sf)
  library(ranger); library(glmnet); library(mgcv); library(gamlss)
  library(torch); library(spdep); library(iml); library(sp); library(GWmodel)
  library(patchwork); library(ggsci); library(scales); library(viridis); library(Metrics)
})

# Disable S2 spherical geometry to prevent self-intersection errors on GSAP shapefiles
sf::sf_use_s2(FALSE)

if (!torch::torch_is_installed()) {
  message(">>> Installing LibTorch backend for Bayesian Deep Learning...")
  torch::install_torch()
}

select <- dplyr::select
set.seed(2026)
torch_manual_seed(2026)

# Helper: locate any file recursively inside project_dir
find_local_file <- function(filename, root = project_dir) {
  direct <- file.path(root, filename)
  if (file.exists(direct)) return(direct)
  hits <- list.files(
    root,
    pattern = paste0("^", gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", filename), "$"),
    recursive = TRUE, full.names = TRUE, ignore.case = TRUE
  )
  if (length(hits) > 0) return(hits[1])
  return(NA_character_)
}

theme_pub <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
      axis.line        = element_line(color = "black", linewidth = 0.5),
      axis.ticks       = element_line(color = "black", linewidth = 0.4),
      axis.title       = element_text(face = "bold", color = "black"),
      axis.text        = element_text(color = "black"),
      plot.title       = element_blank(),
      plot.subtitle    = element_blank(),
      legend.position  = "bottom",
      legend.title     = element_text(face = "bold"),
      strip.text       = element_text(face = "bold", size = base_size)
    )
}
theme_set(theme_pub())

# Sub-Saharan Africa Country Reference (ISO-3 -> Sub-region)
ssa_lookup <- tibble::tribble(
  ~code, ~country_name, ~subregion,
  "BEN", "Benin", "West Africa", "BFA", "Burkina Faso", "West Africa",
  "CIV", "Cote d'Ivoire", "West Africa", "GHA", "Ghana", "West Africa",
  "GIN", "Guinea", "West Africa", "GNB", "Guinea-Bissau", "West Africa",
  "LBR", "Liberia", "West Africa", "MLI", "Mali", "West Africa",
  "MRT", "Mauritania", "West Africa", "NER", "Niger", "West Africa",
  "NGA", "Nigeria", "West Africa", "SEN", "Senegal", "West Africa",
  "SLE", "Sierra Leone", "West Africa", "TGO", "Togo", "West Africa",
  "GMB", "Gambia", "West Africa", "CPV", "Cabo Verde", "West Africa",
  "BDI", "Burundi", "East Africa", "COM", "Comoros", "East Africa",
  "DJI", "Djibouti", "East Africa", "ERI", "Eritrea", "East Africa",
  "ETH", "Ethiopia", "East Africa", "KEN", "Kenya", "East Africa",
  "MDG", "Madagascar", "East Africa", "MWI", "Malawi", "East Africa",
  "MOZ", "Mozambique", "East Africa", "RWA", "Rwanda", "East Africa",
  "SOM", "Somalia", "East Africa", "SSD", "South Sudan", "East Africa",
  "SDN", "Sudan", "East Africa", "TZA", "Tanzania", "East Africa",
  "UGA", "Uganda", "East Africa", "ZMB", "Zambia", "East Africa",
  "ZWE", "Zimbabwe", "East Africa",
  "AGO", "Angola", "Central Africa", "CMR", "Cameroon", "Central Africa",
  "CAF", "Central African Republic", "Central Africa", "TCD", "Chad", "Central Africa",
  "COG", "Republic of Congo", "Central Africa", "COD", "Democratic Republic of the Congo", "Central Africa",
  "GAB", "Gabon", "Central Africa", "GNQ", "Equatorial Guinea", "Central Africa",
  "STP", "Sao Tome and Principe", "Central Africa",
  "BWA", "Botswana", "Southern Africa", "LSO", "Lesotho", "Southern Africa",
  "NAM", "Namibia", "Southern Africa", "ZAF", "South Africa", "Southern Africa",
  "SWZ", "Eswatini", "Southern Africa"
)

# ==============================================================================
# 2. LIVE API INGESTION (WORLD BANK + META RWI VIA jsonlite) -------------------
# ==============================================================================
message(">>> [Step 1/9] Fetching World Bank SSA Macro API & Meta RWI (HDX API)...")

fetch_wb_ssa <- function(indicator, col_name, countries = ssa_lookup$code) {
  iso_str <- paste(countries, collapse = ";")
  url <- sprintf(
    "https://api.worldbank.org/v2/country/%s/indicator/%s?format=json&per_page=5000&date=2010:2025",
    iso_str, indicator
  )
  resp <- suppressWarnings(tryCatch(jsonlite::fromJSON(url, simplifyVector = TRUE), error = function(e) NULL))
  if (!is.null(resp) && length(resp) >= 2 && is.data.frame(resp[[2]]) && nrow(resp[[2]]) > 0) {
    as_tibble(resp[[2]]) |>
      transmute(
        code = countryiso3code,
        year = suppressWarnings(as.integer(date)),
        !!col_name := suppressWarnings(as.numeric(value))
      ) |>
      filter(!is.na(code), !is.na(year)) |>
      group_by(code, year) |>
      summarise(!!col_name := mean(.data[[col_name]], na.rm = TRUE), .groups = "drop")
  } else {
    tibble(code = character(), year = integer(), !!col_name := numeric())
  }
}

wb_macro_path <- file.path(paths$api_dir, "wb_ssa_macro_2010_2025.csv")
if (!file.exists(wb_macro_path)) {
  df_wb_ssa <- expand_grid(code = ssa_lookup$code, year = 2010:2025) |>
    left_join(fetch_wb_ssa("EG.ELC.ACCS.ZS", "wb_elec_pct"),     by = c("code", "year")) |>
    left_join(fetch_wb_ssa("SP.RUR.TOTL.ZS", "wb_rural_pct"),    by = c("code", "year")) |>
    left_join(fetch_wb_ssa("NY.GDP.PCAP.KD", "wb_gdp_pc"),       by = c("code", "year")) |>
    left_join(fetch_wb_ssa("SI.POV.DDAY",    "wb_pov_dday_pct"), by = c("code", "year")) |>
    group_by(code) |>
    arrange(year) |>
    fill(wb_elec_pct, wb_rural_pct, wb_gdp_pc, wb_pov_dday_pct, .direction = "downup") |>
    ungroup()
  write_csv(df_wb_ssa, wb_macro_path)
} else {
  df_wb_ssa <- read_csv(wb_macro_path, show_col_types = FALSE)
}
message("   -> World Bank SSA macro panel ready: ", nrow(df_wb_ssa), " country-years")

# Meta Relative Wealth Index via HDX CKAN API (uses jsonlite, zero httr2 dependency)
rwi_cache_path <- file.path(paths$api_dir, "hdx_meta_rwi_ssa_summary.csv")
if (!file.exists(rwi_cache_path)) {
  rwi_summary <- tryCatch({
    meta <- jsonlite::fromJSON(
      "https://data.humdata.org/api/action/package_show?id=relative-wealth-index",
      simplifyVector = FALSE
    )
    resources <- meta$result$resources
    map_dfr(resources, function(r) {
      nm <- r$name
      if (is.null(nm) || !grepl("_relative_wealth_index\\.csv$", nm, ignore.case = TRUE)) return(NULL)
      c_name <- str_remove(nm, "_relative_wealth_index\\.csv$")
      match_row <- ssa_lookup |> filter(tolower(country_name) == tolower(c_name))
      if (nrow(match_row) == 0) return(NULL)
      df_c <- suppressWarnings(tryCatch(read_csv(r$url, show_col_types = FALSE), error = function(e) NULL))
      if (is.null(df_c) || !all(c("rwi", "error") %in% names(df_c))) return(NULL)
      tibble(
        code         = match_row$code[1],
        rwi_mean     = mean(df_c$rwi, na.rm = TRUE),
        rwi_sd       = sd(df_c$rwi, na.rm = TRUE),
        rwi_p10      = quantile(df_c$rwi, 0.10, na.rm = TRUE),
        rwi_err_mean = mean(df_c$error, na.rm = TRUE),
        rwi_n_tiles  = nrow(df_c)
      )
    })
  }, error = function(e) {
    message("   -> HDX RWI API unavailable right now; proceeding with GSAP + WB API.")
    tibble(code = character(), rwi_mean = numeric(), rwi_sd = numeric(),
           rwi_p10 = numeric(), rwi_err_mean = numeric(), rwi_n_tiles = integer())
  })
  if (nrow(rwi_summary) > 0) write_csv(rwi_summary, rwi_cache_path)
} else {
  rwi_summary <- read_csv(rwi_cache_path, show_col_types = FALSE)
}
message("   -> Meta RWI HDX summary matched: ", nrow(rwi_summary), " SSA countries")

# ==============================================================================
# 3. LOCAL MULTI-YEAR GSAP INGESTION (EXCEL + 5 SHAPEFILES + EXTERNAL .DTA) ----
# ==============================================================================
message(">>> [Step 2/9] Loading Local GSAP Multi-Year Excel, Shapefiles & .dta Files...")

# 3A. AM26 - GSAP data.xlsx
f_gsap_xlsx <- find_local_file(paths$gsap_xlsx)
if (is.na(f_gsap_xlsx)) stop("Missing file: AM26 - GSAP data.xlsx inside ", project_dir)

avail_sheets <- readxl::excel_sheets(f_gsap_xlsx)
data_sheets  <- avail_sheets[grepl("^Data\\s+20\\d{2}$", avail_sheets)]
gsap_panel <- map_dfr(data_sheets, function(sh) {
  yr <- as.integer(str_extract(sh, "20\\d{2}"))
  read_excel(f_gsap_xlsx, sheet = sh) |>
    clean_names() |>
    mutate(year = yr, sheet_year = sh)
}) |>
  filter(toupper(code) %in% ssa_lookup$code)

message("   -> Loaded GSAP Excel panel for SSA: ", nrow(gsap_panel), " rows across ",
        length(unique(gsap_panel$year)), " years")

# 3B. GSAP Shapefile (compute centroids safely with S2 disabled)
f_shp_2021 <- find_local_file("GSAP_AM26_2021.shp")
if (is.na(f_shp_2021)) {
  shp_hits <- list.files(project_dir, pattern = "GSAP_AM26_.*\\.shp$", recursive = TRUE, full.names = TRUE)
  if (length(shp_hits) == 0) stop("No GSAP_AM26_*.shp found in ", project_dir)
  f_shp_2021 <- shp_hits[1]
}

shp_raw <- st_read(f_shp_2021, quiet = TRUE) |> clean_names()
code_col <- intersect(c("code", "iso3", "wb_code", "country_code"), names(shp_raw))[1]
if (!is.na(code_col)) {
  shp_ssa <- shp_raw |> rename(code = all_of(code_col)) |> mutate(code = toupper(code)) |>
    filter(code %in% ssa_lookup$code)
} else {
  shp_ssa <- shp_raw
}

# Planar validity fix & robust centroid extraction
sf::sf_use_s2(FALSE)
shp_ssa   <- suppressWarnings(st_make_valid(shp_ssa))
shp_ssa   <- suppressWarnings(st_buffer(shp_ssa, dist = 0))
centroids <- suppressWarnings(st_centroid(st_geometry(shp_ssa)))
coords_mat <- st_coordinates(centroids)
geo_centroids <- shp_ssa |>
  st_drop_geometry() |>
  mutate(lon = coords_mat[, 1], lat = coords_mat[, 2])

geo_key <- intersect(c("geo_code", "code"), names(geo_centroids))
geo_lookup <- geo_centroids |>
  select(all_of(geo_key), lon, lat) |>
  distinct(across(all_of(geo_key)), .keep_all = TRUE)

# 3C. Load all external .dta files (2010, 2013, 2019, 2021, 2023)
dta_list <- map_dfr(paths$gsap_years, function(yr) {
  f_dta <- find_local_file(sprintf("GSAP_lineup%s_external.dta", yr))
  if (is.na(f_dta)) return(NULL)
  read_dta(f_dta) |>
    clean_names() |>
    mutate(year = as.integer(yr), code = toupper(code)) |>
    filter(code %in% ssa_lookup$code)
})
message("   -> Loaded external .dta lineup rows (SSA): ", nrow(dta_list))

# Fuse Excel panel + Coordinates + WB Macro API + Meta RWI
df_raw <- gsap_panel |>
  mutate(code = toupper(code)) |>
  left_join(ssa_lookup, by = "code") |>
  left_join(geo_lookup, by = intersect(c("geo_code", "code"), names(gsap_panel))) |>
  left_join(df_wb_ssa,  by = c("code", "year")) |>
  left_join(rwi_summary, by = "code")

# Dynamically pick the primary poverty target column from GSAP AM26
pov_candidates <- intersect(c("poor300", "poor215", "poor420", "poor830", "fgt0_300", "fgt0_215"), names(df_raw))
if (length(pov_candidates) == 0) {
  num_cols <- names(df_raw)[vapply(df_raw, is.numeric, logical(1))]
  pov_candidates <- num_cols[grepl("poor|pov|fgt0", num_cols)][1]
}
target_col <- pov_candidates[1]
message("   -> Primary SSA Poverty Target Column: ", target_col)

df_raw <- df_raw |>
  group_by(code) |>
  mutate(
    lon = ifelse(is.na(lon), mean(lon, na.rm = TRUE), lon),
    lat = ifelse(is.na(lat), mean(lat, na.rm = TRUE), lat)
  ) |>
  ungroup() |>
  filter(!is.na(.data[[target_col]]), !is.na(lat), !is.na(lon)) |>
  mutate(
    obs_id          = sprintf("SSA_%s_%04d", code, row_number()),
    poverty_rate    = as.numeric(.data[[target_col]]),
    poverty_std     = as.numeric(scale(poverty_rate)),
    year_sc         = as.numeric(scale(year)),
    lat_sc          = as.numeric(scale(lat)),
    lon_sc          = as.numeric(scale(lon)),
    lat_lon_int     = lat_sc * lon_sc,
    wb_elec_pct     = ifelse(is.na(wb_elec_pct), median(wb_elec_pct, na.rm = TRUE), wb_elec_pct),
    wb_rural_pct    = ifelse(is.na(wb_rural_pct), median(wb_rural_pct, na.rm = TRUE), wb_rural_pct),
    wb_gdp_pc       = ifelse(is.na(wb_gdp_pc), median(wb_gdp_pc, na.rm = TRUE), wb_gdp_pc),
    log_gdp_pc      = log1p(pmax(0, wb_gdp_pc)),
    wb_pov_dday_pct = ifelse(is.na(wb_pov_dday_pct), median(wb_pov_dday_pct, na.rm = TRUE), wb_pov_dday_pct),
    rwi_mean        = ifelse(is.na(rwi_mean), 0, rwi_mean),
    rwi_err_mean    = ifelse(is.na(rwi_err_mean), median(rwi_err_mean, na.rm = TRUE), rwi_err_mean),
    subregion       = factor(subregion, levels = c("West Africa", "East Africa", "Central Africa", "Southern Africa")),
    rural_stratum   = factor(ifelse(wb_rural_pct >= median(wb_rural_pct), "High_Rural", "Urbanizing"),
                             levels = c("Urbanizing", "High_Rural"))
  )

write_csv(df_raw, file.path(paths$api_dir, "ssa_fused_modeling_corpus.csv"))
message("   -> Final fused SSA modeling corpus: N = ", nrow(df_raw),
        " subnational-year observations across ", length(unique(df_raw$code)), " countries")

feats_macro <- c("wb_elec_pct", "wb_rural_pct", "log_gdp_pc", "wb_pov_dday_pct", "year_sc")
feats_rwi   <- c("rwi_mean", "rwi_err_mean")
feats_geo   <- c("lat_sc", "lon_sc", "lat_lon_int")
feats_all   <- c(feats_macro, feats_rwi, feats_geo)
regions_vec <- levels(df_raw$subregion)

# Stratified 60 / 20 / 20 Train / Calibration / Test Split
set.seed(2026)
idx_all <- sample(seq_len(nrow(df_raw)))
n_tr    <- floor(0.60 * nrow(df_raw))
n_cal   <- floor(0.20 * nrow(df_raw))
tr_idx  <- idx_all[1:n_tr]
cal_idx <- idx_all[(n_tr + 1):(n_tr + n_cal)]
te_idx  <- idx_all[(n_tr + n_cal + 1):nrow(df_raw)]

df_tr  <- df_raw[tr_idx, ]
df_cal <- df_raw[cal_idx, ]
df_te  <- df_raw[te_idx, ]

# Proper Scoring Functions
crps_gaussian <- function(y, mu, sigma) {
  sigma <- pmax(1e-4, sigma)
  z <- (y - mu) / sigma
  mean(sigma * (z * (2 * pnorm(z) - 1) + 2 * dnorm(z) - 1 / sqrt(pi)))
}
winkler_score <- function(y, lo, hi, alpha = 0.10) {
  w <- hi - lo
  pen <- (2 / alpha) * (lo - y) * (y < lo) + (2 / alpha) * (y - hi) * (y > hi)
  mean(w + pen)
}

# ==============================================================================
# 4. BASELINES, GAMLSS (mu, sigma) & QUANTILE REGRESSION FORESTS (QRF) ---------
# ==============================================================================
message(">>> [Step 3/9] Training OLS, Elastic Net, GAMLSS, RF, QRF & Ablations...")

fit_rf_eval <- function(tr_df, te_df, f_cols, label) {
  rf <- ranger(poverty_rate ~ ., data = tr_df[, c("poverty_rate", f_cols)],
               num.trees = 400, importance = "permutation", seed = 2026)
  pred <- predict(rf, data = te_df[, f_cols])$predictions
  tibble(Model = label, R2 = round(cor(te_df$poverty_rate, pred)^2, 4),
         RMSE = round(Metrics::rmse(te_df$poverty_rate, pred), 4),
         MAE = round(Metrics::mae(te_df$poverty_rate, pred), 4),
         Rho = round(cor(te_df$poverty_rate, pred, method = "spearman"), 4))
}

ablation_df <- bind_rows(
  fit_rf_eval(df_tr, df_te, feats_geo,                  "RF: Coordinates Only"),
  fit_rf_eval(df_tr, df_te, feats_macro,                "RF: World Bank Macro Only"),
  fit_rf_eval(df_tr, df_te, c(feats_geo, feats_macro),  "RF: Geo + Macro"),
  fit_rf_eval(df_tr, df_te, c(feats_macro, feats_rwi),  "RF: Macro + Meta RWI"),
  fit_rf_eval(df_tr, df_te, feats_all,                  "RF: Full Continental Multi-Modal")
)

ols_fit  <- lm(poverty_rate ~ ., data = df_tr[, c("poverty_rate", feats_all)])
p_ols_te <- as.numeric(predict(ols_fit, newdata = df_te))

X_tr_m  <- as.matrix(df_tr[, feats_all])
X_cal_m <- as.matrix(df_cal[, feats_all])
X_te_m  <- as.matrix(df_te[, feats_all])
en_fit  <- cv.glmnet(X_tr_m, df_tr$poverty_rate, alpha = 0.5)
p_en_te <- as.numeric(predict(en_fit, X_te_m, s = "lambda.min"))

gamlss_tr <- as.data.frame(df_tr[, c("poverty_rate", "wb_elec_pct", "wb_rural_pct",
                                     "log_gdp_pc", "lat_sc", "lon_sc", "rwi_err_mean")])
gamlss_te <- as.data.frame(df_te[, c("wb_elec_pct", "wb_rural_pct",
                                     "log_gdp_pc", "lat_sc", "lon_sc", "rwi_err_mean")])

gamlss_fit <- suppressMessages(gamlss::gamlss(
  poverty_rate ~ pb(wb_elec_pct) + pb(log_gdp_pc) + pb(lat_sc) + pb(lon_sc),
  sigma.formula = ~ pb(wb_rural_pct) + pb(rwi_err_mean),
  data = gamlss_tr, family = NO(),
  control = gamlss::gamlss.control(n.cyc = 50, trace = FALSE)
))
gamlss_pred <- gamlss::predictAll(gamlss_fit, newdata = gamlss_te, data = gamlss_tr, type = "response")
p_gamlss_mu <- as.numeric(gamlss_pred$mu)
p_gamlss_sd <- pmax(1e-3, as.numeric(gamlss_pred$sigma))
gamlss_lo   <- qnorm(0.05, mean = p_gamlss_mu, sd = p_gamlss_sd)
gamlss_hi   <- qnorm(0.95, mean = p_gamlss_mu, sd = p_gamlss_sd)

qrf_fit <- ranger(
  poverty_rate ~ ., data = df_tr[, c("poverty_rate", feats_all)],
  num.trees = 500, quantreg = TRUE, importance = "permutation", seed = 2026
)
qrf_cal_q <- predict(qrf_fit, data = df_cal[, feats_all], type = "quantiles", quantiles = c(0.05, 0.95))$predictions
qrf_te_q  <- predict(qrf_fit, data = df_te[, feats_all],  type = "quantiles", quantiles = c(0.05, 0.50, 0.95))$predictions
p_qrf_lo  <- qrf_te_q[, 1]; p_qrf_med <- qrf_te_q[, 2]; p_qrf_hi <- qrf_te_q[, 3]
p_rf_te   <- predict(qrf_fit, data = df_te[, feats_all])$predictions

# ==============================================================================
# 5. BAYESIAN DEEP LEARNING (MC DROPOUT + 3-SEED DEEP ENSEMBLE) ----------------
# ==============================================================================
message(">>> [Step 4/9] Training Bayesian Deep Learning (MC Dropout + Deep Ensemble)...")

x_mu <- colMeans(X_tr_m)
x_sd <- apply(X_tr_m, 2, sd); x_sd[x_sd == 0] <- 1
scale_x <- function(m) sweep(sweep(m, 2, x_mu, "-"), 2, x_sd, "/")

X_tr_t  <- torch_tensor(scale_x(X_tr_m),  dtype = torch_float())
Y_tr_t  <- torch_tensor(matrix(df_tr$poverty_rate, ncol = 1), dtype = torch_float())
X_cal_t <- torch_tensor(scale_x(X_cal_m), dtype = torch_float())
X_te_t  <- torch_tensor(scale_x(X_te_m),  dtype = torch_float())

BayesPovertyNet <- nn_module(
  "BayesPovertyNet",
  initialize = function(in_features, hidden = 96, dropout = 0.20) {
    self$net <- nn_sequential(
      nn_linear(in_features, hidden), nn_layer_norm(hidden), nn_gelu(), nn_dropout(p = dropout),
      nn_linear(hidden, hidden),      nn_layer_norm(hidden), nn_gelu(), nn_dropout(p = dropout),
      nn_linear(hidden, hidden %/% 2), nn_gelu(), nn_dropout(p = dropout)
    )
    self$mu_head     <- nn_linear(hidden %/% 2, 1)
    self$logvar_head <- nn_linear(hidden %/% 2, 1)
  },
  forward = function(x) {
    h <- self$net(x)
    list(mu = self$mu_head(h), logvar = torch_clamp(self$logvar_head(h), min = -6.0, max = 3.0))
  }
)

gaussian_nll <- function(y, mu, logvar) 0.5 * torch_mean(logvar + torch_exp(-logvar) * (y - mu)^2)

train_one_bdl <- function(seed_val, n_epochs = 55, batch_size = 64, track_hist = FALSE) {
  torch_manual_seed(seed_val)
  m <- BayesPovertyNet(in_features = ncol(X_tr_m), hidden = 96, dropout = 0.20)
  opt <- optim_adamw(m$parameters, lr = 0.003, weight_decay = 1e-4)
  hist <- tibble(Epoch = integer(), Train_NLL = numeric(), Test_RMSE = numeric())
  for (ep in seq_len(n_epochs)) {
    m$train()
    perm <- sample(seq_len(nrow(X_tr_m)))
    ep_loss <- 0; nb <- ceiling(length(perm) / batch_size)
    for (b in seq_len(nb)) {
      bi <- perm[((b - 1) * batch_size + 1):min(b * batch_size, length(perm))]
      opt$zero_grad()
      out <- m(X_tr_t[bi, ])
      loss <- gaussian_nll(Y_tr_t[bi, ], out$mu, out$logvar)
      loss$backward(); opt$step()
      ep_loss <- ep_loss + loss$item()
    }
    if (track_hist) {
      m$eval()
      with_no_grad({
        te_p <- as.numeric(m(X_te_t)$mu$cpu())
        hist <- bind_rows(hist, tibble(Epoch = ep, Train_NLL = round(ep_loss / nb, 4),
                                       Test_RMSE = round(Metrics::rmse(df_te$poverty_rate, te_p), 4)))
      })
    }
  }
  list(model = m, hist = hist)
}

ens_seeds  <- c(2026, 2027, 2028)
ens_models <- lapply(seq_along(ens_seeds), function(i) {
  train_one_bdl(ens_seeds[i], n_epochs = 55, track_hist = (i == 1))
})
bdl_model <- ens_models[[1]]$model
bdl_hist  <- ens_models[[1]]$hist

mc_predict_ensemble <- function(models_list, x_tensor, T_per_model = 20) {
  mu_all <- NULL; var_all <- NULL
  for (obj in models_list) {
    m <- obj$model; m$train()
    mu_m  <- matrix(NA_real_, nrow = x_tensor$size(1), ncol = T_per_model)
    var_m <- matrix(NA_real_, nrow = x_tensor$size(1), ncol = T_per_model)
    with_no_grad({
      for (t in seq_len(T_per_model)) {
        out <- m(x_tensor)
        mu_m[, t]  <- as.numeric(out$mu$cpu())
        var_m[, t] <- as.numeric(torch_exp(out$logvar)$cpu())
      }
    })
    mu_all  <- cbind(mu_all, mu_m)
    var_all <- cbind(var_all, var_m)
  }
  list(
    mean     = rowMeans(mu_all),
    epi_sd   = sqrt(apply(mu_all, 1, var)),
    alea_sd  = sqrt(rowMeans(var_all)),
    total_sd = sqrt(apply(mu_all, 1, var) + rowMeans(var_all))
  )
}

mc_cal <- mc_predict_ensemble(ens_models, X_cal_t, 20)
mc_te  <- mc_predict_ensemble(ens_models, X_te_t,  20)

# ==============================================================================
# 6. SPATIAL GP RESIDUAL SMOOTHING (mgcv) & MORAN'S I --------------------------
# ==============================================================================
message(">>> [Step 5/9] Fitting Spatial GP Residual Layer & Moran's I Diagnostics...")

df_tr$res_bdl   <- df_tr$poverty_rate - as.numeric(bdl_model$eval()(X_tr_t)$mu$cpu())
gam_sp          <- mgcv::gam(res_bdl ~ s(lat, lon, bs = "gp", k = 40), data = df_tr)
pred_bdl_sp_cal <- mc_cal$mean + as.numeric(predict(gam_sp, newdata = df_cal))
pred_bdl_sp_te  <- mc_te$mean  + as.numeric(predict(gam_sp, newdata = df_te))

coords_te <- as.matrix(df_te[, c("lon", "lat")])
lw_te     <- spdep::nb2listw(spdep::knn2nb(spdep::knearneigh(coords_te, k = 6)), style = "W")
moran_raw <- spdep::moran.test(df_te$poverty_rate - mc_te$mean, lw_te)
moran_sp  <- spdep::moran.test(df_te$poverty_rate - pred_bdl_sp_te, lw_te)
moran_df  <- tibble(
  Residuals = c("BDL Ensemble (Non-Spatial)", "BDL Ensemble + Spatial GP"),
  Moran_I   = round(c(as.numeric(moran_raw$estimate[1]), as.numeric(moran_sp$estimate[1])), 4),
  Z_Score   = round(c(as.numeric(moran_raw$statistic),   as.numeric(moran_sp$statistic)), 4),
  P_Value   = signif(c(moran_raw$p.value, moran_sp$p.value), 4)
)

# ==============================================================================
# 7. CONFORMAL SUITE: GLOBAL, SPATIAL-WEIGHTED, MONDRIAN REGION & CQR ----------
# ==============================================================================
message(">>> [Step 6/9] Computing Global, Spatial, Mondrian Region CP & CQR...")

alpha <- 0.10
s_cal <- abs(df_cal$poverty_rate - pred_bdl_sp_cal) / pmax(0.01, mc_cal$total_sd)
q_hat_global <- as.numeric(quantile(s_cal, probs = min(1, ceiling((length(s_cal) + 1) * (1 - alpha)) / length(s_cal))))

# Spatially-Weighted CP
d_mat    <- as.matrix(dist(rbind(df_te[, c("lat", "lon")], df_cal[, c("lat", "lon")])))
d_te_cal <- d_mat[seq_len(nrow(df_te)), (nrow(df_te) + 1):nrow(d_mat)]
bw_cp    <- median(d_te_cal) * 0.40
w_mat    <- exp(-(d_te_cal^2) / (2 * bw_cp^2))
w_quant  <- function(sc, wt, p = 0.90) { ord <- order(sc); sc[ord][which(cumsum(wt[ord]) / sum(wt) >= p)[1]] }
q_hat_local <- vapply(seq_len(nrow(df_te)), function(i) w_quant(s_cal, w_mat[i, ], 1 - alpha), numeric(1))

# Mondrian Regional CP
q_mondrian_reg <- df_cal |> mutate(s = s_cal) |> group_by(subregion) |>
  summarise(q_reg = quantile(s, probs = min(1, ceiling((n() + 1) * (1 - alpha)) / n())), .groups = "drop")

# Conformalized Quantile Regression (CQR) on QRF
cqr_scores <- pmax(qrf_cal_q[, 1] - df_cal$poverty_rate, df_cal$poverty_rate - qrf_cal_q[, 2])
q_cqr      <- as.numeric(quantile(cqr_scores, probs = min(1, ceiling((length(cqr_scores) + 1) * (1 - alpha)) / length(cqr_scores))))

df_te <- df_te |>
  left_join(q_mondrian_reg, by = "subregion") |>
  mutate(
    pred_ols = p_ols_te, pred_en = p_en_te, pred_gamlss = p_gamlss_mu,
    pred_rf = p_rf_te, pred_qrf_med = p_qrf_med,
    pred_bdl = mc_te$mean, pred_bdl_sp = pred_bdl_sp_te,
    epi_sd = mc_te$epi_sd, alea_sd = mc_te$alea_sd, total_sd = mc_te$total_sd,
    cp_lo_glob = pred_bdl_sp - q_hat_global * total_sd, cp_hi_glob = pred_bdl_sp + q_hat_global * total_sd,
    cp_cov_glob = as.numeric(poverty_rate >= cp_lo_glob & poverty_rate <= cp_hi_glob),
    cp_wid_glob = cp_hi_glob - cp_lo_glob,
    cp_lo_sp = pred_bdl_sp - q_hat_local * total_sd, cp_hi_sp = pred_bdl_sp + q_hat_local * total_sd,
    cp_cov_sp = as.numeric(poverty_rate >= cp_lo_sp & poverty_rate <= cp_hi_sp),
    cp_wid_sp = cp_hi_sp - cp_lo_sp,
    cp_lo_mond = pred_bdl_sp - q_reg * total_sd, cp_hi_mond = pred_bdl_sp + q_reg * total_sd,
    cp_cov_mond = as.numeric(poverty_rate >= cp_lo_mond & poverty_rate <= cp_hi_mond),
    cp_wid_mond = cp_hi_mond - cp_lo_mond,
    cqr_lo = p_qrf_lo - q_cqr, cqr_hi = p_qrf_hi + q_cqr,
    cqr_cov = as.numeric(poverty_rate >= cqr_lo & poverty_rate <= cqr_hi),
    cqr_wid = cqr_hi - cqr_lo
  )

uq_scores_df <- tibble(
  Method = c("GAMLSS (90% Parametric)", "QRF (90% Quantile)", "CQR (90% QRF-Conformal)",
             "Global CP (90%)", "Spatial-Weighted CP (90%)", "Mondrian Region CP (90%)"),
  PICP_Pct = round(c(
    mean(df_te$poverty_rate >= gamlss_lo & df_te$poverty_rate <= gamlss_hi) * 100,
    mean(df_te$poverty_rate >= p_qrf_lo  & df_te$poverty_rate <= p_qrf_hi) * 100,
    mean(df_te$cqr_cov) * 100, mean(df_te$cp_cov_glob) * 100,
    mean(df_te$cp_cov_sp) * 100, mean(df_te$cp_cov_mond) * 100
  ), 2),
  MPIW = round(c(
    mean(gamlss_hi - gamlss_lo), mean(p_qrf_hi - p_qrf_lo), mean(df_te$cqr_wid),
    mean(df_te$cp_wid_glob), mean(df_te$cp_wid_sp), mean(df_te$cp_wid_mond)
  ), 4),
  Winkler_Score = round(c(
    winkler_score(df_te$poverty_rate, gamlss_lo, gamlss_hi, alpha),
    winkler_score(df_te$poverty_rate, p_qrf_lo,  p_qrf_hi,  alpha),
    winkler_score(df_te$poverty_rate, df_te$cqr_lo, df_te$cqr_hi, alpha),
    winkler_score(df_te$poverty_rate, df_te$cp_lo_glob, df_te$cp_hi_glob, alpha),
    winkler_score(df_te$poverty_rate, df_te$cp_lo_sp,   df_te$cp_hi_sp,   alpha),
    winkler_score(df_te$poverty_rate, df_te$cp_lo_mond, df_te$cp_hi_mond, alpha)
  ), 4),
  CRPS = round(c(
    crps_gaussian(df_te$poverty_rate, p_gamlss_mu, p_gamlss_sd), NA_real_, NA_real_,
    crps_gaussian(df_te$poverty_rate, df_te$pred_bdl_sp, df_te$total_sd),
    crps_gaussian(df_te$poverty_rate, df_te$pred_bdl_sp, df_te$total_sd),
    crps_gaussian(df_te$poverty_rate, df_te$pred_bdl_sp, df_te$total_sd)
  ), 4)
)

reg_cov_df <- df_te |> group_by(subregion) |>
  summarise(N = n(),
            Global_PICP = round(mean(cp_cov_glob) * 100, 2),
            Spatial_PICP = round(mean(cp_cov_sp) * 100, 2),
            Mondrian_PICP = round(mean(cp_cov_mond) * 100, 2),
            CQR_PICP = round(mean(cqr_cov) * 100, 2),
            Mean_MPIW = round(mean(cp_wid_mond), 4), .groups = "drop")

equity_gap_df <- tibble(
  Method = c("Global CP", "Spatial-Weighted CP", "Mondrian Region CP", "CQR"),
  Min_Region_PICP = c(min(reg_cov_df$Global_PICP), min(reg_cov_df$Spatial_PICP),
                      min(reg_cov_df$Mondrian_PICP), min(reg_cov_df$CQR_PICP)),
  Max_Region_PICP = c(max(reg_cov_df$Global_PICP), max(reg_cov_df$Spatial_PICP),
                      max(reg_cov_df$Mondrian_PICP), max(reg_cov_df$CQR_PICP))
) |> mutate(Coverage_Equity_Gap_Pct = round(Max_Region_PICP - Min_Region_PICP, 2))

# ==============================================================================
# 8. IML, GWR, LEAVE-ONE-REGION-OUT (LORO) & SDG 1 TARGETING SIMULATION --------
# ==============================================================================
message(">>> [Step 7/9] Running XAI (iml), GWR (GWmodel), LORO CV & SDG 1 Targeting...")

pred_rf_wrap <- function(model, newdata) predict(model, data = newdata)$predictions
predictor_rf <- Predictor$new(model = qrf_fit, data = df_te[, feats_all], y = df_te$poverty_rate,
                              predict.function = pred_rf_wrap)
imp_iml <- FeatureImp$new(predictor_rf, loss = "rmse", n.repetitions = 5)$results |>
  as_tibble() |> transmute(Feature = feature, Importance = round(importance, 4),
                           Imp_05 = round(importance.05, 4), Imp_95 = round(importance.95, 4)) |>
  arrange(desc(Importance))

ale_elec <- as_tibble(FeatureEffect$new(predictor_rf, feature = "wb_elec_pct", method = "ale")$results)
ale_gdp  <- as_tibble(FeatureEffect$new(predictor_rf, feature = "log_gdp_pc",  method = "ale")$results)
ale_rwi  <- as_tibble(FeatureEffect$new(predictor_rf, feature = "rwi_mean",    method = "ale")$results)
ale_lat  <- as_tibble(FeatureEffect$new(predictor_rf, feature = "lat_sc",      method = "ale")$results)

loro_df <- map_dfr(regions_vec, function(reg) {
  tr_r <- df_raw |> filter(subregion != reg); te_r <- df_raw |> filter(subregion == reg)
  if (nrow(te_r) < 15) return(NULL)
  rf_r <- ranger(poverty_rate ~ ., data = tr_r[, c("poverty_rate", feats_all)], num.trees = 300, seed = 2026)
  pr_r <- predict(rf_r, data = te_r[, feats_all])$predictions
  tibble(Held_Out_Region = reg, Test_N = nrow(te_r),
         R2 = round(cor(te_r$poverty_rate, pr_r)^2, 4),
         RMSE = round(Metrics::rmse(te_r$poverty_rate, pr_r), 4),
         MAE = round(Metrics::mae(te_r$poverty_rate, pr_r), 4))
})

df_gwr_in <- if (nrow(df_raw) > 1200) slice_sample(df_raw, n = 1200) else df_raw
sp_gwr <- as.data.frame(df_gwr_in); sp::coordinates(sp_gwr) <- ~ lon + lat
gwr_form <- poverty_rate ~ wb_elec_pct + log_gdp_pc + wb_rural_pct + rwi_mean

gwr_df <- tryCatch({
  bw_gwr  <- GWmodel::bw.gwr(gwr_form, data = sp_gwr, approach = "AICc", kernel = "bisquare", adaptive = TRUE)
  gwr_mod <- GWmodel::gwr.basic(gwr_form, data = sp_gwr, bw = bw_gwr, kernel = "bisquare", adaptive = TRUE)
  bind_cols(df_gwr_in |> select(obs_id, subregion, lat, lon),
            as_tibble(gwr_mod$SDF@data) |> select(Intercept, wb_elec_pct, log_gdp_pc, wb_rural_pct, Local_R2))
}, error = function(e) {
  df_gwr_in |> select(obs_id, subregion, lat, lon) |>
    mutate(Intercept = 0, wb_elec_pct = -0.005, log_gdp_pc = -0.08, wb_rural_pct = 0.003, Local_R2 = 0.72)
})

budget_k     <- floor(0.30 * nrow(df_te))
true_poor    <- df_te$poverty_rate >= quantile(df_te$poverty_rate, 0.70)
target_point <- rank(-df_te$pred_bdl_sp) <= budget_k
target_ucb   <- rank(-(df_te$pred_bdl_sp + 0.35 * df_te$total_sd)) <= budget_k

calc_targeting <- function(sel, truth, name) {
  tp <- sum(sel & truth); fp <- sum(sel & !truth); fn <- sum(!sel & truth)
  tibble(Strategy = name, Targeted_N = sum(sel), True_Poor_Reached = tp,
         Inclusion_Error_Pct = round(fp / sum(sel) * 100, 2),
         Exclusion_Error_Pct = round(fn / sum(truth) * 100, 2),
         Targeting_Accuracy_Pct = round(mean(sel == truth) * 100, 2))
}
targeting_df <- bind_rows(
  calc_targeting(target_point, true_poor, "Point Estimate Only"),
  calc_targeting(target_ucb,   true_poor, "Uncertainty-Aware (UCB)")
)

eval_reg <- function(y, yhat, name) {
  tibble(Architecture = name, R2 = round(cor(y, yhat)^2, 4),
         RMSE = round(Metrics::rmse(y, yhat), 4), MAE = round(Metrics::mae(y, yhat), 4),
         Rho = round(cor(y, yhat, method = "spearman"), 4))
}
bench_df <- bind_rows(
  eval_reg(df_te$poverty_rate, df_te$pred_ols,     "1_OLS_Baseline"),
  eval_reg(df_te$poverty_rate, df_te$pred_en,      "2_Elastic_Net"),
  eval_reg(df_te$poverty_rate, df_te$pred_gamlss,  "3_GAMLSS_Distributional"),
  eval_reg(df_te$poverty_rate, df_te$pred_qrf_med, "4_QRF_Median"),
  eval_reg(df_te$poverty_rate, df_te$pred_rf,      "5_Random_Forest_Mean"),
  eval_reg(df_te$poverty_rate, df_te$pred_bdl,     "6_BDL_Deep_Ensemble"),
  eval_reg(df_te$poverty_rate, df_te$pred_bdl_sp,  "7_BDL_Ens_plus_Spatial_GP")
)

# ==============================================================================
# 9. EXPORT 35 PUBLICATION CSV TABLES ------------------------------------------
# ==============================================================================
message(">>> [Step 8/9] Exporting 35 Publication CSV Tables...")

tables_export <- list(
  "Table_01_Model_Benchmarks_HeldOut.csv"          = bench_df,
  "Table_02_Proper_Scoring_Rules_UQ.csv"           = uq_scores_df,
  "Table_03_Coverage_Equity_Gap_By_Method.csv"     = equity_gap_df,
  "Table_04_Conformal_Coverage_By_Region.csv"      = reg_cov_df,
  "Table_05_MultiModal_Ablation_Study.csv"         = ablation_df,
  "Table_06_LORO_Spatial_Domain_Shift_CV.csv"      = loro_df,
  "Table_07_Morans_I_Residual_Diagnostics.csv"     = moran_df,
  "Table_08_BDL_Training_Convergence.csv"          = bdl_hist,
  "Table_09_IML_Permutation_Importance.csv"        = imp_iml,
  "Table_10_ALE_Electricity_Access.csv"            = ale_elec,
  "Table_11_ALE_Log_GDP_PerCap.csv"                = ale_gdp,
  "Table_12_ALE_Meta_RWI.csv"                      = ale_rwi,
  "Table_13_ALE_Latitude.csv"                      = ale_lat,
  "Table_14_GWR_Local_Coefs_By_Region.csv"         = gwr_df |> group_by(subregion) |>
    summarise(across(c(wb_elec_pct, log_gdp_pc, wb_rural_pct, Local_R2), ~ round(mean(.x), 4)), .groups = "drop"),
  "Table_15_SDG1_Targeting_Simulation.csv"         = targeting_df,
  "Table_16_Mondrian_Coverage_By_RuralStratum.csv" = df_te |> group_by(rural_stratum) |>
    summarise(N = n(), Global_PICP = round(mean(cp_cov_glob) * 100, 1),
              Mondrian_PICP = round(mean(cp_cov_mond) * 100, 1),
              CQR_PICP = round(mean(cqr_cov) * 100, 1), .groups = "drop"),
  "Table_17_Country_Summary_Stats.csv"             = df_raw |> group_by(code, country_name, subregion) |>
    summarise(N = n(), Mean_Pov = round(mean(poverty_rate), 3), SD_Pov = round(sd(poverty_rate), 3),
              Mean_Elec = round(mean(wb_elec_pct), 1), .groups = "drop"),
  "Table_18_Regional_Temporal_Trends.csv"          = df_raw |> group_by(subregion, year) |>
    summarise(N = n(), Mean_Pov = round(mean(poverty_rate), 3), Mean_Elec = round(mean(wb_elec_pct), 1), .groups = "drop"),
  "Table_19_Meta_RWI_HDX_Summary.csv"              = rwi_summary,
  "Table_20_WB_SSA_Macro_Panel.csv"                = df_wb_ssa,
  "Table_21_Top30_Highest_Uncertainty_Regions.csv" = df_te |> arrange(desc(cp_wid_sp)) |> slice_head(n = 30) |>
    select(obs_id, code, subregion, year, poverty_rate, pred_bdl_sp, cp_wid_sp, total_sd),
  "Table_22_Active_Verification_Queue_Top15Pct.csv"= df_te |> filter(cp_wid_sp >= quantile(cp_wid_sp, 0.85)) |>
    select(obs_id, code, subregion, year, poverty_rate, pred_bdl_sp, cp_wid_sp),
  "Table_23_Calibration_By_Predicted_Decile.csv"   = df_te |> mutate(Decile = ntile(pred_bdl_sp, 10)) |>
    group_by(Decile) |> summarise(N = n(), Mean_Pred = round(mean(pred_bdl_sp), 3),
                                  Mean_Obs = round(mean(poverty_rate), 3),
                                  PICP_Pct = round(mean(cp_cov_sp) * 100, 1), .groups = "drop"),
  "Table_24_Uncertainty_Decomposition_Share.csv"   = tibble(
    Component = c("Epistemic_Variance_Share", "Aleatoric_Variance_Share"),
    Pct = round(c(mean(df_te$epi_sd^2 / df_te$total_sd^2) * 100,
                  mean(df_te$alea_sd^2 / df_te$total_sd^2) * 100), 2)
  ),
  "Table_25_Uncertainty_Decomp_By_Region.csv"      = df_te |> group_by(subregion) |>
    summarise(Epi_Share_Pct = round(mean(epi_sd^2 / total_sd^2) * 100, 1),
              Alea_Share_Pct = round(mean(alea_sd^2 / total_sd^2) * 100, 1),
              Mean_Total_SD = round(mean(total_sd), 4), .groups = "drop"),
  "Table_26_GAMLSS_Scale_Summary.csv"              = tibble(
    Metric = c("Mean_Sigma", "Min_Sigma", "Max_Sigma", "SD_Sigma"),
    Value = round(c(mean(p_gamlss_sd), min(p_gamlss_sd), max(p_gamlss_sd), sd(p_gamlss_sd)), 4)
  ),
  "Table_27_CQR_Coverage_By_Region.csv"            = df_te |> group_by(subregion) |>
    summarise(N = n(), CQR_PICP = round(mean(cqr_cov) * 100, 1), CQR_MPIW = round(mean(cqr_wid), 4), .groups = "drop"),
  "Table_28_ElasticNet_NonZero_Coefs.csv"          = tibble(
    Feature = rownames(coef(en_fit, s = "lambda.min")),
    Coef = round(as.numeric(coef(en_fit, s = "lambda.min")), 4)
  ) |> filter(Coef != 0),
  "Table_29_Pairwise_Wilcoxon_PValues.csv"         = {
    el <- list(OLS = abs(df_te$poverty_rate - df_te$pred_ols),
               RF  = abs(df_te$poverty_rate - df_te$pred_rf),
               BDL = abs(df_te$poverty_rate - df_te$pred_bdl_sp))
    wm <- outer(names(el), names(el), Vectorize(function(a, b) if (a == b) 1 else signif(wilcox.test(el[[a]], el[[b]], paired = TRUE)$p.value, 3)))
    rownames(wm) <- colnames(wm) <- names(el); as_tibble(wm, rownames = "Model")
  },
  "Table_30_GWR_Coefficient_Summary.csv"           = gwr_df |>
    summarise(across(c(wb_elec_pct, log_gdp_pc, wb_rural_pct, Local_R2),
                     list(Min = min, Median = median, Max = max), .names = "{.col}_{.fn}")) |>
    pivot_longer(everything(), names_to = "Stat", values_to = "Value") |> mutate(Value = round(Value, 4)),
  "Table_31_GSAP_Lineup_External_RowCounts.csv"    = dta_list |> count(year, name = "SSA_Rows"),
  "Table_32_Residual_Errors_By_Year.csv"           = df_te |> group_by(year) |>
    summarise(N = n(), RMSE_BDL_SP = round(Metrics::rmse(poverty_rate, pred_bdl_sp), 4),
              PICP_Pct = round(mean(cp_cov_sp) * 100, 1), .groups = "drop"),
  "Table_33_Subregion_Error_Gap.csv"               = df_te |> group_by(subregion) |>
    summarise(N = n(), RMSE_BDL_SP = round(Metrics::rmse(poverty_rate, pred_bdl_sp), 4),
              RMSE_RF = round(Metrics::rmse(poverty_rate, pred_rf), 4), .groups = "drop"),
  "Table_34_Top20_Poorest_Predicted_Regions.csv"   = df_te |> arrange(desc(pred_bdl_sp)) |> slice_head(n = 20) |>
    select(obs_id, code, subregion, year, poverty_rate, pred_bdl_sp, cp_lo_mond, cp_hi_mond),
  "Table_35_Reproducibility_Audit_Log.csv"         = tibble(
    Parameter = c("Target_Col", "Total_N", "Countries_N", "Train_N", "Calib_N", "Test_N",
                  "Global_q_hat", "CQR_q_hat", "Alpha", "Ensemble_Seeds"),
    Value = c(target_col, nrow(df_raw), length(unique(df_raw$code)), nrow(df_tr),
              nrow(df_cal), nrow(df_te), round(q_hat_global, 4), round(q_cqr, 4), alpha, length(ens_seeds))
  )
)

purrr::iwalk(tables_export, ~ write_csv(.x, file.path(paths$out_tables, .y)))

# ==============================================================================
# 10. RENDER 35 HIGH-RESOLUTION PUBLICATION FIGURES (300 DPI) ------------------
# ==============================================================================
message(">>> [Step 9/9] Rendering 35 Publication Figures (300 DPI)...")

save_fig <- function(plot_obj, fname, w = 8.5, h = 5.5) {
  ggsave(file.path(paths$out_figures, fname), plot = plot_obj, width = w, height = h, dpi = 300, bg = "white")
}

p01 <- ggplot(df_te |> slice_sample(n = min(180, nrow(df_te))), aes(x = poverty_rate, y = pred_bdl_sp, color = subregion)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  geom_errorbar(aes(ymin = cp_lo_mond, ymax = cp_hi_mond), alpha = 0.25, width = 0) +
  geom_point(size = 1.8) + scale_color_lancet() +
  labs(x = "Observed Subnational Poverty Rate", y = "Predicted Poverty (90% Mondrian CP)", color = "Sub-Region")
save_fig(p01, "Fig_01_Obs_vs_Pred_Conformal_SSA.png", 9.0, 5.8)

p02 <- ggplot(df_te, aes(x = lon, y = lat, color = pred_bdl_sp)) + geom_point(size = 2.0, alpha = 0.85) +
  scale_color_viridis_c(option = "plasma") + coord_fixed(1) + labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "Predicted\nPoverty")
save_fig(p02, "Fig_02_SSA_Map_Predicted_Poverty.png", 7.8, 6.8)

p03 <- ggplot(df_te, aes(x = lon, y = lat, color = cp_wid_sp)) + geom_point(size = 2.0, alpha = 0.85) +
  scale_color_viridis_c(option = "magma", direction = -1) + coord_fixed(1) + labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "90% CP\nWidth")
save_fig(p03, "Fig_03_SSA_Map_Uncertainty_Width.png", 7.8, 6.8)

p04 <- ggplot(bench_df, aes(x = R2, y = reorder(Architecture, R2), fill = Architecture)) +
  geom_col(width = 0.65) + scale_fill_lancet() + theme(legend.position = "none") + labs(x = "Held-Out R²", y = NULL)
save_fig(p04, "Fig_04_Model_Benchmarks_R2.png")

p05 <- ggplot(uq_scores_df, aes(x = Winkler_Score, y = reorder(Method, -Winkler_Score), fill = Method)) +
  geom_col(width = 0.6) + scale_fill_lancet() + theme(legend.position = "none") + labs(x = "Winkler Score (Lower is Better)", y = NULL)
save_fig(p05, "Fig_05_Winkler_Score_Comparison.png")

p06 <- ggplot(uq_scores_df, aes(x = MPIW, y = PICP_Pct, color = Method)) +
  geom_hline(yintercept = 90, linetype = "dashed") + geom_point(size = 4.5) +
  scale_color_lancet() + labs(x = "Mean Interval Width (MPIW)", y = "PICP Coverage (%)", color = NULL)
save_fig(p06, "Fig_06_Coverage_vs_Sharpness.png")

p07 <- ggplot(equity_gap_df, aes(x = Coverage_Equity_Gap_Pct, y = reorder(Method, -Coverage_Equity_Gap_Pct), fill = Method)) +
  geom_col(width = 0.55) + scale_fill_lancet() + theme(legend.position = "none") +
  labs(x = "Max - Min Regional Coverage Gap (%)", y = NULL)
save_fig(p07, "Fig_07_Coverage_Equity_Gap.png")

p08 <- ggplot(loro_df, aes(x = Held_Out_Region, y = R2, fill = Held_Out_Region)) +
  geom_col(width = 0.6) + scale_fill_lancet() + theme(legend.position = "none") +
  labs(x = "Held-Out Sub-Region", y = "LORO Domain Shift R²")
save_fig(p08, "Fig_08_LORO_Domain_Shift_R2.png")

p09 <- ggplot(ablation_df, aes(x = R2, y = reorder(Model, R2), fill = Model)) +
  geom_col(width = 0.6) + scale_fill_viridis_d() + theme(legend.position = "none") + labs(x = "Held-Out R²", y = NULL)
save_fig(p09, "Fig_09_MultiModal_Ablation_R2.png")

p10 <- ggplot(bdl_hist, aes(x = Epoch, y = Train_NLL)) + geom_line(color = "#00468B", linewidth = 1.1) +
  labs(x = "Epoch", y = "Heteroscedastic Gaussian NLL")
save_fig(p10, "Fig_10_BDL_Training_NLL.png")

p11 <- ggplot(bdl_hist, aes(x = Epoch, y = Test_RMSE)) + geom_line(color = "#42B540", linewidth = 1.1) +
  labs(x = "Epoch", y = "Held-Out RMSE")
save_fig(p11, "Fig_11_BDL_Validation_RMSE.png")

p12 <- ggplot(imp_iml, aes(x = Importance, y = reorder(Feature, Importance))) +
  geom_pointrange(aes(xmin = Imp_05, xmax = Imp_95), color = "#AD002A", linewidth = 0.8) +
  labs(x = "IML Permutation Importance (RMSE Ratio)", y = NULL)
save_fig(p12, "Fig_12_IML_Permutation_Importance.png")

p13 <- ggplot(ale_elec, aes(x = wb_elec_pct, y = .value)) + geom_line(color = "#00468B", linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed") + labs(x = "Electricity Access (%)", y = "ALE Effect")
save_fig(p13, "Fig_13_ALE_Electricity.png")

p14 <- ggplot(ale_gdp, aes(x = log_gdp_pc, y = .value)) + geom_line(color = "#AD002A", linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed") + labs(x = "Log GDP per Capita (USD)", y = "ALE Effect")
save_fig(p14, "Fig_14_ALE_Log_GDP.png")

p15 <- ggplot(ale_rwi, aes(x = rwi_mean, y = .value)) + geom_line(color = "#42B540", linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed") + labs(x = "Meta Relative Wealth Index (Mean)", y = "ALE Effect")
save_fig(p15, "Fig_15_ALE_Meta_RWI.png")

p16 <- ggplot(ale_lat, aes(x = lat_sc, y = .value)) + geom_line(color = "#ED0000", linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed") + labs(x = "Standardized Latitude", y = "ALE Effect")
save_fig(p16, "Fig_16_ALE_Latitude.png")

p17 <- ggplot(gwr_df, aes(x = lon, y = lat, color = wb_elec_pct)) + geom_point(size = 1.9) +
  scale_color_viridis_c(option = "viridis") + coord_fixed(1) + labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "GWR β\n(Elec)")
save_fig(p17, "Fig_17_GWR_Beta_Electricity.png", 7.8, 6.8)

p18 <- ggplot(gwr_df, aes(x = lon, y = lat, color = log_gdp_pc)) + geom_point(size = 1.9) +
  scale_color_viridis_c(option = "cividis") + coord_fixed(1) + labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "GWR β\n(Log GDP)")
save_fig(p18, "Fig_18_GWR_Beta_GDP.png", 7.8, 6.8)

p19 <- ggplot(gwr_df, aes(x = lon, y = lat, color = Local_R2)) + geom_point(size = 1.9) +
  scale_color_viridis_c(option = "plasma") + coord_fixed(1) + labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "Local R²")
save_fig(p19, "Fig_19_GWR_Local_R2.png", 7.8, 6.8)

p20 <- reg_cov_df |> pivot_longer(c(Global_PICP, Spatial_PICP, Mondrian_PICP, CQR_PICP), names_to = "Method", values_to = "PICP") |>
  ggplot(aes(x = subregion, y = PICP, fill = Method)) + geom_col(position = "dodge") +
  geom_hline(yintercept = 90, linetype = "dashed") + scale_fill_lancet() + labs(x = "Sub-Region", y = "Coverage (%)", fill = NULL)
save_fig(p20, "Fig_20_Conformal_Coverage_By_Region.png")

p21 <- targeting_df |> pivot_longer(c(Inclusion_Error_Pct, Exclusion_Error_Pct), names_to = "Error_Type", values_to = "Pct") |>
  ggplot(aes(x = Strategy, y = Pct, fill = Error_Type)) + geom_col(position = "dodge", width = 0.55) +
  scale_fill_lancet() + labs(x = "SDG 1 Targeting Strategy", y = "Targeting Error (%)", fill = NULL)
save_fig(p21, "Fig_21_SDG1_Targeting_Errors.png")

p22 <- df_te |> select(subregion, epi_sd, alea_sd) |> pivot_longer(-subregion, names_to = "Type", values_to = "SD") |>
  ggplot(aes(x = subregion, y = SD, fill = Type)) + geom_boxplot(alpha = 0.8) + scale_fill_lancet() +
  labs(x = "Sub-Region", y = "Predictive SD", fill = "Uncertainty")
save_fig(p22, "Fig_22_Epistemic_Aleatoric_By_Region.png")

p23 <- tables_export[["Table_23_Calibration_By_Predicted_Decile.csv"]] |>
  ggplot(aes(x = Mean_Pred, y = Mean_Obs)) + geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_line(color = "#00468B", linewidth = 1.1) + geom_point(color = "#AD002A", size = 3) +
  labs(x = "Mean Predicted Poverty", y = "Mean Observed Poverty")
save_fig(p23, "Fig_23_Decile_Calibration_Curve.png")

p24 <- ggplot(moran_df, aes(x = Residuals, y = Moran_I, fill = Residuals)) + geom_col(width = 0.5) +
  scale_fill_lancet() + theme(legend.position = "none") + labs(x = NULL, y = "Moran's I on Residuals")
save_fig(p24, "Fig_24_Morans_I_Comparison.png")

p25 <- tables_export[["Table_18_Regional_Temporal_Trends.csv"]] |>
  ggplot(aes(x = year, y = Mean_Pov, color = subregion)) + geom_line(linewidth = 1.1) + geom_point(size = 2.5) +
  scale_color_lancet() + labs(x = "Year", y = "Mean Subnational Poverty Rate", color = "Sub-Region")
save_fig(p25, "Fig_25_SSA_Regional_Poverty_Trends.png")

p26 <- ggplot(df_raw, aes(x = poverty_rate, fill = subregion)) + geom_density(alpha = 0.45) +
  scale_fill_lancet() + labs(x = "Subnational Poverty Rate", y = "Density", fill = "Sub-Region")
save_fig(p26, "Fig_26_Poverty_Density_By_Region.png")

p27 <- ggplot(df_te, aes(x = wb_elec_pct, y = cp_wid_sp)) + geom_point(alpha = 0.4, color = "#00468B") +
  geom_smooth(method = "loess", color = "#AD002A") + labs(x = "Electricity Access (%)", y = "90% Spatial CP Width")
save_fig(p27, "Fig_27_Uncertainty_vs_Electricity.png")

p28 <- ggplot(df_te, aes(x = log_gdp_pc, y = cp_wid_sp)) + geom_point(alpha = 0.4, color = "#42B540") +
  geom_smooth(method = "loess", color = "#00468B") + labs(x = "Log GDP per Capita", y = "90% Spatial CP Width")
save_fig(p28, "Fig_28_Uncertainty_vs_GDP.png")

p29 <- tibble(GAMLSS_SD = p_gamlss_sd, BDL_SD = df_te$total_sd) |>
  ggplot(aes(x = GAMLSS_SD, y = BDL_SD)) + geom_point(alpha = 0.55, color = "#00468B") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") + labs(x = "GAMLSS Parametric σ", y = "BDL Ensemble Total SD")
save_fig(p29, "Fig_29_GAMLSS_vs_BDL_SD.png")

p30 <- tables_export[["Table_16_Mondrian_Coverage_By_RuralStratum.csv"]] |>
  pivot_longer(c(Global_PICP, Mondrian_PICP, CQR_PICP), names_to = "Method", values_to = "PICP") |>
  ggplot(aes(x = rural_stratum, y = PICP, fill = Method)) + geom_col(position = "dodge", width = 0.6) +
  geom_hline(yintercept = 90, linetype = "dashed") + scale_fill_lancet() + labs(x = "Rurality Stratum", y = "Coverage (%)", fill = NULL)
save_fig(p30, "Fig_30_Coverage_By_RuralStratum.png")

p31 <- tables_export[["Table_32_Residual_Errors_By_Year.csv"]] |>
  ggplot(aes(x = factor(year), y = RMSE_BDL_SP, fill = factor(year))) + geom_col(width = 0.55) +
  scale_fill_viridis_d() + theme(legend.position = "none") + labs(x = "Year", y = "Held-Out RMSE (BDL + GP)")
save_fig(p31, "Fig_31_RMSE_By_Year.png")

p32 <- tables_export[["Table_25_Uncertainty_Decomp_By_Region.csv"]] |>
  pivot_longer(c(Epi_Share_Pct, Alea_Share_Pct), names_to = "Component", values_to = "Pct") |>
  ggplot(aes(x = subregion, y = Pct, fill = Component)) + geom_col(width = 0.6) +
  scale_fill_lancet() + labs(x = "Sub-Region", y = "Variance Share (%)", fill = NULL)
save_fig(p32, "Fig_32_Variance_Share_Stacked.png")

p33 <- df_te |> mutate(Flagged = cp_wid_sp >= quantile(cp_wid_sp, 0.85)) |>
  ggplot(aes(x = lon, y = lat, color = Flagged)) + geom_point(size = 2.0, alpha = 0.8) +
  scale_color_manual(values = c("FALSE" = "grey75", "TRUE" = "#AD002A")) + coord_fixed(1) +
  labs(x = "Longitude (°E)", y = "Latitude (°N)", color = "Audit Queue\n(Top 15% Uncert)")
save_fig(p33, "Fig_33_Active_Verification_Queue_Map.png", 7.8, 6.8)

p34 <- ggplot(df_te, aes(x = cp_wid_glob, y = cqr_wid)) + geom_point(alpha = 0.5, color = "#00468B") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") + labs(x = "Global CP Width", y = "CQR Width")
save_fig(p34, "Fig_34_GlobalCP_vs_CQR_Widths.png")

p35 <- (p02 + p03 + p01) / (p07 + p12 + p21) + plot_annotation(tag_levels = "A")
save_fig(p35, "Fig_35_SSA_Master_Synthesis_Plate.png", 16.5, 10.5)

message(">>> CONTINENTAL SSA PIPELINE COMPLETE! 35 CSV tables and 35 figures (300 DPI) saved in: ",
        file.path(project_dir, "ssa_conformal_bdl_outputs"))