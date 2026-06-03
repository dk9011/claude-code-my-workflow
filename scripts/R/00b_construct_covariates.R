# =============================================================================
# 00b_construct_covariates.R
# Constructs industry-level covariates for the binary DiD covariate controls.
#
# Covariates:
#   1. Asset tangibility (ppent / at)  — Compustat; pre-period median by NAICS-4.
#      Proxy for collateral-based access to private credit (Rajan & Zingales 1998).
#      Low tangibility → harder to secure private loans → more reliant on ExIm-
#      style programs. Motivates why high-ExIm industries trend differently.
#
#   2. Small business share (emp < 20 / total emp) — CBP; pre-period mean.
#      Small firms face tighter external finance constraints (they lack Compustat
#      coverage and rely more on trade credit and government-backed programs).
#      Industries with more small businesses may have different financing dynamics.
#
#   3. Labor productivity index (2007=100) — BLS MFP data; pre-period mean.
#      3-digit NAICS only. Controls for the possibility that high-productivity
#      industries have different secular export growth paths.
#
# Sources:
#   Compustat:  data/raw/compustat_fundamentals_0227.dta
#   CBP:        data/raw/cbp[07-14]us.txt  (County Business Patterns, 2007-2014)
#   MFP:        data/raw/mfp_by_industry_and_measure_data_only.xlsx
#   Crosswalk:  data/raw/sic_to_naics2002_crosswalk.csv
#
# Output:
#   scripts/R/_outputs/industry_covariates.rds  — NAICS-4 × covariate table
# =============================================================================

suppressPackageStartupMessages({
  for (pkg in c("tidyverse", "here", "haven", "readxl")) {
    if (!requireNamespace(pkg, quietly = TRUE))
      stop(sprintf("Install '%s' first: install.packages('%s')", pkg, pkg))
    library(pkg, character.only = TRUE)
  }
})

RAW_DIR <- here("data", "raw")
OUT_DIR <- here("scripts", "R", "_outputs")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

PRE_YEARS <- 2007:2014   # CBP and Compustat pre-period

# ---------------------------------------------------------------------------
# 1. SIC-to-NAICS4 crosswalk
# ---------------------------------------------------------------------------

message("Loading SIC-to-NAICS crosswalk...")

xwalk <- read_csv(
  file.path(RAW_DIR, "sic_to_naics2002_crosswalk.csv"),
  col_types = cols(sic = col_character(), naics6 = col_character()),
  show_col_types = FALSE
) |>
  mutate(
    sic    = str_pad(sic, 4, pad = "0"),
    naics4 = substr(naics6, 1, 4)
  ) |>
  # Keep only manufacturing NAICS (31-33)
  filter(grepl("^3[1-3]", naics4)) |>
  # For SIC codes that map to multiple NAICS4, take most common NAICS4
  count(sic, naics4) |>
  group_by(sic) |>
  slice_max(n, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  select(sic, naics4)

message(sprintf("  Crosswalk: %d SIC → NAICS-4 mappings", nrow(xwalk)))

# ---------------------------------------------------------------------------
# 2. Asset tangibility from Compustat
#
# Asset tangibility = ppent (net plant, property & equipment) / at (total assets)
# Following Braun (2003) and Manova (2013): higher tangibility → more
# collateralizable assets → easier access to external finance.
#
# Strategy: use naics field where nchar >= 4; fall back to SIC crosswalk.
# Winsorize at 1/99% within manufacturing to trim outlier firm-years.
# Aggregate: median per NAICS-4 × year, then mean across 2007-2014.
# ---------------------------------------------------------------------------

message("\nLoading Compustat...")

comp_raw <- read_dta(file.path(RAW_DIR, "compustat_fundamentals_0227.dta")) |>
  filter(fyear %in% PRE_YEARS) |>
  mutate(
    sic  = str_pad(as.character(sic),  4, pad = "0"),
    naics_raw = as.character(naics)
  )

message(sprintf("  Compustat pre-period firm-years: %s", format(nrow(comp_raw), big.mark = ",")))

# Assign NAICS-4: prefer Compustat naics where >= 4 chars, else crosswalk
comp <- comp_raw |>
  mutate(
    naics4_direct = if_else(nchar(naics_raw) >= 4, substr(naics_raw, 1, 4), NA_character_)
  ) |>
  left_join(xwalk, by = "sic", suffix = c("_direct", "_xwalk")) |>
  mutate(
    naics4 = coalesce(naics4_direct, naics4)
  ) |>
  filter(grepl("^3[1-3]", naics4), !is.na(at), at > 0, !is.na(ppent))

message(sprintf("  Manufacturing firm-years with valid at/ppent: %s", format(nrow(comp), big.mark = ",")))
message(sprintf("  Distinct NAICS-4 codes: %d", n_distinct(comp$naics4)))

# Compute asset tangibility per firm-year; winsorize at 1/99%
winsorize <- function(x, p = 0.01) {
  lo <- quantile(x, p,     na.rm = TRUE)
  hi <- quantile(x, 1 - p, na.rm = TRUE)
  pmin(pmax(x, lo), hi)
}

comp <- comp |>
  mutate(
    asset_tang = winsorize(ppent / at),
    roa        = if_else(!is.na(ebit) & at > 0, winsorize(ebit / at), NA_real_)
  )

# Aggregate: median per NAICS-4 × year, then mean across years
asset_tang_panel <- comp |>
  group_by(naics4, fyear) |>
  summarise(
    asset_tang_yr = median(asset_tang, na.rm = TRUE),
    roa_yr        = median(roa,        na.rm = TRUE),
    n_firms       = n(),
    .groups = "drop"
  )

asset_tang_final <- asset_tang_panel |>
  group_by(naics4) |>
  summarise(
    asset_tangibility = mean(asset_tang_yr, na.rm = TRUE),
    roa_mean          = mean(roa_yr,        na.rm = TRUE),
    n_firm_years      = sum(n_firms),
    .groups = "drop"
  )

message(sprintf("  Asset tangibility computed for %d NAICS-4 industries", nrow(asset_tang_final)))
message(sprintf("  Mean tangibility: %.3f | SD: %.3f | Range: [%.3f, %.3f]",
  mean(asset_tang_final$asset_tangibility, na.rm = TRUE),
  sd(asset_tang_final$asset_tangibility,   na.rm = TRUE),
  min(asset_tang_final$asset_tangibility,  na.rm = TRUE),
  max(asset_tang_final$asset_tangibility,  na.rm = TRUE)))

# ---------------------------------------------------------------------------
# 3. Small business share from CBP
#
# Small business share = employees in firms with 1-19 workers / total employees.
# Source: County Business Patterns national files, 2007-2014.
# NAICS codes in CBP: 4-digit codes appear as "3111//" (4 digits + 2 slashes).
# Filter to lfo == "-" (aggregate across all legal forms).
# ---------------------------------------------------------------------------

message("\nLoading CBP files (2007-2014)...")

cbp_years <- setNames(
  sprintf("cbp%sus.txt", c(7:9, 10:14)),
  as.character(c(2007:2014))
)

read_cbp_year <- function(path, year) {
  df <- read_csv(
    path,
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  ) |>
    # 4-digit manufacturing: "3111//" format (national CBP has no lfo column)
    filter(grepl("^3[1-3][0-9]{2}//$", naics)) |>
    mutate(
      naics4 = substr(naics, 1, 4),
      year   = as.integer(year),
      # Convert employment columns to numeric; suppressed values ("") → NA
      emp    = as.numeric(emp),
      e1_4   = as.numeric(e1_4),
      e5_9   = as.numeric(e5_9),
      e10_19 = as.numeric(e10_19)
    ) |>
    select(naics4, year, emp, e1_4, e5_9, e10_19)
  df
}

cbp_list <- imap(
  cbp_years,
  \(fname, yr) read_cbp_year(file.path(RAW_DIR, fname), yr)
)

cbp_all <- bind_rows(cbp_list)

message(sprintf("  CBP rows loaded: %s (%d industry-years)",
  format(nrow(cbp_all), big.mark = ","), nrow(cbp_all)))

# Compute small business share per industry-year; drop if emp == 0 or NA
cbp_panel <- cbp_all |>
  filter(!is.na(emp), emp > 0) |>
  mutate(
    small_emp       = rowSums(cbind(e1_4, e5_9, e10_19), na.rm = TRUE),
    small_biz_share = small_emp / emp
  )

# Average across years
small_biz_final <- cbp_panel |>
  group_by(naics4) |>
  summarise(
    small_biz_share = mean(small_biz_share, na.rm = TRUE),
    n_cbp_years     = n(),
    .groups = "drop"
  )

message(sprintf("  Small biz share computed for %d NAICS-4 industries", nrow(small_biz_final)))
message(sprintf("  Mean small biz share: %.3f | SD: %.3f | Range: [%.3f, %.3f]",
  mean(small_biz_final$small_biz_share, na.rm = TRUE),
  sd(small_biz_final$small_biz_share,   na.rm = TRUE),
  min(small_biz_final$small_biz_share,  na.rm = TRUE),
  max(small_biz_final$small_biz_share,  na.rm = TRUE)))

# ---------------------------------------------------------------------------
# 4. Labor productivity from BLS MFP
#
# Source: BLS Multi-Factor Productivity by industry, 2007=100 index.
# Available at 3-digit NAICS only; merged at 3-digit level.
# Pre-period average 2007-2014 of the 2007=100 index level.
# ---------------------------------------------------------------------------

message("\nLoading BLS MFP data...")

mfp_raw <- read_excel(
  file.path(RAW_DIR, "mfp_by_industry_and_measure_data_only.xlsx"),
  sheet = 2,
  skip  = 1   # row 1 is a title; row 2 (skip=1) contains column headers
)

# The column structure: Industry | Industry Sector | Industry Digit | Measure | Units | 1987...2019
# Rename first five columns explicitly
names(mfp_raw)[1:5] <- c("industry", "sector", "digit", "measure", "units")

mfp <- mfp_raw |>
  # 3-digit manufacturing: "3XX - ..." pattern in industry, digit == "3-Digit"
  filter(
    grepl("^3[1-3][0-9] -", industry),
    digit   == "3-Digit",
    measure == "Labor productivity",   # BLS uses lowercase 'p'
    units   == "2007=100"
  ) |>
  mutate(naics3 = substr(industry, 1, 3)) |>
  # Pivot year columns to long; force character to handle mixed types from n.a. cells
  pivot_longer(
    cols             = matches("^(199|200|201)[0-9]$"),
    names_to         = "year",
    values_to        = "lp_index",
    values_transform = list(lp_index = as.character)
  ) |>
  mutate(
    year     = as.integer(year),
    lp_index = suppressWarnings(as.numeric(lp_index))
  ) |>
  filter(year %in% PRE_YEARS, !is.na(lp_index))

lp_final <- mfp |>
  group_by(naics3) |>
  summarise(
    labor_productivity = mean(lp_index, na.rm = TRUE),
    .groups = "drop"
  )

message(sprintf("  Labor productivity computed for %d 3-digit NAICS industries", nrow(lp_final)))
message(sprintf("  Mean LP index (2007=100): %.1f | Range: [%.1f, %.1f]",
  mean(lp_final$labor_productivity, na.rm = TRUE),
  min(lp_final$labor_productivity,  na.rm = TRUE),
  max(lp_final$labor_productivity,  na.rm = TRUE)))

# ---------------------------------------------------------------------------
# 5. Merge all covariates to a single NAICS-4 table
# ---------------------------------------------------------------------------

message("\nMerging covariates...")

# Start from all manufacturing NAICS-4 with at least one covariate
all_naics4 <- sort(union(asset_tang_final$naics4, small_biz_final$naics4))

industry_covariates <- tibble(naics4 = all_naics4) |>
  filter(grepl("^3[1-3]", naics4)) |>
  left_join(asset_tang_final |> select(naics4, asset_tangibility, roa_mean),
            by = "naics4") |>
  left_join(small_biz_final  |> select(naics4, small_biz_share),
            by = "naics4") |>
  mutate(naics3 = substr(naics4, 1, 3)) |>
  left_join(lp_final, by = "naics3") |>
  select(-naics3)

message(sprintf("  Final covariate table: %d NAICS-4 industries", nrow(industry_covariates)))
message(sprintf("  Coverage — asset_tangibility: %d | small_biz_share: %d | labor_productivity: %d",
  sum(!is.na(industry_covariates$asset_tangibility)),
  sum(!is.na(industry_covariates$small_biz_share)),
  sum(!is.na(industry_covariates$labor_productivity))))

# ---------------------------------------------------------------------------
# 6. Summary: correlations with ExIm intensity
# ---------------------------------------------------------------------------

message("\nCorrelations with ExIm intensity (among primary sample industries):")

treatment <- readRDS(file.path(OUT_DIR, "treatment_intensity.rds"))

check <- treatment |>
  filter(grepl("^3[1-3]", naics4), naics4 != "3364") |>
  left_join(industry_covariates, by = "naics4")

cors <- check |>
  summarise(
    cor_tang = cor(ExImIntensity_k, asset_tangibility, use = "complete.obs"),
    cor_smb  = cor(ExImIntensity_k, small_biz_share,   use = "complete.obs"),
    cor_lp   = cor(ExImIntensity_k, labor_productivity, use = "complete.obs")
  )

message(sprintf("  Cor(ExImIntensity, asset_tangibility): %+.3f", cors$cor_tang))
message(sprintf("  Cor(ExImIntensity, small_biz_share):   %+.3f", cors$cor_smb))
message(sprintf("  Cor(ExImIntensity, labor_productivity):%+.3f", cors$cor_lp))
message("  (High correlation → control absorbs treatment variation; use with care)")

# ---------------------------------------------------------------------------
# 7. Save
# ---------------------------------------------------------------------------

saveRDS(industry_covariates, file.path(OUT_DIR, "industry_covariates.rds"))
message(sprintf("\nSaved industry_covariates.rds (%d NAICS-4 industries)", nrow(industry_covariates)))
message("  Columns: naics4, asset_tangibility, roa_mean, small_biz_share, labor_productivity")
