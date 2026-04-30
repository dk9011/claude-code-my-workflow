# =============================================================================
# 02_analyze.R
# Construct ExImIntensity_k, build the estimation panel, and estimate:
#   (1) Baseline TWFE DiD
#   (2) Event study (monthly coefficients)
#
# Treatment variable:
#   ExImIntensity_k = Σ(2006-2014) ExImAuth_k / Σ(2006-2014) USExports_k
#
# Baseline specification:
#   log(Exports_kt) = α_k + α_t + β × (ExImIntensity_k × Post_t) + ε_kt
#   where Post_t = 1 if date ≥ 2015-07-01 (after June 30 charter lapse)
#
# Sample: manufacturing NAICS 31–33; NAICS 3364 (Aerospace) excluded from
#   primary spec — high-intensity but financially unconstrained (Boeing).
#
# Outputs (saved to scripts/R/_outputs/):
#   treatment_intensity.rds  — ExImIntensity_k cross-section
#   analysis_panel.rds       — NAICS-4 × month estimation panel
#   did_baseline.rds         — fixest model object (main DiD)
#   did_event.rds            — fixest model object (event study)
#
# DATA APPENDIX NOTE [DA-6]:
#   Manufacturing industries with zero recorded exports in 2006–2014 are
#   excluded (treatment intensity undefined). See console output for list.
#
# DATA APPENDIX NOTE [DA-7]:
#   NAICS-4 × month cells with zero aggregate exports are dropped before
#   log transformation. These are structural zeros (all trading partners
#   recorded zero exports in that month for that industry), not missing data.
# =============================================================================

suppressPackageStartupMessages({
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("Install 'fixest' first: install.packages('fixest')")
  }
  library(tidyverse)
  library(here)
  library(lubridate)
  library(fixest)
})

OUT_DIR <- here("scripts", "R", "_outputs")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. Load inputs
# ---------------------------------------------------------------------------

message("Loading inputs...")
exim  <- readRDS(file.path(OUT_DIR, "exim_by_naics4_year.rds"))
trade <- readRDS(file.path(OUT_DIR, "trade_panel.rds"))

message(sprintf("  ExIm panel:   %s rows, %d NAICS-4, years %d–%d",
  format(nrow(exim), big.mark = ","),
  n_distinct(exim$naics4),
  min(exim$calendar_year), max(exim$calendar_year)
))
message(sprintf("  Trade panel:  %s rows, %d NAICS-4, %d countries",
  format(nrow(trade), big.mark = ","),
  n_distinct(trade$naics4),
  n_distinct(trade$country)
))

# ---------------------------------------------------------------------------
# 2. Construct ExImIntensity_k
#
# Pre-period: 2006-2014 (before shutdown; avoids contamination from the
# 2015 lapse and post-reauthorization adjustment).
# ---------------------------------------------------------------------------

PRE_YEARS <- 2006:2014

message("\nConstructing ExImIntensity_k over pre-period ", min(PRE_YEARS), "–", max(PRE_YEARS), "...")

# Numerator: total Ex-Im authorizations per NAICS-4, 2006-2014
exim_pre <- exim |>
  filter(calendar_year %in% PRE_YEARS) |>
  group_by(naics4) |>
  summarise(exim_auth_usd = sum(total_authorized_usd, na.rm = TRUE), .groups = "drop")

# Denominator: total US exports per NAICS-4, 2006-2014 (sum over all countries + months)
exports_pre <- trade |>
  filter(type == "exports", year(date) %in% PRE_YEARS) |>
  group_by(naics4) |>
  summarise(exports_pre_usd = sum(value_usd, na.rm = TRUE), .groups = "drop")

# Join and compute ratio
treatment_intensity <- exports_pre |>
  left_join(exim_pre, by = "naics4") |>
  mutate(exim_auth_usd = replace_na(exim_auth_usd, 0)) |>
  mutate(ExImIntensity_k = exim_auth_usd / exports_pre_usd)

# Drop industries with zero pre-period exports (ratio undefined) [DA-6]
zero_exp <- treatment_intensity |> filter(exports_pre_usd == 0)
if (nrow(zero_exp) > 0L) {
  warning(sprintf("[DA-6] %d industries with zero pre-period exports dropped: %s",
    nrow(zero_exp), paste(zero_exp$naics4, collapse = ", ")))
}
treatment_intensity <- treatment_intensity |> filter(exports_pre_usd > 0)

# Sanity check: NAICS 3364 (Aerospace) should have the highest intensity
top10 <- treatment_intensity |>
  arrange(desc(ExImIntensity_k)) |>
  slice_head(n = 10) |>
  select(naics4, ExImIntensity_k, exim_auth_usd, exports_pre_usd)

message("\nTop 10 industries by ExImIntensity_k:")
print(top10)

naics3364_intensity <- treatment_intensity |> filter(naics4 == "3364") |> pull(ExImIntensity_k)
if (length(naics3364_intensity) > 0) {
  message(sprintf("\nNAICS 3364 (Aerospace) intensity: %.4f (rank %d of %d)",
    naics3364_intensity,
    sum(treatment_intensity$ExImIntensity_k >= naics3364_intensity),
    nrow(treatment_intensity)
  ))
}

saveRDS(treatment_intensity, file.path(OUT_DIR, "treatment_intensity.rds"))
message(sprintf("Saved treatment_intensity.rds: %d industries", nrow(treatment_intensity)))

# ---------------------------------------------------------------------------
# 3. Build estimation panel
#
# Unit: NAICS-4 × month (exports summed across all trading partners)
# Sample: manufacturing (31xx–33xx), NAICS 3364 excluded from primary spec
# ---------------------------------------------------------------------------

message("\nBuilding estimation panel...")

# Aggregate to NAICS-4 × month
panel_raw <- trade |>
  filter(type == "exports") |>
  group_by(naics4, date) |>
  summarise(exports_usd = sum(value_usd, na.rm = TRUE), .groups = "drop")

n_total   <- nrow(panel_raw)
n_ind_all <- n_distinct(panel_raw$naics4)

# Restrict to manufacturing (NAICS 31-33)
panel_mfg <- panel_raw |>
  filter(grepl("^3[1-3]", naics4))

n_ind_mfg <- n_distinct(panel_mfg$naics4)
message(sprintf("  All industries: %d NAICS-4, %s obs",
  n_ind_all, format(n_total, big.mark = ",")))
message(sprintf("  Manufacturing (31-33): %d NAICS-4, %s obs",
  n_ind_mfg, format(nrow(panel_mfg), big.mark = ",")))

# Exclude NAICS 3364 (primary spec)
panel_primary <- panel_mfg |> filter(naics4 != "3364")
message(sprintf("  Excluding NAICS 3364: %d NAICS-4, %s obs",
  n_distinct(panel_primary$naics4), format(nrow(panel_primary), big.mark = ",")))

# Merge treatment intensity (inner join: keeps only industries with valid intensity)
panel_primary <- panel_primary |>
  inner_join(
    treatment_intensity |> select(naics4, ExImIntensity_k),
    by = "naics4"
  )

n_ind_with_intensity <- n_distinct(panel_primary$naics4)
message(sprintf("  After merging treatment: %d NAICS-4", n_ind_with_intensity))

# Drop zero-export observations before log transformation [DA-7]
n_zeros <- sum(panel_primary$exports_usd == 0)
pct_zeros <- 100 * n_zeros / nrow(panel_primary)
if (n_zeros > 0L) {
  message(sprintf("[DA-7] Dropping %s zero-export obs (%.1f%% of manufacturing panel)",
    format(n_zeros, big.mark = ","), pct_zeros))
}
panel_primary <- panel_primary |> filter(exports_usd > 0)

# Create DiD variables
SHUTDOWN_DATE <- ymd("2015-07-01")   # first full month after June 30 lapse
REF_DATE      <- ymd("2015-06-01")   # reference month for event study (t = 0)

panel <- panel_primary |>
  mutate(
    log_exports = log(exports_usd),
    post        = as.integer(date >= SHUTDOWN_DATE),
    # Pre-compute treatment × post interaction to avoid factor-level collinearity
    # in feols() when post is logical: β on this term is the DiD estimator.
    treatment   = ExImIntensity_k * as.integer(date >= SHUTDOWN_DATE),
    event_time  = as.integer(
      interval(REF_DATE, floor_date(date, "month")) %/% months(1)
    )
  )

message(sprintf(
  "\nEstimation panel: %d industries × %d months = %s obs",
  n_distinct(panel$naics4),
  n_distinct(panel$date),
  format(nrow(panel), big.mark = ",")
))
message(sprintf("  Pre-period (post=FALSE): %s obs | Post-period (post=TRUE): %s obs",
  format(sum(!panel$post), big.mark = ","),
  format(sum(panel$post),  big.mark = ",")
))

saveRDS(panel, file.path(OUT_DIR, "analysis_panel.rds"))
message("Saved analysis_panel.rds")

# ---------------------------------------------------------------------------
# 4. Baseline TWFE DiD
#
# log(Exports_kt) = α_k + α_t + β × (ExImIntensity_k × Post_t) + ε_kt
# Industry and year-month FEs; SEs clustered at NAICS-4 level.
# ---------------------------------------------------------------------------

message("\n--- Baseline TWFE DiD ---")

did_baseline <- feols(
  log_exports ~ treatment | naics4 + date,
  data    = panel,
  cluster = ~naics4
)

print(summary(did_baseline))

saveRDS(did_baseline, file.path(OUT_DIR, "did_baseline.rds"))
message("Saved did_baseline.rds")

# ---------------------------------------------------------------------------
# 5. Event Study
#
# log(Exports_kt) = α_k + α_t + Σ_τ β_τ × (ExImIntensity_k × 1[event_time=τ]) + ε_kt
# Reference period: event_time = 0 (June 2015, month of shutdown)
# Window: -36 to +48 months (Jan 2012 – Jun 2019)
# ---------------------------------------------------------------------------

message("\n--- Event Study ---")

EVENT_PRE  <- -36L
EVENT_POST <-  48L

did_event <- feols(
  log_exports ~ i(event_time, ExImIntensity_k, ref = 0L) | naics4 + date,
  data    = panel |> filter(event_time >= EVENT_PRE, event_time <= EVENT_POST),
  cluster = ~naics4
)

print(summary(did_event))

# Pre-trend test: joint significance of pre-period coefficients (event_time < 0)
pre_coefs <- grep("event_time::-[0-9]", names(coef(did_event)), value = TRUE)
if (length(pre_coefs) > 1L) {
  message("\nPre-trend joint F-test (all coefficients for event_time < 0):")
  print(wald(did_event, pre_coefs))
} else {
  message("Insufficient pre-period coefficients for joint F-test.")
}

saveRDS(did_event, file.path(OUT_DIR, "did_event.rds"))
message("Saved did_event.rds")

# ---------------------------------------------------------------------------
# 6. Final summary
# ---------------------------------------------------------------------------

message(sprintf("\n=== Analysis complete ==="))
message(sprintf("  Sample:         %d manufacturing NAICS-4 industries (excl. 3364)",
  n_distinct(panel$naics4)))
message(sprintf("  Period:         %s to %s",
  format(min(panel$date), "%Y-%m"),
  format(max(panel$date), "%Y-%m")
))
message(sprintf("  Baseline β:     %.4f (SE: %.4f)",
  coef(did_baseline)["treatment"],
  se(did_baseline)["treatment"]
))
message(sprintf("  Outputs saved to: %s", OUT_DIR))
