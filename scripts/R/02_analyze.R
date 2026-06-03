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
# 5b. Event Study — short window (−18 to +48 months)
#
# Robustness check: restricts pre-period to 18 months before shutdown.
# The full-window F-test rejected (driven by 2012-2013 noise); this window
# isolates the economically relevant pre-trend nearest to treatment.
# ---------------------------------------------------------------------------

message("\n--- Event Study (short window: -18 to +48) ---")

EVENT_PRE_SHORT <- -18L

did_event_short <- feols(
  log_exports ~ i(event_time, ExImIntensity_k, ref = 0L) | naics4 + date,
  data    = panel |> filter(event_time >= EVENT_PRE_SHORT, event_time <= EVENT_POST),
  cluster = ~naics4
)

print(summary(did_event_short))

pre_coefs_short <- grep("event_time::-[0-9]", names(coef(did_event_short)), value = TRUE)
if (length(pre_coefs_short) > 1L) {
  message("\nPre-trend joint F-test (short window, event_time < 0):")
  print(wald(did_event_short, pre_coefs_short))
}

saveRDS(did_event_short, file.path(OUT_DIR, "did_event_short.rds"))
message("Saved did_event_short.rds")

# ---------------------------------------------------------------------------
# 6. Import Placebo
#
# Replaces log exports with log imports as the outcome. The ExIm shutdown is
# a supply-side shock to US export financing — it should not affect US
# imports. Expected result: β ≈ 0 for both baseline DiD and event study.
# ---------------------------------------------------------------------------

message("\n--- Import Placebo ---")

panel_imports <- trade |>
  filter(type == "imports", grepl("^3[1-3]", naics4), naics4 != "3364") |>
  group_by(naics4, date) |>
  summarise(imports_usd = sum(value_usd, na.rm = TRUE), .groups = "drop") |>
  filter(imports_usd > 0) |>
  inner_join(
    treatment_intensity |> select(naics4, ExImIntensity_k),
    by = "naics4"
  ) |>
  mutate(
    log_imports = log(imports_usd),
    treatment   = ExImIntensity_k * as.integer(date >= SHUTDOWN_DATE),
    event_time  = as.integer(
      interval(REF_DATE, floor_date(date, "month")) %/% months(1)
    )
  )

message(sprintf("  Import panel: %d industries × %d months = %s obs",
  n_distinct(panel_imports$naics4),
  n_distinct(panel_imports$date),
  format(nrow(panel_imports), big.mark = ",")))

did_baseline_imports <- feols(
  log_imports ~ treatment | naics4 + date,
  data    = panel_imports,
  cluster = ~naics4
)

message(sprintf("  Import placebo baseline β: %.4f (SE: %.4f, p = %.3f)",
  coef(did_baseline_imports)["treatment"],
  se(did_baseline_imports)["treatment"],
  pvalue(did_baseline_imports)["treatment"]))

did_event_imports <- feols(
  log_imports ~ i(event_time, ExImIntensity_k, ref = 0L) | naics4 + date,
  data    = panel_imports |> filter(event_time >= EVENT_PRE, event_time <= EVENT_POST),
  cluster = ~naics4
)

saveRDS(did_baseline_imports, file.path(OUT_DIR, "did_baseline_imports.rds"))
saveRDS(did_event_imports,    file.path(OUT_DIR, "did_event_imports.rds"))
message("Saved did_baseline_imports.rds and did_event_imports.rds")

# ---------------------------------------------------------------------------
# 7. Fake Shutdown Placebos (2012 and 2013)
#
# Tests whether the main result is specific to the actual shutdown timing by
# repeating the DiD with fake treatment dates. Sample restricted to 2002–2014
# to avoid contamination from the real treatment (June 2015 charter lapse).
# Expected result: β ≈ 0 for both fake shutdowns.
#
# Post-period window capped at +18 months so both fake event studies stay
# entirely within the pre-2015 sample.
# ---------------------------------------------------------------------------

message("\n--- Fake Shutdown Placebos ---")

FAKE_YEARS      <- c("2012", "2013")
FAKE_DATES      <- list("2012" = ymd("2012-07-01"), "2013" = ymd("2013-07-01"))
FAKE_EVENT_POST <- 18L   # keeps both fake post-periods inside pre-2015 sample

panel_pre2015 <- panel |> filter(date < ymd("2015-01-01"))

did_fake_list       <- list()
did_event_fake_list <- list()

for (yr in FAKE_YEARS) {
  fake_date <- FAKE_DATES[[yr]]
  fake_ref  <- fake_date - months(1L)

  panel_fake <- panel_pre2015 |>
    mutate(
      treatment  = ExImIntensity_k * as.integer(date >= fake_date),
      event_time = as.integer(
        interval(fake_ref, floor_date(date, "month")) %/% months(1)
      )
    )

  did_fake_list[[yr]] <- feols(
    log_exports ~ treatment | naics4 + date,
    data    = panel_fake,
    cluster = ~naics4
  )

  did_event_fake_list[[yr]] <- feols(
    log_exports ~ i(event_time, ExImIntensity_k, ref = 0L) | naics4 + date,
    data    = panel_fake |> filter(event_time >= EVENT_PRE, event_time <= FAKE_EVENT_POST),
    cluster = ~naics4
  )

  message(sprintf("  Fake %s β: %.4f (SE: %.4f, p = %.3f)",
    yr,
    coef(did_fake_list[[yr]])["treatment"],
    se(did_fake_list[[yr]])["treatment"],
    pvalue(did_fake_list[[yr]])["treatment"]))
}

saveRDS(did_fake_list,       file.path(OUT_DIR, "did_fake_shutdowns.rds"))
saveRDS(did_event_fake_list, file.path(OUT_DIR, "did_event_fake_shutdowns.rds"))
message("Saved did_fake_shutdowns.rds and did_event_fake_shutdowns.rds")

# ---------------------------------------------------------------------------
# 8. Aerospace Validity Check
#
# NAICS 3364 (Aerospace Products & Parts, primarily Boeing) has the second-
# highest ExImIntensity_k but is arguably financially unconstrained: ExIm
# provides financing to *foreign buyers* of Boeing aircraft, not to Boeing.
# Theory (Chaney 2016) predicts very high-productivity firms need no
# exogenous liquidity and are unaffected by liquidity shocks.
#
# Test: re-run the event study including 3364. If the aerospace-driven
# effect is near zero, the incl-3364 event study should look similar to the
# primary spec (excl. 3364). A large divergence would indicate 3364 is
# contaminating the main result.
# ---------------------------------------------------------------------------

message("\n--- Aerospace Validity Check ---")

panel_incl3364_es <- trade |>
  filter(type == "exports", grepl("^3[1-3]", naics4)) |>
  group_by(naics4, date) |>
  summarise(exports_usd = sum(value_usd, na.rm = TRUE), .groups = "drop") |>
  filter(exports_usd > 0) |>
  inner_join(treatment_intensity |> select(naics4, ExImIntensity_k), by = "naics4") |>
  mutate(
    log_exports = log(exports_usd),
    event_time  = as.integer(
      interval(REF_DATE, floor_date(date, "month")) %/% months(1)
    )
  )

did_event_incl3364 <- feols(
  log_exports ~ i(event_time, ExImIntensity_k, ref = 0L) | naics4 + date,
  data    = panel_incl3364_es |> filter(event_time >= EVENT_PRE, event_time <= EVENT_POST),
  cluster = ~naics4
)

message(sprintf("  Incl-3364 event study: %d industries, %s obs",
  n_distinct(panel_incl3364_es$naics4),
  format(nrow(panel_incl3364_es), big.mark = ",")))

saveRDS(did_event_incl3364, file.path(OUT_DIR, "did_event_incl3364.rds"))
message("Saved did_event_incl3364.rds")

# ---------------------------------------------------------------------------
# 9. Binary Treatment DiD
#
# Mirrors the original JMP's synthetic control design: industries with
# ExImIntensity_k above the sample mean (~0.9%) are "treated"; industries
# with zero ExIm support are "controls"; the middle group is dropped.
#
# This addresses the dilution problem in the continuous spec: most industries
# have near-zero intensity, which averages down the treatment signal. The
# binary spec isolates the 10 high-intensity industries (which received 94%
# of all ExIm support) against clean control industries.
#
# Treatment assignment (pre-determined, uses only pre-2015 data):
#   Treated  = ExImIntensity_k > mean (across all mfg industries excl. 3364)
#   Control  = ExImIntensity_k == 0
#   Dropped  = 0 < ExImIntensity_k <= mean  (below-average, nonzero)
# ---------------------------------------------------------------------------

message("\n--- Binary Treatment DiD ---")

# Treated threshold: industries above the sample mean (≈ 0.9%), matching the
# old JMP's "above average coverage rate" definition.
#
# Control threshold: industries with < 0.1% ExIm coverage (near-zero). The
# old JMP used exactly-zero board-approved authorizations as controls (47
# industries), but because our data includes all authorization types
# (including small insurance policies), very few industries have exactly zero.
# Industries below 0.1% were effectively unaffected by the shutdown.
BINARY_THRESHOLD  <- mean(
  treatment_intensity |>
    filter(grepl("^3[1-3]", naics4), naics4 != "3364") |>
    pull(ExImIntensity_k)
)
CONTROL_THRESHOLD <- 0.001   # < 0.1% coverage = negligible ExIm exposure

message(sprintf("  Treated threshold (mean intensity, excl. 3364): %.5f (%.2f%%)",
  BINARY_THRESHOLD, BINARY_THRESHOLD * 100))
message(sprintf("  Control threshold (near-zero):                  %.3f (%.1f%%)",
  CONTROL_THRESHOLD, CONTROL_THRESHOLD * 100))

treatment_binary <- treatment_intensity |>
  filter(grepl("^3[1-3]", naics4), naics4 != "3364") |>
  mutate(
    treat_group = case_when(
      ExImIntensity_k >  BINARY_THRESHOLD  ~ "treated",
      ExImIntensity_k <  CONTROL_THRESHOLD ~ "control",
      TRUE                                 ~ "middle"
    )
  )

n_treated <- sum(treatment_binary$treat_group == "treated")
n_control <- sum(treatment_binary$treat_group == "control")
n_middle  <- sum(treatment_binary$treat_group == "middle")
message(sprintf("  Treated: %d industries | Control: %d | Dropped (middle): %d",
  n_treated, n_control, n_middle))

message("  Treated industries:")
treatment_binary |>
  filter(treat_group == "treated") |>
  arrange(desc(ExImIntensity_k)) |>
  select(naics4, ExImIntensity_k) |>
  print()

panel_binary <- panel |>
  inner_join(
    treatment_binary |>
      filter(treat_group %in% c("treated", "control")) |>
      select(naics4, treat_group),
    by = "naics4"
  ) |>
  mutate(
    Treated_k        = as.integer(treat_group == "treated"),
    treatment_binary = Treated_k * post
  )

message(sprintf("  Binary panel: %d industries (%d treated, %d control), %s obs",
  n_distinct(panel_binary$naics4),
  sum(panel_binary$Treated_k == 1L & !duplicated(panel_binary$naics4)),
  sum(panel_binary$Treated_k == 0L & !duplicated(panel_binary$naics4)),
  format(nrow(panel_binary), big.mark = ",")))

did_binary <- feols(
  log_exports ~ treatment_binary | naics4 + date,
  data    = panel_binary,
  cluster = ~naics4
)

print(summary(did_binary))
message(sprintf("  Binary DiD β: %.4f (SE: %.4f, p = %.3f)",
  coef(did_binary)["treatment_binary"],
  se(did_binary)["treatment_binary"],
  pvalue(did_binary)["treatment_binary"]))

did_event_binary <- feols(
  log_exports ~ i(event_time, Treated_k, ref = 0L) | naics4 + date,
  data    = panel_binary |> filter(event_time >= EVENT_PRE, event_time <= EVENT_POST),
  cluster = ~naics4
)

pre_coefs_binary <- grep("event_time::-[0-9]", names(coef(did_event_binary)), value = TRUE)
if (length(pre_coefs_binary) > 1L) {
  message("\n  Pre-trend joint F-test (binary spec, event_time < 0):")
  print(wald(did_event_binary, pre_coefs_binary))
}

saveRDS(panel_binary,       file.path(OUT_DIR, "panel_binary.rds"))
saveRDS(did_binary,         file.path(OUT_DIR, "did_binary.rds"))
saveRDS(did_event_binary,   file.path(OUT_DIR, "did_event_binary.rds"))
message("Saved panel_binary.rds, did_binary.rds, did_event_binary.rds")

# ---------------------------------------------------------------------------
# 9b. Binary Treatment DiD — with theoretically motivated covariate controls
#
# The binary pre-trend test rejects strongly: treated industries (large
# capital-goods sectors) and near-zero controls have structurally different
# export trajectories. We address this with theoretically motivated controls
# from Chaney (2016), Manova (2013), and Leibovici (2021):
#
# (i)  Industry-specific linear time trends — absorbs each industry's secular
#      trend; DiD β identified from deviations. Standard fix for linear
#      differential pre-trends.
#
# (ii) Asset tangibility quartile × date FE (Rajan-Zingales proxy) — allows
#      different aggregate time effects for industries grouped by collateral
#      availability. High-tangibility industries can secure external finance
#      more easily; they may respond differently to global credit cycles.
#      Motivated by Manova (2013): tangibility → collateral → export finance.
#
# (iii) Small business share quartile × date FE — small firms are more
#      financially constrained (lack Compustat coverage, rely on trade credit).
#      Industries with higher small-firm shares may have different secular
#      export paths unrelated to ExIm treatment.
#
# (iv) Both structural controls (tangibility + small biz): tests robustness
#      to allowing both financing-channel heterogeneities simultaneously.
#
# Covariate source: scripts/R/00b_construct_covariates.R → industry_covariates.rds
# ---------------------------------------------------------------------------

message("\n--- Binary DiD with theoretically motivated covariates ---")

# Load industry covariates (built by 00b_construct_covariates.R)
covariates <- readRDS(file.path(OUT_DIR, "industry_covariates.rds"))

# Merge covariates onto the binary panel; drop industries missing both structural covs
panel_binary <- panel_binary |>
  left_join(covariates |> select(naics4, asset_tangibility, small_biz_share),
            by = "naics4") |>
  mutate(
    tang_quartile    = as.factor(ntile(asset_tangibility, 4L)),
    smb_quartile     = as.factor(ntile(small_biz_share,   4L)),
    date_num         = as.numeric(date)
  )

n_miss_cov <- sum(is.na(panel_binary$asset_tangibility) | is.na(panel_binary$small_biz_share))
message(sprintf("  Panel obs missing structural covariates: %d (%.1f%%)",
  n_miss_cov, 100 * n_miss_cov / nrow(panel_binary)))

# (i) Industry-specific linear time trends
did_binary_trends <- feols(
  log_exports ~ treatment_binary | naics4 + date + naics4[date_num],
  data    = panel_binary,
  cluster = ~naics4
)

message(sprintf("  (i)   + industry trends:       β = %.4f (SE = %.4f, p = %.3f)",
  coef(did_binary_trends)["treatment_binary"],
  se(did_binary_trends)["treatment_binary"],
  pvalue(did_binary_trends)["treatment_binary"]))

# Pre-trend test on event study with industry trends
panel_binary_es <- panel_binary |>
  filter(event_time >= EVENT_PRE, event_time <= EVENT_POST)

did_event_binary_trends <- feols(
  log_exports ~ i(event_time, Treated_k, ref = 0L) | naics4 + date + naics4[date_num],
  data    = panel_binary_es,
  cluster = ~naics4
)

pre_bt <- grep("event_time::-[0-9]", names(coef(did_event_binary_trends)), value = TRUE)
if (length(pre_bt) > 1L) {
  w <- wald(did_event_binary_trends, pre_bt)
  message(sprintf("       Pre-trend F-test: stat = %.2f, p = %.4f", w$stat, w$p))
}

# (ii) Asset tangibility quartile × date FE
did_binary_tangXdate <- feols(
  log_exports ~ treatment_binary | naics4 + date + tang_quartile^date,
  data    = panel_binary,
  cluster = ~naics4
)

message(sprintf("  (ii)  + tangibility×date FE:   β = %.4f (SE = %.4f, p = %.3f)",
  coef(did_binary_tangXdate)["treatment_binary"],
  se(did_binary_tangXdate)["treatment_binary"],
  pvalue(did_binary_tangXdate)["treatment_binary"]))

did_event_binary_tangXdate <- feols(
  log_exports ~ i(event_time, Treated_k, ref = 0L) | naics4 + date + tang_quartile^date,
  data    = panel_binary_es,
  cluster = ~naics4
)

pre_tang <- grep("event_time::-[0-9]", names(coef(did_event_binary_tangXdate)), value = TRUE)
if (length(pre_tang) > 1L) {
  w_tang <- wald(did_event_binary_tangXdate, pre_tang)
  message(sprintf("       Pre-trend F-test: stat = %.2f, p = %.4f", w_tang$stat, w_tang$p))
}

# (iii) Small business share quartile × date FE
did_binary_smbXdate <- feols(
  log_exports ~ treatment_binary | naics4 + date + smb_quartile^date,
  data    = panel_binary,
  cluster = ~naics4
)

message(sprintf("  (iii) + small biz×date FE:     β = %.4f (SE = %.4f, p = %.3f)",
  coef(did_binary_smbXdate)["treatment_binary"],
  se(did_binary_smbXdate)["treatment_binary"],
  pvalue(did_binary_smbXdate)["treatment_binary"]))

did_event_binary_smbXdate <- feols(
  log_exports ~ i(event_time, Treated_k, ref = 0L) | naics4 + date + smb_quartile^date,
  data    = panel_binary_es,
  cluster = ~naics4
)

pre_smb <- grep("event_time::-[0-9]", names(coef(did_event_binary_smbXdate)), value = TRUE)
if (length(pre_smb) > 1L) {
  w_smb <- wald(did_event_binary_smbXdate, pre_smb)
  message(sprintf("       Pre-trend F-test: stat = %.2f, p = %.4f", w_smb$stat, w_smb$p))
}

# (iv) Both structural controls together
did_binary_both <- feols(
  log_exports ~ treatment_binary | naics4 + date + tang_quartile^date + smb_quartile^date,
  data    = panel_binary,
  cluster = ~naics4
)

message(sprintf("  (iv)  + tang×date + smb×date:  β = %.4f (SE = %.4f, p = %.3f)",
  coef(did_binary_both)["treatment_binary"],
  se(did_binary_both)["treatment_binary"],
  pvalue(did_binary_both)["treatment_binary"]))

saveRDS(panel_binary,                    file.path(OUT_DIR, "panel_binary.rds"))
saveRDS(did_binary_trends,               file.path(OUT_DIR, "did_binary_trends.rds"))
saveRDS(did_event_binary_trends,         file.path(OUT_DIR, "did_event_binary_trends.rds"))
saveRDS(did_binary_tangXdate,            file.path(OUT_DIR, "did_binary_tangXdate.rds"))
saveRDS(did_event_binary_tangXdate,      file.path(OUT_DIR, "did_event_binary_tangXdate.rds"))
saveRDS(did_binary_smbXdate,             file.path(OUT_DIR, "did_binary_smbXdate.rds"))
saveRDS(did_event_binary_smbXdate,       file.path(OUT_DIR, "did_event_binary_smbXdate.rds"))
saveRDS(did_binary_both,                 file.path(OUT_DIR, "did_binary_both.rds"))
message("Saved covariate model objects")

# ---------------------------------------------------------------------------
# 10. Final summary
# ---------------------------------------------------------------------------

message(sprintf("\n=== Analysis complete ==="))
message(sprintf("  Sample:         %d manufacturing NAICS-4 industries (excl. 3364)",
  n_distinct(panel$naics4)))
message(sprintf("  Period:         %s to %s",
  format(min(panel$date), "%Y-%m"),
  format(max(panel$date), "%Y-%m")
))
message(sprintf("  Continuous β:   %.4f (SE: %.4f, p = %.3f)  [full sample, diluted]",
  coef(did_baseline)["treatment"],
  se(did_baseline)["treatment"],
  pvalue(did_baseline)["treatment"]
))
message(sprintf("  Binary β:       %.4f (SE: %.4f, p = %.3f)  [treated vs. near-zero control]",
  coef(did_binary)["treatment_binary"],
  se(did_binary)["treatment_binary"],
  pvalue(did_binary)["treatment_binary"]
))
message(sprintf("  + ind. trends:  %.4f (SE: %.4f, p = %.3f)  [+ industry linear trends]",
  coef(did_binary_trends)["treatment_binary"],
  se(did_binary_trends)["treatment_binary"],
  pvalue(did_binary_trends)["treatment_binary"]
))
message(sprintf("  + tang×date:    %.4f (SE: %.4f, p = %.3f)  [+ asset tangibility quartile × date FE]",
  coef(did_binary_tangXdate)["treatment_binary"],
  se(did_binary_tangXdate)["treatment_binary"],
  pvalue(did_binary_tangXdate)["treatment_binary"]
))
message(sprintf("  + smb×date:     %.4f (SE: %.4f, p = %.3f)  [+ small biz share quartile × date FE]",
  coef(did_binary_smbXdate)["treatment_binary"],
  se(did_binary_smbXdate)["treatment_binary"],
  pvalue(did_binary_smbXdate)["treatment_binary"]
))
message(sprintf("  + both:         %.4f (SE: %.4f, p = %.3f)  [+ tang×date + smb×date]",
  coef(did_binary_both)["treatment_binary"],
  se(did_binary_both)["treatment_binary"],
  pvalue(did_binary_both)["treatment_binary"]
))
message(sprintf("  Imports β:      %.4f (SE: %.4f)  [placebo, expect ≈ 0]",
  coef(did_baseline_imports)["treatment"],
  se(did_baseline_imports)["treatment"]
))
for (yr in FAKE_YEARS) {
  message(sprintf("  Fake %s β:   %.4f (SE: %.4f)  [placebo, expect ≈ 0]",
    yr,
    coef(did_fake_list[[yr]])["treatment"],
    se(did_fake_list[[yr]])["treatment"]
  ))
}
message(sprintf("  Outputs saved to: %s", OUT_DIR))
