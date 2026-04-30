# =============================================================================
# 00_construct_proxies.R
# Clean Ex-Im Bank authorization data, apply SIC→NAICS crosswalk, and
# aggregate to a NAICS-4 × calendar-year authorization panel.
#
# Outputs (saved to scripts/R/_outputs/):
#   exim_by_naics4_year.rds          — naics4 × year panel of authorized amounts
#   exim_sic_crosswalk_decisions.rds — audit table for data appendix
#
# DATA APPENDIX NOTES (collected here for the paper):
#   [DA-1] SIC→NAICS mapping uses a three-rule hierarchy; see build_sic_naics_map().
#   [DA-2] Deals with N/A or SIC 9999 codes are dropped; share reported in console.
#   [DA-3] Calendar year from Decision Date is used (not Ex-Im Fiscal Year, which
#          runs Oct–Sep). This avoids FY/CY mismatch when merging with monthly
#          trade data. A deal approved in Nov 2006 (FY 2007) is recorded as 2006.
# =============================================================================

library(tidyverse)
library(here)
library(lubridate)

OUT_DIR <- here("scripts", "R", "_outputs")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. Load raw data
# ---------------------------------------------------------------------------

exim_raw <- read_csv(
  here("data", "raw", "Authorizations_From_10_01_2006_Thru_6_30_2021.csv"),
  col_types = cols(.default = "c"),
  show_col_types = FALSE
)

crosswalk_raw <- read_csv(
  here("data", "raw", "sic_to_naics2002_crosswalk.csv"),
  col_types = cols(.default = "c"),
  show_col_types = FALSE
)

# ---------------------------------------------------------------------------
# 2. Filter to approved deals
# ---------------------------------------------------------------------------

exim <- exim_raw |>
  filter(Decision == "Approved") |>
  mutate(
    amount_usd = as.numeric(`Approved/Declined Amount`),
    raw_code   = trimws(`Primary Export Product NAICS/SIC code`)
  )

# ---------------------------------------------------------------------------
# 3. Parse decision date → calendar year  [DA-3]
# ---------------------------------------------------------------------------

exim <- exim |>
  mutate(
    decision_date = mdy_hms(`Decision Date`, quiet = TRUE),
    calendar_year = year(decision_date)
  )

# ---------------------------------------------------------------------------
# 4. Build SIC→NAICS-4 mapping  [DA-1]
#
# The crosswalk maps 1987 SIC codes to 2002 NAICS-6 codes. One SIC can map
# to multiple NAICS-6 (and therefore multiple NAICS-4). We apply three rules:
#
#   Rule 1 — Unambiguous: if all NAICS-6 for a SIC share the same NAICS-4,
#             assign that NAICS-4 directly.
#
#   Rule 2 — Manufacturing preference: if exactly one candidate NAICS-4 is in
#             manufacturing (33xx), assign it. Ex: SIC 3721 (Aircraft) maps to
#             NAICS 3364 (Aerospace Mfg) and 5417 (R&D); assign 3364.
#
#   Rule 3 — Dominant mapping: if multiple manufacturing NAICS-4 remain,
#             assign the one with the most NAICS-6 entries in the crosswalk
#             (proxy for largest employment share). Ex: SIC 3559 has 5 NAICS-6
#             entries; 3333 (Industrial Machinery) has the most → assign 3333.
#             [Specific assignments listed in exim_sic_crosswalk_decisions.rds]
#
#   Rule 4 — Service/other codes (8xxx, 4xxx, 1xxx): assign their crosswalk
#             NAICS-4 directly. These drop out naturally when merging with
#             manufacturing trade data (see 02_analyze.R).
# ---------------------------------------------------------------------------

build_sic_naics_map <- function(crosswalk_raw) {
  cw <- crosswalk_raw |>
    filter(nchar(naics6) == 6L, nchar(sic) >= 3L) |>
    mutate(naics4 = substr(naics6, 1L, 4L))

  # Count NAICS-6 entries per SIC × NAICS-4 (used for Rule 3)
  cw_counts <- cw |>
    count(sic, naics4, name = "n_naics6")

  # Candidate NAICS-4 sets per SIC
  candidates <- cw_counts |>
    group_by(sic) |>
    summarise(
      naics4_set  = list(unique(naics4)),
      n_candidates = n_distinct(naics4),
      .groups = "drop"
    )

  assign_naics4 <- function(sic_code, naics4_set, n_candidates) {
    if (n_candidates == 1L) {
      # Rule 1: unambiguous
      return(list(naics4 = naics4_set[[1L]], rule = "Rule1_unambiguous"))
    }
    mfg <- naics4_set[startsWith(naics4_set, "33")]
    if (length(mfg) == 1L) {
      # Rule 2: exactly one manufacturing NAICS-4
      return(list(naics4 = mfg, rule = "Rule2_mfg_preference"))
    }
    if (length(mfg) > 1L) {
      # Rule 3: multiple manufacturing — pick dominant (most NAICS-6 entries)
      counts <- cw_counts |>
        filter(sic == sic_code, naics4 %in% mfg) |>
        arrange(desc(n_naics6))
      return(list(naics4 = counts$naics4[[1L]], rule = "Rule3_dominant_mfg"))
    }
    # Rule 4: no manufacturing candidate — pick dominant overall
    counts <- cw_counts |>
      filter(sic == sic_code) |>
      arrange(desc(n_naics6))
    return(list(naics4 = counts$naics4[[1L]], rule = "Rule4_service_other"))
  }

  map_rows <- candidates |>
    rowwise() |>
    mutate(
      result  = list(assign_naics4(sic, naics4_set, n_candidates)),
      naics4  = result[["naics4"]],
      rule    = result[["rule"]]
    ) |>
    ungroup() |>
    select(sic, naics4, rule, n_candidates)

  map_rows
}

sic_map <- build_sic_naics_map(crosswalk_raw)

# ---------------------------------------------------------------------------
# 5. Classify each deal's code and assign NAICS-4
# ---------------------------------------------------------------------------

classify_code <- function(code) {
  case_when(
    is.na(code) | code == "N/A" | code == "" ~ "missing",
    code == "9999"                            ~ "unclassifiable",
    nchar(code) == 6L & grepl("^[0-9]+$", code) ~ "naics6",
    nchar(code) == 4L & grepl("^[0-9]+$", code) ~ "sic4",
    TRUE                                      ~ "other"
  )
}

exim <- exim |>
  mutate(code_type = classify_code(raw_code))

# Report dropped deals  [DA-2]
dropped <- exim |>
  filter(code_type %in% c("missing", "unclassifiable")) |>
  summarise(n = n(), total_usd = sum(amount_usd, na.rm = TRUE))
message(sprintf(
  "[DA-2] Dropped %d deals ($%.1fB, %.1f%% of total) with N/A or SIC 9999 codes.",
  dropped$n,
  dropped$total_usd / 1e9,
  100 * dropped$total_usd / sum(exim$amount_usd, na.rm = TRUE)
))

# Assign NAICS-4
exim <- exim |>
  filter(!code_type %in% c("missing", "unclassifiable")) |>
  mutate(
    naics4 = case_when(
      code_type == "naics6" ~ substr(raw_code, 1L, 4L),
      code_type == "sic4"   ~ sic_map$naics4[match(raw_code, sic_map$sic)],
      TRUE                  ~ NA_character_
    ),
    sic_rule = case_when(
      code_type == "naics6" ~ "direct_naics6_truncation",
      code_type == "sic4"   ~ sic_map$rule[match(raw_code, sic_map$sic)],
      TRUE                  ~ NA_character_
    )
  ) |>
  filter(!is.na(naics4))

# ---------------------------------------------------------------------------
# 6. Build SIC crosswalk audit table  [DA-1]
# ---------------------------------------------------------------------------

sic_audit <- exim |>
  filter(code_type == "sic4") |>
  group_by(raw_code, naics4, sic_rule) |>
  summarise(
    n_deals    = n(),
    total_usd  = sum(amount_usd, na.rm = TRUE),
    .groups    = "drop"
  ) |>
  arrange(desc(total_usd)) |>
  left_join(
    crosswalk_raw |> select(sic, sic_title) |> distinct(),
    by = c("raw_code" = "sic")
  )

saveRDS(sic_audit, file.path(OUT_DIR, "exim_sic_crosswalk_decisions.rds"))
message(sprintf("Saved SIC audit table: %d unique SIC codes mapped.", nrow(sic_audit)))

# ---------------------------------------------------------------------------
# 7. Aggregate to NAICS-4 × calendar year
# ---------------------------------------------------------------------------

exim_panel <- exim |>
  filter(!is.na(calendar_year), !is.na(naics4), !is.na(amount_usd)) |>
  group_by(naics4, calendar_year) |>
  summarise(
    total_authorized_usd = sum(amount_usd, na.rm = TRUE),
    n_deals              = n(),
    .groups              = "drop"
  ) |>
  arrange(naics4, calendar_year)

saveRDS(exim_panel, file.path(OUT_DIR, "exim_by_naics4_year.rds"))
message(sprintf(
  "Saved ExIm panel: %d naics4 × year cells, %d unique industries, years %d–%d.",
  nrow(exim_panel),
  n_distinct(exim_panel$naics4),
  min(exim_panel$calendar_year, na.rm = TRUE),
  max(exim_panel$calendar_year, na.rm = TRUE)
))

# Spot-check: top industries by pre-2015 authorizations
top_industries <- exim_panel |>
  filter(calendar_year >= 2006L, calendar_year <= 2014L) |>
  group_by(naics4) |>
  summarise(total = sum(total_authorized_usd), .groups = "drop") |>
  slice_max(total, n = 5L)
message("Top 5 NAICS-4 by 2006-2014 authorizations:")
print(top_industries)
