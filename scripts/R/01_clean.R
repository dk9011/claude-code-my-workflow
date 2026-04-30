# =============================================================================
# 01_clean.R
# Stack all 22 trade CSV files (11 export + 11 import), parse dates and
# NAICS codes, clean values, and save a single tidy monthly panel.
#
# Outputs (saved to scripts/R/_outputs/):
#   trade_panel.rds          — country × naics4 × date × type × value_usd
#   trade_coverage_report.rds — date range, N rows, N countries, N industries
#
# DATA APPENDIX NOTE [DA-4]:
#   Country × NAICS-4 × month cells absent from raw data are treated as
#   zero trade when aggregating to the industry × month level in 02_analyze.R.
#   The raw files only include rows with positive trade values.
#
# DATA APPENDIX NOTE [DA-5]:
#   The 2011-2012 import file (1112_imports.csv) is a combined export+import
#   file with both "Total Exports Value" and "Customs Import Value" columns.
#   Rows where the import value is blank (export-only rows, N ≈ 157k) are
#   dropped from the import panel; they are not missing data — they simply
#   had no recorded import trade for that country × NAICS × month cell.
# =============================================================================

library(tidyverse)
library(here)
library(lubridate)

OUT_DIR <- here("scripts", "R", "_outputs")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. File lists
# ---------------------------------------------------------------------------

# Each export file has a matching import file with "_imports" suffix
export_files <- c(
  "Exports & Imports by NAICS Commodities_4dg_02.csv",
  "Exports & Imports by NAICS Commodities_4dg_03.csv",
  "Exports & Imports by NAICS Commodities_4dg_04.csv",
  "Exports & Imports by NAICS Commodities_4dg_05.csv",
  "Exports & Imports by NAICS Commodities_4dg_06.csv",
  "Exports & Imports by NAICS Commodities_4dg_0710.csv",
  "Exports & Imports by NAICS Commodities_4dg_1112.csv",
  "Exports & Imports by NAICS Commodities_4dg_1314.csv",
  "Exports & Imports by NAICS Commodities_4dg_1516.csv",
  "Exports & Imports by NAICS Commodities_4dg_1718.csv",
  "Exports & Imports by NAICS Commodities_4dg_19.csv"
)

import_files <- sub("\\.csv$", "_imports.csv", export_files)

# ---------------------------------------------------------------------------
# 2. Reader function
#
# Raw file structure:
#   Row 1: title string (e.g., "Exports & Imports by NAICS Commodities_4dg_02")
#   Row 2: "Current date: MM/DD/YYYY ..."
#   Row 3: header — Country, Time, Commodity, District, Value
#   Row 4+: data
#
# Value column name differs: exports use "Total Exports Value ($US)",
# imports use "Customs Import Value (Gen) ($US)". We normalise to value_usd.
# ---------------------------------------------------------------------------

read_trade_file <- function(path, trade_type) {
  raw <- read_csv(
    path,
    skip        = 2L,       # skip title + date rows
    col_types   = cols(.default = "c"),
    show_col_types = FALSE,
    name_repair = "minimal"
  )

  # Column names vary by trade type and file vintage:
  #   exports:  "Total Exports Value ($US)"
  #   imports:  "Customs Import Value (Gen) ($US)"
  # Some files (e.g. 1112_imports) include BOTH value columns; select by name.
  value_col <- if (trade_type == "exports") {
    grep("Total Exports Value", names(raw), value = TRUE)[1L]
  } else {
    grep("Customs Import Value", names(raw), value = TRUE)[1L]
  }
  raw <- raw[, c(names(raw)[1:4], value_col)]

  # Normalise column names regardless of value column label
  names(raw) <- c("country", "time", "commodity", "district", "value_raw")

  raw |>
    mutate(
      # Parse "January 2002" → date (first of month)
      date     = my(time, quiet = TRUE),
      # Extract 4-digit NAICS from "3222 Converted Paper Products"
      naics4   = substr(trimws(commodity), 1L, 4L),
      # Strip commas and convert to numeric
      value_usd = as.numeric(gsub(",", "", value_raw)),
      type     = trade_type
    ) |>
    select(country, date, naics4, district, value_usd, type) |>
    filter(!is.na(date),     # drops any residual header-pollution rows
           !is.na(value_usd)) # drops rows with no trade value (e.g. 1112_imports
                              # is a combined file; export-only rows have blank import)
}

# ---------------------------------------------------------------------------
# 3. Stack all files
# ---------------------------------------------------------------------------

message("Reading export files...")
exports <- map_dfr(
  set_names(here("data", "raw", export_files), export_files),
  read_trade_file,
  trade_type = "exports"
)

message("Reading import files...")
imports <- map_dfr(
  set_names(here("data", "raw", import_files), import_files),
  read_trade_file,
  trade_type = "imports"
)

trade <- bind_rows(exports, imports)
message(sprintf("Stacked panel: %s rows total.", format(nrow(trade), big.mark = ",")))

# ---------------------------------------------------------------------------
# 4. Validation and cleaning
# ---------------------------------------------------------------------------

# Verify all rows are "All Districts Total" (expected from source)
non_total <- trade |> filter(district != "All Districts Total")
if (nrow(non_total) > 0L) {
  warning(sprintf("%d rows with non-total district values — investigate.", nrow(non_total)))
} else {
  message("District check passed: all rows are 'All Districts Total'.")
}
trade <- trade |> select(-district)

# Keep only valid 4-digit numeric NAICS codes
trade <- trade |>
  filter(grepl("^[0-9]{4}$", naics4))

# NA values are dropped inside read_trade_file; this check confirms none remain
na_values <- sum(is.na(trade$value_usd))
if (na_values > 0L) {
  warning(sprintf("%d rows with NA value_usd in panel — investigate.", na_values))
} else {
  message("Value coercion check passed: no NAs in panel.")
}

# Check for duplicates (should be none in well-formed source data)
n_dupes <- trade |>
  count(country, date, naics4, type) |>
  filter(n > 1L) |>
  nrow()
if (n_dupes > 0L) {
  warning(sprintf("%d duplicate country × date × naics4 × type rows found.", n_dupes))
} else {
  message("Duplicate check passed: no duplicate rows.")
}

# ---------------------------------------------------------------------------
# 5. Coverage report
# ---------------------------------------------------------------------------

coverage <- trade |>
  group_by(type) |>
  summarise(
    date_min    = min(date, na.rm = TRUE),
    date_max    = max(date, na.rm = TRUE),
    n_months    = n_distinct(date),
    n_countries = n_distinct(country),
    n_naics4    = n_distinct(naics4),
    n_rows      = n(),
    .groups     = "drop"
  )

message("Coverage report:")
print(coverage)

# Check for gaps in monthly sequence
all_months <- seq(
  floor_date(min(trade$date, na.rm = TRUE), "month"),
  floor_date(max(trade$date, na.rm = TRUE), "month"),
  by = "month"
)
observed_months <- sort(unique(trade$date))
gap_months <- setdiff(as.character(all_months), as.character(observed_months))
if (length(gap_months) > 0L) {
  warning(sprintf("Missing months in trade panel: %s", paste(gap_months, collapse = ", ")))
} else {
  message(sprintf(
    "Date coverage confirmed: %s to %s, no gaps.",
    format(min(observed_months), "%Y-%m"),
    format(max(observed_months), "%Y-%m")
  ))
}

# ---------------------------------------------------------------------------
# 6. Save outputs
# ---------------------------------------------------------------------------

saveRDS(trade,    file.path(OUT_DIR, "trade_panel.rds"))
saveRDS(coverage, file.path(OUT_DIR, "trade_coverage_report.rds"))

message(sprintf(
  "Saved trade_panel.rds: %s rows, %d countries, %d NAICS-4 industries.",
  format(nrow(trade), big.mark = ","),
  n_distinct(trade$country),
  n_distinct(trade$naics4)
))
