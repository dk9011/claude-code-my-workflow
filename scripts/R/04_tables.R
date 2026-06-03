# =============================================================================
# 04_tables.R
# Run two robustness specifications and export a three-column regression table.
#
# Column 1: Baseline TWFE (loaded from did_baseline.rds)
# Column 2: Include NAICS 3364 (Aerospace) — all manufacturing
# Column 3: Gap period only (Jul–Nov 2015, event_time 1–5)
#
# Output:
#   paper/tables/table_did_baseline.docx
#   scripts/R/_outputs/did_incl3364.rds
#   scripts/R/_outputs/did_gap.rds
# =============================================================================

suppressPackageStartupMessages({
  for (pkg in c("tidyverse", "here", "lubridate", "fixest", "modelsummary")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf("Install '%s' first: install.packages('%s')", pkg, pkg))
    }
    library(pkg, character.only = TRUE)
  }
})

OUT_DIR <- here("scripts", "R", "_outputs")
TAB_DIR <- here("paper", "tables")
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. Load inputs
# ---------------------------------------------------------------------------

message("Loading inputs...")
did_baseline <- readRDS(file.path(OUT_DIR, "did_baseline.rds"))
panel        <- readRDS(file.path(OUT_DIR, "analysis_panel.rds"))
treatment    <- readRDS(file.path(OUT_DIR, "treatment_intensity.rds"))
trade        <- readRDS(file.path(OUT_DIR, "trade_panel.rds"))

message(sprintf("  Baseline model: %d obs, %d industries",
  nobs(did_baseline), n_distinct(panel$naics4)))

# ---------------------------------------------------------------------------
# 2. Column 2: Include NAICS 3364
# ---------------------------------------------------------------------------

SHUTDOWN_DATE <- ymd("2015-07-01")

message("\nBuilding incl-3364 panel...")

panel_incl3364 <- trade |>
  filter(type == "exports", grepl("^3[1-3]", naics4)) |>
  group_by(naics4, date) |>
  summarise(exports_usd = sum(value_usd, na.rm = TRUE), .groups = "drop") |>
  filter(exports_usd > 0) |>
  inner_join(treatment |> select(naics4, ExImIntensity_k), by = "naics4") |>
  mutate(
    log_exports = log(exports_usd),
    treatment   = ExImIntensity_k * as.integer(date >= SHUTDOWN_DATE)
  )

message(sprintf("  Incl-3364 panel: %d industries, %s obs",
  n_distinct(panel_incl3364$naics4),
  format(nrow(panel_incl3364), big.mark = ",")))

did_incl3364 <- feols(
  log_exports ~ treatment | naics4 + date,
  data    = panel_incl3364,
  cluster = ~naics4
)

message("  Incl-3364 beta: ", sprintf("%.4f (SE: %.4f)",
  coef(did_incl3364)["treatment"],
  se(did_incl3364)["treatment"]))

# ---------------------------------------------------------------------------
# 3. Column 3: Gap period only (Jul–Nov 2015, event_time 1–5)
# ---------------------------------------------------------------------------

message("\nBuilding gap-period panel (event_time 0–5)...")

panel_gap <- panel |>
  filter(event_time <= 5L) |>
  mutate(treatment = ExImIntensity_k * as.integer(event_time >= 1L))

message(sprintf("  Gap panel: %d industries, %s obs (%d months)",
  n_distinct(panel_gap$naics4),
  format(nrow(panel_gap), big.mark = ","),
  n_distinct(panel_gap$date)))

did_gap <- feols(
  log_exports ~ treatment | naics4 + date,
  data    = panel_gap,
  cluster = ~naics4
)

message("  Gap-only beta: ", sprintf("%.4f (SE: %.4f)",
  coef(did_gap)["treatment"],
  se(did_gap)["treatment"]))

# ---------------------------------------------------------------------------
# 4. Format and export table
# ---------------------------------------------------------------------------

message("\nFormatting regression table...")

models <- list(
  "(1) Baseline"   = did_baseline,
  "(2) Incl. 3364" = did_incl3364,
  "(3) Gap only"   = did_gap
)

coef_map <- c("treatment" = "ExImIntensity_k × Post")

gof_map <- tribble(
  ~raw,             ~clean,         ~fmt,
  "nobs",           "Observations", 0,
  "adj.r.squared",  "Adj. R²",      3
)

fe_rows <- tribble(
  ~term,           ~`(1) Baseline`, ~`(2) Incl. 3364`, ~`(3) Gap only`,
  "Industry FE",   "Yes",           "Yes",              "Yes",
  "Year-Month FE", "Yes",           "Yes",              "Yes"
)
attr(fe_rows, "position") <- c(3L, 4L)

table_notes <- paste(
  "Notes: Outcome is log monthly exports at the NAICS-4 × month level.",
  "ExImIntensity_k = cumulative Ex-Im authorizations / total US exports (2006-2014).",
  "Post = 1 from July 2015 onward (Columns 1-2);",
  "Post = 1 for Jul-Nov 2015 only (Column 3).",
  "Standard errors clustered at NAICS-4 level in parentheses.",
  "*** p<0.01, ** p<0.05, * p<0.1."
)

out_docx <- file.path(TAB_DIR, "table_did_baseline.docx")
out_tex  <- file.path(TAB_DIR, "table_did_baseline_tex.tex")

modelsummary(
  models,
  coef_map  = coef_map,
  gof_map   = gof_map,
  add_rows  = fe_rows,
  stars     = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  fmt       = 3,
  title     = "Effect of Ex-Im Bank Shutdown on Manufacturing Exports",
  notes     = table_notes,
  output    = out_docx
)
message(sprintf("Saved: %s", out_docx))

# LaTeX version — hand-built booktabs tabular; no extra packages required.
# Manuscript wraps this in \begin{table}...\end{table} with caption and label.
fmt3 <- function(x) formatC(x, digits = 3, format = "f")

star <- function(p) {
  ifelse(p < 0.01, "^{***}", ifelse(p < 0.05, "^{**}", ifelse(p < 0.1, "^{*}", "")))
}

pull_row <- function(mod) {
  b <- coef(mod)["treatment"]
  s <- se(mod)["treatment"]
  p <- pvalue(mod)["treatment"]
  list(b = b, s = s, p = p)
}

r1 <- pull_row(did_baseline)
r2 <- pull_row(did_incl3364)
r3 <- pull_row(did_gap)

lines <- c(
  "\\begin{tabular}{lccc}",
  "\\toprule",
  " & \\multicolumn{1}{c}{(1) Baseline} & \\multicolumn{1}{c}{(2) Incl.\\ 3364} & \\multicolumn{1}{c}{(3) Gap only} \\\\",
  "\\midrule",
  sprintf(
    "$\\text{ExImIntensity}_k \\times \\text{Post}_t$ & $%s%s$ & $%s%s$ & $%s%s$ \\\\",
    fmt3(r1$b), star(r1$p), fmt3(r2$b), star(r2$p), fmt3(r3$b), star(r3$p)
  ),
  sprintf(
    " & $(%s)$ & $(%s)$ & $(%s)$ \\\\",
    fmt3(r1$s), fmt3(r2$s), fmt3(r3$s)
  ),
  "\\midrule",
  "Industry FE     & Yes & Yes & Yes \\\\",
  "Year-Month FE   & Yes & Yes & Yes \\\\",
  sprintf(
    "Observations    & %s & %s & %s \\\\",
    format(nobs(did_baseline), big.mark = ","),
    format(nobs(did_incl3364), big.mark = ","),
    format(nobs(did_gap),      big.mark = ",")
  ),
  sprintf(
    "Adj.\\ $R^2$     & %.3f & %.3f & %.3f \\\\",
    r2(did_baseline, "ar2"),
    r2(did_incl3364, "ar2"),
    r2(did_gap,      "ar2")
  ),
  "\\bottomrule",
  "\\end{tabular}"
)

writeLines(lines, out_tex)
message(sprintf("Saved: %s", out_tex))

# ---------------------------------------------------------------------------
# 5. Save model objects
# ---------------------------------------------------------------------------

saveRDS(did_incl3364, file.path(OUT_DIR, "did_incl3364.rds"))
saveRDS(did_gap,      file.path(OUT_DIR, "did_gap.rds"))
message("Saved did_incl3364.rds and did_gap.rds")

# ---------------------------------------------------------------------------
# 6. Summary
# ---------------------------------------------------------------------------

message("\n=== Table complete ===")
message(sprintf("  (1) Baseline:   beta = %.4f, SE = %.4f, N = %d",
  coef(did_baseline)["treatment"], se(did_baseline)["treatment"], nobs(did_baseline)))
message(sprintf("  (2) Incl. 3364: beta = %.4f, SE = %.4f, N = %d",
  coef(did_incl3364)["treatment"], se(did_incl3364)["treatment"], nobs(did_incl3364)))
message(sprintf("  (3) Gap only:   beta = %.4f, SE = %.4f, N = %d",
  coef(did_gap)["treatment"], se(did_gap)["treatment"], nobs(did_gap)))
message(sprintf("  Output (docx): %s", out_docx))
message(sprintf("  Output (tex):  %s", out_tex))
