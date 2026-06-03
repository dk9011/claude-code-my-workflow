# =============================================================================
# 03_figures.R
# Publication-ready figures for the Ex-Im Bank DiD analysis.
#
# Figure 1: Event study — monthly β coefficients (ExImIntensity_k × 1[t=τ])
#   with 95% CIs, reference period June 2015, shutdown gap shaded.
#
# Figure 2: Treatment distribution — histogram of ExImIntensity_k across
#   manufacturing industries (motivates the continuous-treatment design).
#
# Outputs (saved to Figures/):
#   event_study.pdf / event_study.png
#   treatment_distribution.pdf / treatment_distribution.png
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(fixest)
})

OUT_DIR <- here("scripts", "R", "_outputs")
FIG_DIR <- here("Figures")
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

# --- Institutional palette --------------------------------------------------
primary_blue   <- "#012169"
primary_gold   <- "#f2a900"
accent_gray    <- "#6b7280"
negative_red   <- "#b91c1c"
light_blue     <- "#dbeafe"
shutdown_fill  <- "#fef3c7"   # amber tint for gap period

theme_paper <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", color = primary_blue, size = base_size + 1),
      plot.subtitle   = element_text(color = accent_gray, size = base_size - 1),
      axis.title      = element_text(color = "grey20"),
      axis.text       = element_text(color = "grey30"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey92"),
      legend.position  = "none",
      plot.caption     = element_text(color = accent_gray, size = base_size - 2, hjust = 0)
    )
}

# ---------------------------------------------------------------------------
# 1. Load model and data
# ---------------------------------------------------------------------------

message("Loading model outputs...")
did_event  <- readRDS(file.path(OUT_DIR, "did_event.rds"))
treatment  <- readRDS(file.path(OUT_DIR, "treatment_intensity.rds"))

# ---------------------------------------------------------------------------
# 2. Figure 1: Event Study
# ---------------------------------------------------------------------------

message("Building event study figure...")

# Extract coefficients from fixest model
ct <- as.data.frame(coeftable(did_event))
ct$event_time <- as.integer(
  sub(".*::([-]?[0-9]+):.*", "\\1", rownames(ct))
)

# Add reference period (event_time = 0, β = 0 by normalization)
ref_row <- tibble(
  Estimate      = 0,
  `Std. Error`  = NA_real_,
  `t value`     = NA_real_,
  `Pr(>|t|)`   = NA_real_,
  event_time    = 0L
)
plot_data <- bind_rows(ct, ref_row) |>
  arrange(event_time) |>
  mutate(
    ci_lo  = Estimate - 1.96 * `Std. Error`,
    ci_hi  = Estimate + 1.96 * `Std. Error`,
    period = case_when(
      event_time <  0L ~ "Pre-period",
      event_time == 0L ~ "Reference",
      event_time <= 5L ~ "Shutdown gap",
      TRUE             ~ "Post-period"
    )
  )

# Shutdown gap: event_time = 1 to 5 (Jul–Nov 2015; Dec 2015 = reauthorization)
GAP_START <- 0.5
GAP_END   <- 5.5

event_study_plot <- ggplot(plot_data, aes(x = event_time, y = Estimate)) +

  # Shaded shutdown gap
  annotate("rect",
    xmin = GAP_START, xmax = GAP_END,
    ymin = -Inf, ymax = Inf,
    fill = shutdown_fill, alpha = 0.6
  ) +

  # Reference lines
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = accent_gray, linewidth = 0.5) +

  # CIs and points
  geom_linerange(
    aes(ymin = ci_lo, ymax = ci_hi,
        color = period == "Pre-period"),
    linewidth = 0.4, na.rm = TRUE
  ) +
  geom_point(
    aes(color = period == "Pre-period",
        shape = event_time == 0L),
    size = 1.4, na.rm = FALSE
  ) +

  # Color: pre-period in gray, post/gap in blue; reference as open diamond
  scale_color_manual(values = c("TRUE" = accent_gray, "FALSE" = primary_blue)) +
  scale_shape_manual(values = c("TRUE" = 18, "FALSE" = 19)) +

  # Annotations
  annotate("text", x = 2.5, y = max(plot_data$ci_hi, na.rm = TRUE) * 0.92,
    label = "Shutdown gap\n(Jul–Nov 2015)",
    color = "#92400e", size = 2.8, hjust = 0.5) +
  annotate("text", x = -0.4, y = max(plot_data$ci_hi, na.rm = TRUE) * 0.92,
    label = "Charter\nlapse", color = accent_gray,
    size = 2.6, hjust = 1) +

  # Axis labels and x-axis ticks every 12 months
  scale_x_continuous(
    breaks = seq(-36, 48, by = 12),
    labels = function(x) ifelse(x == 0, "Jun\n2015",
                         paste0(ifelse(x > 0, "+", ""), x, "\nmo"))
  ) +
  labs(
    title    = "Effect of Ex-Im Bank Shutdown on Manufacturing Exports",
    subtitle = "Continuous DiD: ExImIntensity_k x 1[month = t], relative to June 2015",
    x        = "Months relative to charter lapse (June 2015)",
    y        = "Coefficient (log exports per unit intensity)",
    caption  = paste0(
      "Notes: 84 manufacturing NAICS-4 industries (NAICS 3364 excluded). ",
      "95% CIs, SEs clustered at NAICS-4 level.\n",
      "Shaded region = shutdown gap (Jul–Nov 2015). ",
      "Gray = pre-period; blue = post-period."
    )
  ) +
  theme_paper()

# Save
ggsave(file.path(FIG_DIR, "event_study.pdf"),
  event_study_plot, width = 10, height = 5, bg = "transparent")
ggsave(file.path(FIG_DIR, "event_study.png"),
  event_study_plot, width = 10, height = 5, dpi = 300, bg = "white")

message("Saved event_study.pdf and event_study.png")

# ---------------------------------------------------------------------------
# 2b. Figure 2: Event Study — short window (−18 to +48 months)
# ---------------------------------------------------------------------------

message("Building short-window event study figure...")

did_event_short <- readRDS(file.path(OUT_DIR, "did_event_short.rds"))

ct_short <- as.data.frame(coeftable(did_event_short))
ct_short$event_time <- as.integer(
  sub(".*::([-]?[0-9]+):.*", "\\1", rownames(ct_short))
)

plot_data_short <- bind_rows(ct_short, ref_row) |>
  arrange(event_time) |>
  mutate(
    ci_lo  = Estimate - 1.96 * `Std. Error`,
    ci_hi  = Estimate + 1.96 * `Std. Error`,
    period = case_when(
      event_time <  0L ~ "Pre-period",
      event_time == 0L ~ "Reference",
      event_time <= 5L ~ "Shutdown gap",
      TRUE             ~ "Post-period"
    )
  )

event_study_short_plot <- ggplot(plot_data_short, aes(x = event_time, y = Estimate)) +
  annotate("rect",
    xmin = GAP_START, xmax = GAP_END,
    ymin = -Inf, ymax = Inf,
    fill = shutdown_fill, alpha = 0.6
  ) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = accent_gray, linewidth = 0.5) +
  geom_linerange(
    aes(ymin = ci_lo, ymax = ci_hi,
        color = period == "Pre-period"),
    linewidth = 0.4, na.rm = TRUE
  ) +
  geom_point(
    aes(color = period == "Pre-period",
        shape = event_time == 0L),
    size = 1.4, na.rm = FALSE
  ) +
  scale_color_manual(values = c("TRUE" = accent_gray, "FALSE" = primary_blue)) +
  scale_shape_manual(values = c("TRUE" = 18, "FALSE" = 19)) +
  annotate("text", x = 2.5, y = max(plot_data_short$ci_hi, na.rm = TRUE) * 0.92,
    label = "Shutdown gap\n(Jul–Nov 2015)",
    color = "#92400e", size = 2.8, hjust = 0.5) +
  annotate("text", x = -0.4, y = max(plot_data_short$ci_hi, na.rm = TRUE) * 0.92,
    label = "Charter\nlapse", color = accent_gray,
    size = 2.6, hjust = 1) +
  scale_x_continuous(
    breaks = seq(-18, 48, by = 6),
    labels = function(x) ifelse(x == 0, "Jun\n2015",
                         paste0(ifelse(x > 0, "+", ""), x, "\nmo"))
  ) +
  labs(
    title    = "Effect of Ex-Im Bank Shutdown on Manufacturing Exports (Short Window)",
    subtitle = "Pre-period restricted to 18 months before shutdown | Continuous DiD: ExImIntensity_k × 1[month = t]",
    x        = "Months relative to charter lapse (June 2015)",
    y        = "Coefficient (log exports per unit intensity)",
    caption  = paste0(
      "Notes: 84 manufacturing NAICS-4 industries (NAICS 3364 excluded). ",
      "95% CIs, SEs clustered at NAICS-4 level.\n",
      "Shaded region = shutdown gap (Jul–Nov 2015). ",
      "Pre-period restricted to 18 months before shutdown (Jan 2014–Jun 2015)."
    )
  ) +
  theme_paper()

ggsave(file.path(FIG_DIR, "event_study_short.pdf"),
  event_study_short_plot, width = 10, height = 5, bg = "transparent")
ggsave(file.path(FIG_DIR, "event_study_short.png"),
  event_study_short_plot, width = 10, height = 5, dpi = 300, bg = "white")

message("Saved event_study_short.pdf and event_study_short.png")

# ---------------------------------------------------------------------------
# 2c. Figure 3: Import Placebo Event Study
# ---------------------------------------------------------------------------

message("Building import placebo event study figure...")

did_event_imports <- readRDS(file.path(OUT_DIR, "did_event_imports.rds"))

ct_imp <- as.data.frame(coeftable(did_event_imports))
ct_imp$event_time <- as.integer(
  sub(".*::([-]?[0-9]+):.*", "\\1", rownames(ct_imp))
)

plot_data_imp <- bind_rows(ct_imp, ref_row) |>
  arrange(event_time) |>
  mutate(
    ci_lo  = Estimate - 1.96 * `Std. Error`,
    ci_hi  = Estimate + 1.96 * `Std. Error`,
    period = case_when(
      event_time <  0L ~ "Pre-period",
      event_time == 0L ~ "Reference",
      event_time <= 5L ~ "Shutdown gap",
      TRUE             ~ "Post-period"
    )
  )

import_placebo_plot <- ggplot(plot_data_imp, aes(x = event_time, y = Estimate)) +
  annotate("rect",
    xmin = GAP_START, xmax = GAP_END,
    ymin = -Inf, ymax = Inf,
    fill = shutdown_fill, alpha = 0.6
  ) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = accent_gray, linewidth = 0.5) +
  geom_linerange(
    aes(ymin = ci_lo, ymax = ci_hi,
        color = period == "Pre-period"),
    linewidth = 0.4, na.rm = TRUE
  ) +
  geom_point(
    aes(color = period == "Pre-period",
        shape = event_time == 0L),
    size = 1.4, na.rm = FALSE
  ) +
  scale_color_manual(values = c("TRUE" = accent_gray, "FALSE" = primary_blue)) +
  scale_shape_manual(values = c("TRUE" = 18, "FALSE" = 19)) +
  annotate("text", x = 2.5, y = max(plot_data_imp$ci_hi, na.rm = TRUE) * 0.92,
    label = "Shutdown gap\n(Jul–Nov 2015)",
    color = "#92400e", size = 2.8, hjust = 0.5) +
  annotate("text", x = -0.4, y = max(plot_data_imp$ci_hi, na.rm = TRUE) * 0.92,
    label = "Charter\nlapse", color = accent_gray,
    size = 2.6, hjust = 1) +
  scale_x_continuous(
    breaks = seq(-36, 48, by = 12),
    labels = function(x) ifelse(x == 0, "Jun\n2015",
                         paste0(ifelse(x > 0, "+", ""), x, "\nmo"))
  ) +
  labs(
    title    = "Import Placebo: No Effect of Ex-Im Shutdown on Manufacturing Imports",
    subtitle = "Outcome: log monthly imports | Supply-side shock predicts β ≈ 0",
    x        = "Months relative to charter lapse (June 2015)",
    y        = "Coefficient (log imports per unit intensity)",
    caption  = paste0(
      "Notes: 84 manufacturing NAICS-4 industries (NAICS 3364 excluded). ",
      "95% CIs, SEs clustered at NAICS-4 level.\n",
      "Placebo test: ExIm shutdown affected US export financing only; ",
      "US imports should be unaffected."
    )
  ) +
  theme_paper()

ggsave(file.path(FIG_DIR, "import_placebo.pdf"),
  import_placebo_plot, width = 10, height = 5, bg = "transparent")
ggsave(file.path(FIG_DIR, "import_placebo.png"),
  import_placebo_plot, width = 10, height = 5, dpi = 300, bg = "white")

message("Saved import_placebo.pdf and import_placebo.png")

# ---------------------------------------------------------------------------
# 2d. Figures 4–5: Fake Shutdown Placebos (2012 and 2013)
# ---------------------------------------------------------------------------

message("Building fake shutdown placebo figures...")

did_event_fake_list <- readRDS(file.path(OUT_DIR, "did_event_fake_shutdowns.rds"))

fake_meta <- list(
  "2012" = list(label = "July 2012", ref_label = "Jul\n2012", breaks = seq(-36, 18, by = 6)),
  "2013" = list(label = "July 2013", ref_label = "Jul\n2013", breaks = seq(-36, 18, by = 6))
)

for (yr in names(did_event_fake_list)) {
  meta <- fake_meta[[yr]]

  ct_fake <- as.data.frame(coeftable(did_event_fake_list[[yr]]))
  ct_fake$event_time <- as.integer(
    sub(".*::([-]?[0-9]+):.*", "\\1", rownames(ct_fake))
  )

  plot_data_fake <- bind_rows(ct_fake, ref_row) |>
    arrange(event_time) |>
    mutate(
      ci_lo  = Estimate - 1.96 * `Std. Error`,
      ci_hi  = Estimate + 1.96 * `Std. Error`,
      period = case_when(
        event_time <  0L ~ "Pre-period",
        event_time == 0L ~ "Reference",
        event_time <= 5L ~ "Fake gap",
        TRUE             ~ "Post-period"
      )
    )

  fake_plot <- ggplot(plot_data_fake, aes(x = event_time, y = Estimate)) +
    annotate("rect",
      xmin = GAP_START, xmax = GAP_END,
      ymin = -Inf, ymax = Inf,
      fill = shutdown_fill, alpha = 0.6
    ) +
    geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
    geom_vline(xintercept = 0, linetype = "dashed", color = accent_gray, linewidth = 0.5) +
    geom_linerange(
      aes(ymin = ci_lo, ymax = ci_hi,
          color = period == "Pre-period"),
      linewidth = 0.4, na.rm = TRUE
    ) +
    geom_point(
      aes(color = period == "Pre-period",
          shape = event_time == 0L),
      size = 1.4, na.rm = FALSE
    ) +
    scale_color_manual(values = c("TRUE" = accent_gray, "FALSE" = primary_blue)) +
    scale_shape_manual(values = c("TRUE" = 18, "FALSE" = 19)) +
    annotate("text", x = 2.5, y = max(plot_data_fake$ci_hi, na.rm = TRUE) * 0.92,
      label = "Fake gap\n(5 months)", color = "#92400e", size = 2.8, hjust = 0.5) +
    annotate("text", x = -0.4, y = max(plot_data_fake$ci_hi, na.rm = TRUE) * 0.92,
      label = "Fake\nlapse", color = accent_gray, size = 2.6, hjust = 1) +
    scale_x_continuous(
      breaks = meta$breaks,
      labels = function(x) ifelse(x == 0, meta$ref_label,
                           paste0(ifelse(x > 0, "+", ""), x, "\nmo"))
    ) +
    labs(
      title    = sprintf("Fake Shutdown Placebo: %s", meta$label),
      subtitle = "Outcome: log monthly exports | Sample restricted to 2002–2014 | Expected β ≈ 0",
      x        = sprintf("Months relative to fake charter lapse (%s)", meta$label),
      y        = "Coefficient (log exports per unit intensity)",
      caption  = paste0(
        "Notes: 84 manufacturing NAICS-4 industries (NAICS 3364 excluded). ",
        "95% CIs, SEs clustered at NAICS-4 level.\n",
        "Sample restricted to pre-2015 to avoid contamination from real treatment. ",
        "Shaded region = 5-month fake gap."
      )
    ) +
    theme_paper()

  pdf_path <- file.path(FIG_DIR, sprintf("fake_placebo_%s.pdf", yr))
  png_path <- file.path(FIG_DIR, sprintf("fake_placebo_%s.png", yr))

  ggsave(pdf_path, fake_plot, width = 10, height = 5, bg = "transparent")
  ggsave(png_path, fake_plot, width = 10, height = 5, dpi = 300, bg = "white")

  message(sprintf("Saved fake_placebo_%s.pdf and .png", yr))
}

# ---------------------------------------------------------------------------
# 2e. Figure 6: Aerospace Validity — Overlay (excl. vs. incl. 3364)
# ---------------------------------------------------------------------------

message("Building aerospace validity overlay figure...")

did_event_incl3364 <- readRDS(file.path(OUT_DIR, "did_event_incl3364.rds"))

ct_aero <- as.data.frame(coeftable(did_event_incl3364))
ct_aero$event_time <- as.integer(
  sub(".*::([-]?[0-9]+):.*", "\\1", rownames(ct_aero))
)

plot_aero <- bind_rows(ct_aero, ref_row) |>
  arrange(event_time) |>
  mutate(
    ci_lo = Estimate - 1.96 * `Std. Error`,
    ci_hi = Estimate + 1.96 * `Std. Error`,
    spec  = "Incl. NAICS 3364 (Aerospace)"
  )

plot_main_labeled <- plot_data |>
  mutate(spec = "Excl. NAICS 3364 (Primary)")

overlay_data <- bind_rows(plot_main_labeled, plot_aero)

aero_plot <- ggplot(overlay_data, aes(x = event_time, y = Estimate,
                                      color = spec, fill = spec)) +
  annotate("rect",
    xmin = GAP_START, xmax = GAP_END,
    ymin = -Inf, ymax = Inf,
    fill = shutdown_fill, alpha = 0.6
  ) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = "dashed", color = accent_gray, linewidth = 0.5) +
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi), alpha = 0.12, color = NA, na.rm = TRUE) +
  geom_line(linewidth = 0.6, na.rm = TRUE) +
  geom_point(aes(shape = event_time == 0L), size = 1.2, na.rm = FALSE) +
  scale_color_manual(
    values = c(
      "Excl. NAICS 3364 (Primary)"    = primary_blue,
      "Incl. NAICS 3364 (Aerospace)"  = negative_red
    )
  ) +
  scale_fill_manual(
    values = c(
      "Excl. NAICS 3364 (Primary)"    = primary_blue,
      "Incl. NAICS 3364 (Aerospace)"  = negative_red
    )
  ) +
  scale_shape_manual(values = c("TRUE" = 18, "FALSE" = 19), guide = "none") +
  scale_x_continuous(
    breaks = seq(-36, 48, by = 12),
    labels = function(x) ifelse(x == 0, "Jun\n2015",
                         paste0(ifelse(x > 0, "+", ""), x, "\nmo"))
  ) +
  labs(
    title    = "Aerospace Validity: Primary Spec vs. Including NAICS 3364",
    subtitle = "NAICS 3364 (Boeing) is financially unconstrained — including it should not change results",
    x        = "Months relative to charter lapse (June 2015)",
    y        = "Coefficient (log exports per unit intensity)",
    color    = NULL, fill = NULL,
    caption  = paste0(
      "Notes: Primary spec excludes NAICS 3364 (84 industries); ",
      "alternative includes it (85 industries).\n",
      "95% CI bands shown. SEs clustered at NAICS-4 level. ",
      "Close tracking validates the aerospace exclusion."
    )
  ) +
  theme_paper() +
  theme(legend.position = "bottom")

ggsave(file.path(FIG_DIR, "aerospace_validity.pdf"),
  aero_plot, width = 10, height = 5, bg = "transparent")
ggsave(file.path(FIG_DIR, "aerospace_validity.png"),
  aero_plot, width = 10, height = 5, dpi = 300, bg = "white")

message("Saved aerospace_validity.pdf and aerospace_validity.png")

# ---------------------------------------------------------------------------
# 5. Figure 7: Treatment Distribution
# ---------------------------------------------------------------------------

message("Building treatment distribution figure...")

# Manufacturing industries only (same sample as analysis); highlight 3364
mfg <- treatment |>
  filter(grepl("^3[1-3]", naics4)) |>
  mutate(is_aerospace = naics4 == "3364")

dist_plot <- ggplot(mfg, aes(x = ExImIntensity_k)) +
  geom_histogram(
    data   = filter(mfg, !is_aerospace),
    bins   = 30, fill = primary_blue, color = "white", alpha = 0.85
  ) +
  geom_vline(
    data = filter(mfg, is_aerospace),
    aes(xintercept = ExImIntensity_k),
    linetype = "dashed", color = negative_red, linewidth = 0.7
  ) +
  annotate("text",
    x     = filter(mfg, is_aerospace)$ExImIntensity_k + 0.002,
    y     = 12,
    label = "NAICS 3364\n(Aerospace,\nexcluded)",
    color = negative_red, size = 2.8, hjust = 0
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  labs(
    title    = "Distribution of Ex-Im Intensity Across Manufacturing Industries",
    subtitle = "Pre-period average (2006–2014): Ex-Im authorizations / total US exports",
    x        = "ExImIntensity_k = Ex-Im auth. / US exports (2006–2014)",
    y        = "Number of NAICS-4 industries",
    caption  = "Notes: 85 manufacturing NAICS-4 industries (31–33xx). Red dashed line = NAICS 3364 (excluded from primary spec)."
  ) +
  theme_paper()

ggsave(file.path(FIG_DIR, "treatment_distribution.pdf"),
  dist_plot, width = 8, height = 4.5, bg = "transparent")
ggsave(file.path(FIG_DIR, "treatment_distribution.png"),
  dist_plot, width = 8, height = 4.5, dpi = 300, bg = "white")

message("Saved treatment_distribution.pdf and treatment_distribution.png")

# ---------------------------------------------------------------------------
# 4. Summary
# ---------------------------------------------------------------------------

message(sprintf("\nFigures saved to: %s", FIG_DIR))
message("  - event_study.pdf / .png")
message("  - event_study_short.pdf / .png")
message("  - import_placebo.pdf / .png")
message("  - fake_placebo_2012.pdf / .png")
message("  - fake_placebo_2013.pdf / .png")
message("  - aerospace_validity.pdf / .png")
message("  - treatment_distribution.pdf / .png")
