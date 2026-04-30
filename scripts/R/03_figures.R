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
# 3. Figure 2: Treatment Distribution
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
message("  - treatment_distribution.pdf / .png")
