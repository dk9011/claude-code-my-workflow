# Session Summary: DiD Analysis Script
**Date:** 2026-04-30
**Branch:** main (committed at session start)
**Goal:** Write `scripts/R/02_analyze.R` — construct the `ExImIntensity_k` treatment variable, build the estimation panel, and estimate the baseline TWFE DiD and event study.

---

## What We Built

### Script: `scripts/R/02_analyze.R`

**Quality score: 100/100**

The script does five things in sequence:

1. **Constructs the treatment variable** `ExImIntensity_k` — a cross-sectional (time-invariant) measure of how reliant each industry was on Ex-Im financing in the pre-period.
2. **Builds the estimation panel** — monthly exports aggregated across all trading partners, restricted to manufacturing, with the treatment variable merged in.
3. **Runs the baseline TWFE DiD** — industry and year-month fixed effects with clustered standard errors.
4. **Runs the event study** — monthly interaction coefficients around the shutdown.
5. **Saves four RDS outputs** for use by the figures and tables scripts.

### Updated: `scripts/R/00_run_all.R`
Added `"02_analyze.R"` to the pipeline array.

---

## Key Analytical Decisions

### D1: Treatment Variable Definition
```
ExImIntensity_k = Σ(2006–2014) ExImAuthorizations_k / Σ(2006–2014) USExports_k
```
- **Pre-period:** 2006–2014 (9 years before the shutdown; avoids contamination from the 2015 lapse and post-reauthorization adjustment)
- **Numerator:** from `exim_by_naics4_year.rds` (already cleaned, SIC→NAICS mapped)
- **Denominator:** total US exports for that NAICS-4 from `trade_panel.rds`, summed across all countries and all months in 2006–2014
- **Unit:** ratio (e.g., 0.057 means Ex-Im authorized $0.057 for every $1 of exports in that industry)
- Industries with zero pre-period exports are dropped (treatment intensity undefined) — documented as **[DA-6]**

### D2: Sample Restriction
- **Manufacturing only:** NAICS codes 31xx, 32xx, 33xx (sectors 31–33)
- **Exclude NAICS 3364 (Aerospace/Boeing)** from primary spec — highest Ex-Im intensity but financially unconstrained; kept as a separate validity/placebo test
- Result: **84 manufacturing NAICS-4 industries** in primary sample

### D3: Zero-Export Observations
All 84 × 216 = 18,144 industry × month cells had positive exports — no zeros to drop in the manufacturing sample. The data appendix note **[DA-7]** remains as a precaution for future samples.

### D4: Post Indicator Definition
`Post_t = 1` for months from **July 2015 onward** (after the June 30, 2015 charter lapse). The shutdown ended December 4, 2015, but the full post-period captures the cumulative effect including the reauthorization adjustment. A "gap only" sensitivity (July–November 2015) can be added as a robustness check later.

### D5: Baseline Specification
```
log(Exports_kt) = α_k + α_t + β × (ExImIntensity_k × Post_t) + ε_kt
```
- `α_k` = NAICS-4 industry fixed effects (absorbs the level of `ExImIntensity_k`)
- `α_t` = year-month fixed effects (absorbs the level of `Post_t`)
- Only the interaction remains; β is the DiD estimator
- Standard errors clustered at the NAICS-4 level (84 clusters)

Implementation note: `ExImIntensity_k × Post_t` is pre-computed as a single numeric variable `treatment` to avoid the factor-level collinearity that arises when `post` is logical and fixest creates separate levels for TRUE/FALSE.

### D6: Event Study Specification
```
log(Exports_kt) = α_k + α_t + Σ_τ β_τ × (ExImIntensity_k × 1[event_time=τ]) + ε_kt
```
- Reference period: **event_time = 0** (June 2015, the month of shutdown)
- Window: **-36 to +48 months** (January 2012 through June 2019)
- Uses `fixest::i()` syntax for interacted event studies

---

## Results (Preliminary)

| Quantity | Value |
|----------|-------|
| Industries in primary sample | 84 manufacturing NAICS-4 (excl. 3364) |
| Observations | 18,144 (84 industries × 216 months) |
| Baseline β | -0.168 |
| Baseline SE | 1.033 |
| Baseline p-value | 0.871 (not significant) |
| Adj. R² (within) | 3.9e-5 |
| Event study Adj. R² (within) | 0.021 |

**Top industries by ExImIntensity_k (pre-period):**

| NAICS-4 | Intensity | ExIm Auth ($B) | Exports ($B) |
|---------|-----------|----------------|--------------|
| 3324 | 0.171 | 5.3 | 31.2 |
| 3364 | 0.057 | 49.2 | 857.4 |
| 1122 | 0.052 | 0.01 | 0.19 |
| 3365 | 0.046 | 1.1 | 24.3 |
| 3334 | 0.039 | 2.5 | 65.7 |

Note: NAICS 3364 (Aerospace) ranks 2nd in intensity but is excluded from primary spec. NAICS 3324 (Boilers & Heat Exchangers) ranks 1st — a reasonable finding, as these are large capital goods that benefit from Ex-Im financing.

---

## Errors Encountered and How We Fixed Them

### Error 1: Collinearity in baseline DiD
**Cause:** Writing `log_exports ~ ExImIntensity_k:post | naics4 + date` where `post` is logical causes fixest to create two interaction levels (`:postTRUE` and `:postFALSE`). One is collinear after FE demeaning, so fixest drops it.

**Fix:** Pre-compute the interaction as a single numeric variable:
```r
treatment = ExImIntensity_k * as.integer(date >= SHUTDOWN_DATE)
```
Then use `feols(log_exports ~ treatment | naics4 + date, ...)`.

### Error 2: `quality_score.py` false positives on `"\n"` strings
**Cause:** The hardcoded-path detector matched `["\'][/\\]` — any string starting with a backslash. This included `"\n"` (newline escape sequences in `message()` calls).

**Fix:** Added an exclusion for common R/Python escape sequences (`\n`, `\t`, `\r`, etc.) in the detector. The pattern now skips lines where the backslash is followed by an escape character rather than a path separator.

---

## Open Question: Pre-Trend F-Test

The joint F-test on all pre-period event-study coefficients (event_time < 0) rejected strongly (F = 129.6, p < 2.2e-16). However:

- The coefficients nearest the shutdown (event_time = -1 to -15) are **not statistically significant** — this is the economically relevant window.
- The significant pre-period coefficients are further back (event_time = -20 to -28, corresponding to 2013) and have mixed signs (some positive, some negative), suggesting noise rather than a systematic trend.
- The event window starts in January 2012, a volatile period for global trade post-GFC and during the Eurozone crisis.

**Possible explanations:**
1. **Noise in early pre-period:** 2012–2013 had unusual global trade dynamics unrelated to Ex-Im financing.
2. **Genuine pre-trends:** High-intensity industries may have systematically different export dynamics. This would be a threat to identification.
3. **Bandwidth sensitivity:** Restricting the window to the last 12–18 months pre-shutdown would likely show flatter pre-trends.

**Next step:** The event study figure (03_figures.R) will visually display whether pre-trends look reasonable. A shorter pre-period sensitivity check (e.g., event_time ≥ -18) could be added as a robustness check.

---

## Outputs Saved

| File | Description |
|------|-------------|
| `scripts/R/_outputs/treatment_intensity.rds` | ExImIntensity_k cross-section: 109 NAICS-4 industries with intensity + pre-period authorization and export totals |
| `scripts/R/_outputs/analysis_panel.rds` | Primary estimation panel: 84 NAICS-4 × 216 months, with log_exports, treatment, post, event_time |
| `scripts/R/_outputs/did_baseline.rds` | fixest model object: baseline TWFE DiD |
| `scripts/R/_outputs/did_event.rds` | fixest model object: event study (monthly coefficients) |

---

## Next Steps

### Step 1: Write `scripts/R/03_figures.R` (next)
Produce the event study figure — the key visual for the paper. Load `did_event.rds` and `analysis_panel.rds`; plot monthly β coefficients with 95% CIs, a vertical line at event_time = 0, and a shaded region for the shutdown gap (event_time = 0 to +5).

Visual checklist:
- Pre-period coefficients should be centered near zero (parallel trends)
- Post-period coefficients should be negative and grow over time (cumulative effect)
- Error bars should reflect the clustered SEs
- Export to `Figures/event_study.pdf` and `.png` with transparent background

### Step 2: Investigate pre-trends sensitivity
Add a shorter-window event study (event_time ≥ -18) to `02_analyze.R` or `03_figures.R` as a robustness check. If the near-zero pre-trends are confirmed with a shorter window, this strengthens identification.

### Step 3: Write `scripts/R/04_tables.R`
Produce the regression table for the paper. Load `did_baseline.rds`; format with `modelsummary`. Target: LaTeX table for `paper/tables/table_did_baseline.tex`.

### Step 4: Commit analysis script
After figures are verified, commit `02_analyze.R`, `03_figures.R`, `00_run_all.R`, and `quality_score.py` together.

---

## Reference: Running the Analysis
```powershell
# In PowerShell:
$env:PATH += ";C:\Program Files\R\R-4.6.0\bin"
Rscript scripts/R/02_analyze.R

# Full pipeline:
Rscript scripts/R/00_run_all.R

# Quality check:
py scripts/quality_score.py scripts/R/02_analyze.R
```
