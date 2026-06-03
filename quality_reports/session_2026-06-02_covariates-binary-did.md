# Session Summary: Covariates, Binary DiD, and Manuscript Cleanup
**Date:** 2026-06-02
**Goal:** Fix a stale bibliography entry, add a LaTeX regression table, compile the manuscript, generate the treatment distribution figure, explore the identification problem in the continuous DiD, add a binary treatment specification, and build theoretically motivated covariate controls.

---

## What We Did

### 1. Fixed `Bibliography_base.bib` — Agarwal citation
The `Agarwal2018_exim` entry was a placeholder pointing to an unrelated mortgage refinancing paper. Replaced with the correct entry:

> Agarwal, Natasha and Wang, Zheng (2018). "Does the US EXIM Bank Really Promote US Exports?" *The World Economy*, 41(5), 1378–1414. DOI: 10.1111/twec.12537.

### 2. Added LaTeX table output to `04_tables.R`
`modelsummary`'s default LaTeX backend uses the `tabularray` package, which is not in TeX Live 2020. Built a hand-crafted booktabs table instead using `writeLines()` with helper functions (`fmt3`, `star`, `pull_row`). Output saved to `paper/tables/table_did_baseline_tex.tex`.

Fixed two bugs along the way:
- `r2(mod, type="within")` is wrong syntax; correct is `r2(mod, "wr2")`
- Within-R² ≈ 0.00004 (rounds to 0.000); switched to Adj. R² (`"ar2"` ≈ 0.974)

### 3. Compiled the manuscript (3-pass XeLaTeX + BibTeX)
`paper/manuscript.pdf` compiled cleanly to 17 pages. Only float placement warnings remain.

### 4. Generated treatment distribution figure
Ran `03_figures.R` to produce `Figures/treatment_distribution.pdf/.png`.

### 5. Interpreted the main results — identified the dilution problem
Baseline continuous DiD: **β = −0.168, SE = 1.033, p = 0.871** (not significant).

Root cause: after excluding aerospace (NAICS 3364), 84 industries remain but ~74 have near-zero ExIm intensity (mean 0.89%, median 0.27%). The ~10 genuinely treated industries are averaged down by the near-zero majority, diluting the signal to noise.

The old JMP found a 2.2% effect using synthetic control, which explicitly restricts to high-intensity treated units vs. near-zero controls. Binary DiD replicates this design.

### 6. Added binary treatment specification to `02_analyze.R` (Section 9)
- **Treated:** ExImIntensity_k > sample mean (≈0.009) → 19 industries
- **Control:** ExImIntensity_k < 0.001 (near-zero) → 18 industries
- Middle group (47 industries) dropped

**Binary DiD result:** β = −0.161, SE = 0.067, **p = 0.022** (significant)

Pre-trend test: massively rejects (F ≈ 2.3×10¹¹). Treated industries are large capital-goods exporters with structurally different trajectories from small manufacturer controls.

### 7. Built `00b_construct_covariates.R` — three theoretically motivated controls
Created a new script to construct industry-level controls motivated by Chaney (2016), Manova (2013), and Leibovici (2021):

| Covariate | Source | Construction | Coverage |
|---|---|---|---|
| Asset tangibility (ppent/at) | Compustat | Pre-period median by NAICS-4; winsorized 1/99%; SIC crosswalk for NAICS assignment | 85 industries |
| Small business share | CBP 2007–2014 | Employees in <20-worker firms / total; national CBP files | 86 industries |
| Labor productivity (2007=100) | BLS MFP | Pre-period mean of index; merged at 3-digit NAICS | 86 industries |

Correlations with ExIm intensity: −0.033 (tangibility), −0.125 (small biz), +0.080 (LP). Low correlations confirm these controls won't absorb treatment variation.

**Bugs fixed during development:**
- CBP national files have no `lfo` column (that's county-level only); removed the filter
- BLS MFP Excel: row 1 is a title; column headers are in row 2 → needed `skip=1`
- BLS measure name is `"Labor productivity"` (lowercase 'p'), not `"Labor Productivity"`
- Year columns in MFP file have mixed types (double/character due to `"n.a."` cells) → `values_transform = list(lp_index = as.character)` in `pivot_longer`

Output: `scripts/R/_outputs/industry_covariates.rds`

### 8. Updated `02_analyze.R` Section 9b — theoretically motivated covariate specs
Replaced the atheoretical export-size quartile approach with:
- **(i) Industry-specific linear trends**
- **(ii) Asset tangibility quartile × date FE**
- **(iii) Small business share quartile × date FE**
- **(iv) Both structural controls together**

---

## Results Summary

| Specification | β | SE | p |
|---|---|---|---|
| Continuous DiD (baseline) | −0.168 | 1.033 | 0.871 |
| Binary DiD (baseline) | −0.161 | 0.067 | 0.022 |
| + industry trends | −0.106 | 0.098 | 0.286 |
| + tangibility × date FE | −0.160 | 0.069 | 0.025 |
| + small biz × date FE | −0.136 | 0.072 | 0.066 |
| + both structural controls | −0.145 | 0.070 | 0.046 |

**Key takeaway:** Point estimate stable at −0.11 to −0.16 across all specifications (~10–15% export reduction). But all pre-trend tests massively fail (F > 10¹¹), including the covariate specs — the controls don't absorb the structural heterogeneity between treated and control industries. The industry trends spec (p=0.286) is the most credible DiD result; the binary baseline (p=0.022) is significant but not identified off parallel trends.

---

## New/Modified Files

| File | Status | Description |
|---|---|---|
| `Bibliography_base.bib` | Modified | Corrected Agarwal2018_exim citation |
| `scripts/R/04_tables.R` | Modified | Added hand-built LaTeX table output |
| `paper/tables/table_did_baseline_tex.tex` | New | Three-column booktabs regression table |
| `scripts/R/02_analyze.R` | Modified | Added binary DiD (Section 9) + theoretically motivated covariate specs (Section 9b) |
| `scripts/R/00b_construct_covariates.R` | New | Constructs asset tangibility, small biz share, labor productivity by NAICS-4 |
| `scripts/R/_outputs/industry_covariates.rds` | New | Industry covariate table (86 NAICS-4 industries) |
| `scripts/R/_outputs/panel_binary.rds` | New/Updated | Binary treatment panel with covariate quartile variables |
| `scripts/R/_outputs/did_binary*.rds` | New | Binary DiD model objects (baseline + 4 covariate specs) |
| `paper/manuscript.pdf` | Regenerated | 17 pages, compiles clean |

---

## To-Dos

### High priority (identification problem)
- [ ] **Consider synthetic control** — the binary DiD pre-trend failure suggests DiD isn't the right design. The JMP's synthetic control approach (Galiani & Quistorff 2017) explicitly models each treated unit's counterfactual from a pool of near-zero controls. This is likely the path to credible identification.
- [ ] **Or: matched DiD** — restrict controls to industries matched on pre-period export growth trajectory (e.g., propensity score or coarsened exact matching on pre-period trend + industry characteristics). Reduces the structural heterogeneity problem.
- [ ] **Event study figure for binary + covariate specs** — visually inspect whether the industry-trends or tangibility×date spec actually flattens the pre-period coefficients, even if the joint F-test still rejects.

### Manuscript
- [ ] Add binary DiD results and robustness table to `paper/manuscript.tex`
- [ ] Fill `\todo{}` sections: abstract, lit review, theory section, results interpretation, conclusion
- [ ] Generate ExIm authorizations bar chart for background section
- [ ] Wild cluster bootstrap p-values (Roodman et al. 2019) for robustness — `00_run_all.R` pipeline needs a WCB step

### Pipeline
- [ ] Add `00b_construct_covariates.R` to `00_run_all.R` (currently not in the pipeline; must be run manually before `02_analyze.R`)
- [ ] Run `03_figures.R` after any `02_analyze.R` changes to regenerate figures

### Nice-to-have
- [ ] Heterogeneity analysis: does the effect concentrate in the months of the gap (Jul–Nov 2015) or persist after reauthorization?
- [ ] PPML robustness — log-OLS drops zero-trade cells; PPML retains them and is theory-consistent (Santos Silva & Tenreyro 2006)
