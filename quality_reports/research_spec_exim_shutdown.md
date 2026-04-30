# Research Specification: Export Credit and Export Performance — Causal Evidence from the 2015 Ex-Im Bank Shutdown

**Date:** 2026-04-29
**Researcher:** dk9011

---

## Research Question

Does access to government-backed export credit causally increase US exports, and what is the elasticity of export value with respect to export financing availability?

---

## Motivation

Access to export finance is widely argued to be a critical enabler of international trade, particularly for firms facing liquidity constraints in covering the fixed costs of entering foreign markets. Despite large government expenditures on export credit agencies (ECAs) worldwide, credible causal evidence on whether such programs actually increase exports remains scarce. The challenge is that ECA financing is endogenous to export opportunities: firms seek guarantees precisely when they expect to export.

The US Export-Import (Ex-Im) Bank is the official export credit agency of the United States, providing direct loans, loan guarantees, and working capital financing to US exporters. Its charter lapsed on June 30, 2015, due to Congressional deadlock, rendering it unable to approve new transactions for approximately six months until reauthorization on December 4, 2015. This shutdown constitutes a rare, plausibly exogenous policy shock to the availability of export credit — driven by political considerations unrelated to industry-level export conditions — that can be used to credibly identify the causal effect of export financing on trade.

The closest existing paper is Agarwal and Wang (2018), who study whether Ex-Im authorizations predict bilateral US exports using a panel gravity framework. Their analysis documents a positive correlation between authorizations and exports but the observational design leaves open endogeneity concerns: authorization levels are determined in part by export opportunities, making causal interpretation difficult. This paper fills that gap by exploiting the 2015 shutdown as a quasi-experiment, using pre-shutdown industry-level Ex-Im reliance as treatment intensity in a difference-in-differences design. A novel theoretical model — embedding a government credit guarantee program into a Melitz-Chaney gravity framework with liquidity constraints — provides the theoretical motivation and delivers the reduced-form predictions tested empirically.

---

## Theoretical Framework

### Model Structure

The theoretical section develops an original model with the following components:

1. **Baseline gravity structure:** Melitz (2003) / Chaney (2016) heterogeneous-firm model with CES preferences, iceberg trade costs, and fixed export entry costs. Firms draw both a productivity level and an exogenous liquidity endowment from joint distributions. Fixed export entry costs must be financed upfront and cannot be fully financed externally through private credit markets.

2. **Liquidity constraint (following Chaney 2016):** A firm can export to destination *j* only if its domestic profits plus liquidity endowment plus any available external financing cover the fixed export entry cost for that destination. Without government support, firms with liquidity below a threshold cannot export regardless of productivity.

3. **Government credit guarantee (novel parameter):** The Ex-Im Bank is parameterized as a credit guarantee program that provides financing equal to a fraction φ of the fixed export entry cost to constrained firms. This tops up the effective liquidity of firms at the constrained margin, allowing firms with liquidity just below the threshold to enter export markets. φ captures the generosity / availability of the program; the 2015 shutdown maps to a reduction in φ toward zero.

### Key Propositions

**Proposition 1 (Extensive margin):** A reduction in φ raises the effective liquidity threshold for export entry, causing the least-liquid marginal exporters to exit. The mass of active exporters per destination falls. Industries where more firms were at the constrained margin (high pre-shock Ex-Im reliance) experience larger declines in the number of active exporters.

**Proposition 2 (Intensive margin):** If φ also supports working capital financing (not just entry costs), then remaining exporters sell less per destination when φ falls. Total export value falls through both margins.

**Proposition 3 (Heterogeneity):** The aggregate export decline from a reduction in φ is increasing in the industry-level share of constrained firms (proxied by pre-shutdown Ex-Im authorization intensity). Industries with zero constrained firms (zero Ex-Im reliance) are unaffected.

**Proposition 4 (Gravity prediction):** The gravity structure delivers a structural equation for bilateral exports as a function of φ, trade costs, and firm distributions. In the reduced form, the shutdown interacted with pre-shock industry reliance identifies the causal effect.

**Proposition 5 (Import placebo):** The shock is supply-side — it reduces financing available to US exporters. US imports are unaffected, providing a clean placebo prediction.

---

## Hypotheses

**Primary hypothesis:** Industries with higher pre-2015 Ex-Im authorization intensity experience larger declines in export value after the June 30, 2015 shutdown, relative to industries with low or zero Ex-Im reliance. The effect reverses (partially) after the December 2015 reauthorization.

**Secondary hypotheses:**
- The extensive margin (number of active export destinations per industry) declines more than the intensive margin (value per destination), consistent with the fixed-cost financing channel.
- Effects are larger for exports to destinations where Ex-Im historically concentrated (emerging markets, higher country risk).
- US imports in the same industries are unaffected (placebo).
- The elasticity of exports with respect to export financing availability is negative and statistically significant.

---

## Empirical Strategy

### Treatment Variable

**Pre-shutdown Ex-Im authorization intensity** at the 4-digit NAICS industry level:

```
ExImIntensity_k = Σ_{t=2006}^{2014} ExImAuthorizations_{kt} / Σ_{t=2006}^{2014} USExports_{kt}
```

Averaged over 2006–2014 to smooth lumpy individual deals and to ensure the measure is pre-determined at the time of the shock. A binary version (any vs. no Ex-Im exposure) is reported as a robustness check.

**Note on aerospace:** NAICS 3364 (Aerospace Products and Parts, primarily Boeing) receives approximately 49% of all Ex-Im authorizations by value but is arguably financially unconstrained — Ex-Im provides financing to foreign buyers of Boeing aircraft, not to Boeing itself. Consistent with the implication of Chaney (2016) that very high-productivity firms need no exogenous liquidity and are therefore unaffected by liquidity shocks, aerospace is excluded from the primary specification and included as a validity test (expected: near-zero effect).

### Primary Specification — Two-Way Fixed Effects DiD

**Event-study (preferred):**
```
ln X_kt = Σ_{τ≠2014} β_τ (ExImIntensity_k × 1[month=τ]) + α_k + γ_t + ε_kt
```

where X_kt is total US export value in industry k in month t (summing over all destinations), α_k are industry fixed effects, γ_t are month-year fixed effects. β_τ for τ < 2015 tests pre-trends (must be statistically zero); β_τ for τ ∈ [Jul 2015, Dec 2015] identifies the shutdown effect; β_τ for τ > Dec 2015 identifies partial recovery.

**Compact DiD:**
```
ln X_kt = β (ExImIntensity_k × Post_t) + α_k + γ_t + ε_kt
```

where Post_t = 1 for July 2015 – December 2015. Coefficient β is the main DiD estimate.

### Gravity Extension — Triple Difference

```
ln X_jkt = β (ExImIntensity_k × Post_t) + α_jk + γ_jt + δ_kt + ε_jkt
```

where X_jkt is US exports to destination j in industry k in month t, α_jk are country × industry FEs (absorbing time-invariant bilateral comparative advantage), γ_jt are country × month-year FEs (absorbing all time-varying destination demand conditions), and δ_kt are industry × month-year FEs. Estimated by PPML to handle zero trade flows (Santos Silva and Tenreyro 2006; Larch et al. 2019).

### Elasticity Estimation

Two-stage structure:
- **First stage:** Regress the change in Ex-Im authorizations by industry (2015 vs. 2006–2014 average) on the interaction of pre-shock intensity × Post indicator.
- **Reduced form:** The DiD coefficient β above.
- **Elasticity:** β_RF / β_FS = % change in exports per % change in export financing availability. This is an IV/Wald-style estimate where the shutdown interacted with pre-shock intensity instruments for the change in Ex-Im financing.

### Aggregate Export Loss

Using the estimated β and the pre-shock distribution of ExImIntensity and export levels across industries, compute:
```
ΔX_aggregate = Σ_k X_k,pre × (exp(β × ExImIntensity_k) - 1)
```
This gives a dollar estimate of the total US export loss attributable to the 6-month shutdown.

### Robustness: Synthetic Control

For the 5 industries with the highest ExImIntensity (excluding aerospace), construct individual synthetic controls using pre-2015 export trends (2002–2014) and a donor pool of zero-Ex-Im industries. Inference via permutation (placebo synthetic controls applied to each donor unit). Augmented SCM (Ben-Michael, Feller, and Rothstein 2021) used when pre-treatment fit is imperfect.

### Standard Errors

Clustered by 4-digit NAICS industry (the level of treatment assignment). Wild cluster bootstrap (Roodman et al. 2019) reported for robustness given moderate number of treated clusters.

---

## Placebo and Validity Tests

| Test | Specification | Expected Result |
|------|--------------|-----------------|
| Import placebo | Replace exports with imports in primary spec | β_imports ≈ 0 |
| Fake shutdown 2012 | Replace Post_t = 1[year=2012] | β_fake ≈ 0 |
| Fake shutdown 2013 | Replace Post_t = 1[year=2013] | β_fake ≈ 0 |
| Aerospace validity | Include aerospace; test β_aerospace | β_aerospace ≈ 0 (unconstrained) |
| Post-reauthorization recovery | β_2016 smaller than β_2015 | Partial reversal |
| Destination heterogeneity | Effect larger in high-risk destinations | Ex-Im-concentrated markets see bigger decline |
| Pre-trend test | Event-study dummies for 2002–2014 | All β_τ ≈ 0 for τ < 2015 |

---

## Data

### Primary Datasets

| Dataset | Source | Coverage | Unit |
|---------|--------|----------|------|
| US Export values | US Census Bureau (USA Trade Online) | Monthly, 2002–2019, by country × 4-digit NAICS | Country × NAICS-4 × month |
| US Import values | US Census Bureau (USA Trade Online) | Monthly, 2002–2019, by country × 4-digit NAICS | Country × NAICS-4 × month |
| Ex-Im Bank Authorizations | Ex-Im Bank (deal-level, FOIA/public data) | Oct 2006 – Jun 2021, by deal | Deal-level (country × NAICS × date) |

### Key Variables

- **Outcome (primary):** Log monthly US export value by 4-digit NAICS industry (aggregate and by destination)
- **Outcome (extensive margin):** Number of active export destination countries per industry per month
- **Treatment:** ExImIntensity_k (pre-determined, 2006–2014 average authorization-to-export ratio by NAICS-4)
- **Shock indicator:** Post_t = 1 for July–December 2015
- **Placebo outcome:** Log monthly US import value by 4-digit NAICS industry

### Sample

- **Unit of observation (primary):** 4-digit NAICS industry × month
- **Unit of observation (gravity):** Destination country × 4-digit NAICS industry × month
- **Time period:** January 2002 – December 2019 (216 months; 13 years pre-shock, 4.5 years post-shock)
- **Industry coverage:** ~90 manufacturing 4-digit NAICS industries
- **Treated industries (ExImIntensity > 0):** TBD from data; expected ~30–40 industries

---

## Expected Results

The primary expectation is a significant negative β in the DiD specification: industries with higher pre-2015 Ex-Im reliance should export less during the shutdown period (July–December 2015), with a partial reversal in 2016. The event-study plot should show flat pre-trends through 2014, a sharp decline in mid-2015, and partial recovery beginning in early 2016.

The elasticity estimate is expected to be meaningful in magnitude — consistent with the finding in Felbermayr and Yalcin (2013) that a 1% increase in ECA guarantee coverage raises exports by 0.012–0.017% in Germany. The US estimate may differ given institutional differences.

The import placebo is expected to show no effect (β ≈ 0), validating the supply-side mechanism. The aerospace industry is expected to show a smaller or zero effect, consistent with Boeing being financially unconstrained.

A potential surprise would be a large extensive-margin effect (many firms abandoning export markets entirely rather than simply selling less), which would have significant policy implications — it would suggest that the cost of the shutdown extended beyond the 6-month period via hysteresis (firms that exit face sunk re-entry costs).

---

## Contribution

This paper makes three contributions to the trade and finance literature. First, it provides the first credibly causal estimate of the effect of government export credit on export performance, exploiting the 2015 Ex-Im Bank shutdown as a quasi-experiment with pre-determined treatment intensity. This directly addresses the endogeneity problem in Agarwal and Wang (2018) and the broader literature on ECA effectiveness. Second, it develops an original theoretical model — a Melitz-Chaney gravity model augmented with a government credit guarantee parameter — that delivers clean, testable predictions mapping directly to the empirical design. Third, it provides aggregate dollar estimates of the US export losses from the shutdown, offering a policy-relevant quantification of the cost of ECA disruption.

---

## Open Questions

1. **Quorum loss (February 2015):** The Ex-Im Bank lost its quorum in February 2015, limiting new approvals to deals under $10M. Should this be treated as a separate "first stage" of the shutdown for large-deal industries? Could be used to sharpen identification.

2. **Hysteresis:** If firms exit export markets during the shutdown and face sunk re-entry costs, the β_2016 coefficient may not fully recover. Testing for hysteresis (slower recovery in industries with higher sunk export costs) is an interesting heterogeneity dimension.

3. **Program-type heterogeneity:** Working capital guarantees support intensive margin (existing exporters produce more for export); loan guarantees to foreign buyers support extensive margin (new deals). Breaking down authorizations by program type would allow testing which channel dominates, but requires more granular data cleaning.

4. **External finance dependence interaction:** Including the Rajan-Zingales (1998) external finance dependence measure as a second dimension of heterogeneity (ExImIntensity × ExternalFinanceDependence) would strengthen the connection to the Manova (2013) framework and provide an additional mechanism test.

5. **Destination-level Ex-Im data:** If authorizations can be disaggregated by destination × industry (not just industry), a destination-level placebo becomes possible: Ex-Im concentrated in India and Saudi Arabia → larger export declines to those destinations for affected industries.
