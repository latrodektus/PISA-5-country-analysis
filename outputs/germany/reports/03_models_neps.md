# Phase 2 — Case 3: Germany (NEPS SC4), harmonised STEM-aspiration models
Generated: 2026-08-06

Design: survey::svyglm — PSU = ID_i (school), strata = stratum_exp, weight = w_t1.
Outcome: stem_aspiration (narrow ISCO 21/25/31/35; health separate, native ISCO-08).
Tech: gaming_z (well measured); social_z = 2010-era internet/ICT PROXY (no social-media item).

## Aspiration rate by sex (compare Phase-1 PISA Germany: F 5.5% / M 9.5%)
- Female: STEM 7.9% | health 20.7%
- Male: STEM 14.8% | health 3.6%

## Full model
- Male: OR 1.99 [1.53, 2.58], p=3.55e-07
- Gaming: OR 1.09 [0.95, 1.24], p=0.209
- Social/online (proxy): OR 0.81 [0.73, 0.89], p=5.38e-05
- Parental HISEI (z): OR 1.57 [1.39, 1.78], p=2.68e-12

## Interactions: see neps_techtype_gender_interactions.csv ; FDR: neps_fdr.csv ; by sex: neps_sex_stratified.csv
