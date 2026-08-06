# Phase 2 — Case 2: United Kingdom (MCS), harmonised STEM-aspiration models
Generated: 2026-08-06

Design: survey::svyglm — strata = country x pttype2, PSU = sptn00, weight = fovwt2.
Outcome: stem_aspiration_soc (narrow SOC2010 STEM; health separate). Tech PRIMARY = self-report.

## Aspiration rate by sex (compare Phase-1 PISA UK: F 5.4% / M 15.1%)
- Female: STEM 5.6% | health 27.4%
- Male: STEM 21.8% | health 7.7%

## Full model (self-report primary)
- Male: OR 2.77 [2.15, 3.57], p=2.82e-14
- Gaming (self-report): OR 1.51 [1.32, 1.73], p=2.48e-09
- Social media (self-report): OR 0.75 [0.68, 0.82], p=8.33e-09
- TV/screen: OR 0.93 [0.84, 1.02], p=0.124

## Diary robustness (gold standard; total digital = null control)
- Gaming (diary): OR 0.98 [0.86, 1.10], p=0.697
- Social media (diary): OR 0.78 [0.66, 0.93], p=0.00498
- Total digital time (null control): OR 1.22 [1.06, 1.41], p=0.00639

## FDR (tech family): see mcs_fdr.csv ; interactions: mcs_techtype_gender_interactions.csv

## SOC-211 sensitivity (excl. 211; conservative STEM definition)
- Female: STEM(excl211) 1.9%
- Male: STEM(excl211) 17.0%
- Male: OR 5.77 [3.73, 8.92], p=3.29e-14
- Gaming (self-report): OR 1.67 [1.43, 1.96], p=3.39e-10
- Social media (self-report): OR 0.79 [0.71, 0.88], p=2.76e-05
