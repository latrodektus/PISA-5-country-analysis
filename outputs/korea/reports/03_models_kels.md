# Phase 2 — Case 5: Korea (KELS 2013), harmonised STEM-aspiration models
Generated: 2026-08-06

Design: survey::svyglm, school-clustered (ids=~school; no sampling weight in the file).
Outcome: stem_aspiration (narrow STEM from free-text occupation lookup; health separate).
Tech: gaming (L2Y5S3604), social/online (L2Y5S3603+3605).

## Aspiration rate by sex (compare Phase-1 PISA Korea: F 7.7% / M 16.4%)
- Female: STEM 3.1% | health 13.7%
- Male: STEM 16.6% | health 5.8%

## Full model
- Male: OR 5.66 [4.28, 7.49], p=1.07e-31
- Gaming: OR 0.97 [0.84, 1.13], p=0.736
- Social/online: OR 0.65 [0.54, 0.78], p=2.7e-06
- Total screen time (null control): OR 1.37 [1.07, 1.76], p=0.0113
- SES/income (z): OR 1.11 [1.03, 1.21], p=0.00892

## Interactions: kels_techtype_gender_interactions.csv ; FDR: kels_fdr.csv ; by sex: kels_sex_stratified.csv
