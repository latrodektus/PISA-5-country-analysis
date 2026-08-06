# Does unequal digital use account for the STEM-aspiration sex gap?

Generated: 2026-08-06

g-computation decomposition on the probability scale. `gap_model` is the
model-implied male-female gap; `explained_*` is how much of that gap closes
when girls are given boys' gaming and social-media distributions (mean shift
and quantile map). Percentage points throughout. Design-based CIs from each
country's replicate weights (bootstrap replicates for UK/Germany/Korea).

## Part A -- exposure distributions by sex (the gaps the argument needs)

- Australia | gaming_z: male 0.45 (SD 0.87), female -0.49 (SD 0.72), difference 0.94 SD (d = 1.18)
- Australia | social_z: male -0.01 (SD 0.97), female 0.10 (SD 0.87), difference -0.11 SD (d = -0.12)
- UK | gaming_z: male 0.52 (SD 0.87), female -0.45 (SD 0.86), difference 0.97 SD (d = 1.13)
- UK | social_z: male -0.21 (SD 0.96), female 0.30 (SD 0.97), difference -0.51 SD (d = -0.53)
- Germany | gaming_z: male 0.43 (SD 1.04), female -0.47 (SD 0.64), difference 0.90 SD (d = 1.04)
- Germany | social_z: male 0.03 (SD 1.02), female -0.03 (SD 0.94), difference 0.06 SD (d = 0.06)
- USA | gaming_z: male 0.39 (SD 1.18), female -0.35 (SD 0.64), difference 0.74 SD (d = 0.78)
- USA | social_z: male -0.07 (SD 1.00), female 0.13 (SD 1.04), difference -0.19 SD (d = -0.19)
- Korea | gaming_z: male 0.39 (SD 0.92), female -0.38 (SD 0.93), difference 0.77 SD (d = 0.84)
- Korea | social_z: male -0.19 (SD 0.98), female 0.19 (SD 0.98), difference -0.38 SD (d = -0.39)

## Part B/C -- gap and decomposition, per country (percentage points)

- Australia: observed gap 16.0 pp | explained (mean shift) 1.30 pp = 8.1% of gap | explained (quantile map) 1.64 pp = 10.2% | gaming channel 1.28 pp | social channel 0.02 pp
- UK: observed gap 16.3 pp | explained (mean shift) 2.49 pp = 15.3% of gap | explained (quantile map) 2.55 pp = 15.6% | gaming channel 1.31 pp | social channel 0.98 pp
- Germany: observed gap 7.3 pp | explained (mean shift) 1.08 pp = 14.7% of gap | explained (quantile map) 1.34 pp = 18.4% | gaming channel 1.14 pp | social channel -0.05 pp
- USA: observed gap 4.4 pp | explained (mean shift) 0.14 pp = 3.2% of gap | explained (quantile map) 0.29 pp = 6.6% | gaming channel 0.10 pp | social channel 0.04 pp
- Korea: observed gap 13.5 pp | explained (mean shift) 1.00 pp = 7.4% of gap | explained (quantile map) 0.51 pp = 3.7% | gaming channel 0.29 pp | social channel 0.65 pp

## Pooled across countries (percentage points; HK = Hartung-Knapp)

- gap_model (k=5): FE 11.30 [10.57, 12.03] | RE 11.52 [6.45, 16.58] | RE-HK [4.86, 18.17] | prediction interval [-5.66, 28.70] | I2=98%, tau=5.70
- explained_mean (k=5): FE 0.84 [0.27, 1.40] | RE 0.85 [0.26, 1.44] | RE-HK [0.02, 1.68] | prediction interval [-0.09, 1.79] | I2=5%, tau=0.16
- explained_qmap (k=5): FE 1.00 [0.17, 1.82] | RE 1.00 [0.17, 1.82] | RE-HK [0.07, 1.93] | prediction interval [0.07, 1.93] | I2=0%, tau=0.00

READ THIS BEFORE INTERPRETING:
- If `explained_*` is near zero, the honest conclusion is that gendered digital
  use does NOT account for the aspiration gap, and the paper must be reframed
  around correlates of individual aspiration rather than around the gap.
- These are associational decompositions under an observational model. They
  describe how much of the gap co-varies with exposure differences; they do not
  identify what would happen if digital environments were actually changed.
- Non-collapsibility is why this is done on the probability scale rather than
  by comparing male odds ratios across models.
