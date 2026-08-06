# One instrument, many economies: individual-level PISA 2022 models

Generated: 2026-08-06

Economies modelled: 51. Same items, same year, same design, so any
heterogeneity below is NOT attributable to differing instruments.
Gaming and social-media items are time-use bands converted to ranks and
standardised within economy: this measures dose, not self-identification.

## Pooled estimates (REML, Hartung-Knapp, prediction intervals)

- [interaction] gaming_z (k=51): OR 1.003, HK [0.961, 1.046], p=0.899, q=0.899 | prediction [0.809, 1.242] | I2=51% | 29 positive / 22 negative country estimates
- [interaction] sexMale (k=51): OR 2.352, HK [2.186, 2.531], p=1.26e-28, q=6.31e-28 | prediction [1.471, 3.760] | I2=82% | 51 positive / 0 negative country estimates
- [interaction] social_z (k=51): OR 0.818, HK [0.785, 0.853], p=5.56e-13, q=9.27e-13 | prediction [0.656, 1.021] | I2=53% | 5 positive / 46 negative country estimates
- [interaction] escs (k=51): OR 1.319, HK [1.269, 1.370], p=1.53e-19, q=3.07e-19 | prediction [1.020, 1.704] | I2=86% | 50 positive / 1 negative country estimates
- [interaction] gaming_z:sexMale (k=51): OR 1.099, HK [1.039, 1.162], p=0.0013, q=0.00145 | prediction [0.843, 1.432] | I2=49% | 37 positive / 14 negative country estimates
- [interaction] sexMale:social_z (k=51): OR 0.897, HK [0.852, 0.944], p=8.57e-05, q=0.000107 | prediction [0.717, 1.121] | I2=41% | 16 positive / 35 negative country estimates
- [main] gaming_z (k=51): OR 1.069, HK [1.038, 1.101], p=3.87e-05, q=5.53e-05 | prediction [0.917, 1.247] | I2=59% | 39 positive / 12 negative country estimates
- [main] social_z (k=51): OR 0.754, HK [0.729, 0.780], p=5.18e-22, q=1.73e-21 | prediction [0.611, 0.932] | I2=75% | 1 positive / 50 negative country estimates
- [main] sexMale (k=51): OR 2.359, HK [2.202, 2.527], p=5.95e-30, q=5.95e-29 | prediction [1.521, 3.657] | I2=81% | 51 positive / 0 negative country estimates
- [main] escs (k=51): OR 1.319, HK [1.269, 1.371], p=1.49e-19, q=3.07e-19 | prediction [1.020, 1.706] | I2=86% | 50 positive / 1 negative country estimates

## How much of the sex gap does unequal digital use account for?

- Pooled across 51 economies: 0.05 pp explained (HK [-0.09, 0.19], prediction [-0.67, 0.77], I2=67%)
- Median country gap 8.5 pp; median share of the gap explained 1.6%

Compare with the five-panel estimate (~0.85-1.00 pp of an 11.5 pp gap, ~8%).

## Meta-regression: is the gaming slope conditioned by gaming culture?

- gaming_prevalence (k=51): slope -0.0857 (SE 0.0293), p=0.00514, q=0.00899, R2=0.15  [negative if gaming marks identity only where distinctive]
- gaming_sd_diff (k=51): slope +0.3426 (SE 0.1144), p=0.0043, q=0.00899, R2=0.15  [positive if a more sex-divided gaming culture strengthens the marker]
- social_sd_diff (k=51): slope -0.5853 (SE 0.1085), p=1.98e-06, q=1.39e-05, R2=0.37  [no directional prediction]
- gggi (k=47): slope +0.6083 (SE 0.2811), p=0.0358, q=0.0418, R2=0.09  [no directional prediction]
- log_gdp_pc (k=50): slope +0.0492 (SE 0.0173), p=0.00654, q=0.00915, R2=0.14  [no directional prediction]
- lfp_ratio_2022 (k=49): slope +0.0037 (SE 0.0010), p=0.00076, q=0.00266, R2=0.22  [no directional prediction]
- seats_women_2022 (k=48): slope +0.0016 (SE 0.0015), p=0.295, q=0.295, R2=0.02  [no directional prediction]

READ CAREFULLY: a negative slope on gaming_prevalence is the direct
quantitative support for the claim that gaming carries information only
where playing is socially distinctive. A null here means the paper should
report the cultural-conditioning account as untested rather than supported.

## Caveats
- Cross-sectional; aspiration and digital use are measured together.
- Time-use bands, not identification measures; the affinity/dose distinction
  cannot be tested here.
- Adjusted for ESCS only; achievement adjustment is script 16.
- Economies are treated as independent studies; regional clustering is not modelled.
