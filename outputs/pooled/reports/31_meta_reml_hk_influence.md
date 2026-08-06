# Meta-analysis under small-k inference: REML, Hartung-Knapp, prediction intervals, influence

Generated: 2026-08-06

Script 30 pools with DerSimonian-Laird and normal intervals. With k = 5 and
high heterogeneity that understates uncertainty. Every term below is re-pooled
with REML tau-squared and Hartung-Knapp t intervals, with a PREDICTION interval
(where a new country's true effect would fall) and CIs on the heterogeneity.
BH-FDR is applied across the pooled terms within each family.

## fullsample_main

- gaming_z (k=5): RE-REML OR 1.180 | normal CI [1.061, 1.313] | **HK CI [1.012, 1.378]** p=0.0405 q=0.0405 | prediction [0.835, 1.669] | I2 86% [59, 98] | tau2 DL 0.0105 vs REML 0.0125
- social_z (k=5): RE-REML OR 0.843 | normal CI [0.758, 0.938] | **HK CI [0.725, 0.980]** p=0.0346 q=0.0405 | prediction [0.593, 1.198] | I2 90% [70, 99] | tau2 DL 0.0129 vs REML 0.0131
- genderMale (k=5): RE-REML OR 2.584 | normal CI [1.729, 3.863] | **HK CI [1.456, 4.587]** p=0.0101 q=0.0302 | prediction [0.661, 10.108] | I2 95% [87, 99] | tau2 DL 0.1438 vs REML 0.1986

## fullsample_int

- gaming_z (k=5): RE-REML OR 1.132 | normal CI [1.039, 1.234] | **HK CI [1.034, 1.239]** p=0.0188 q=0.0376 | prediction [1.034, 1.239] | I2 0% [0, 79] | tau2 DL 0.0000 vs REML 0.0000
- social_z (k=5): RE-REML OR 0.827 | normal CI [0.702, 0.974] | **HK CI [0.651, 1.051]** p=0.0926 q=0.123 | prediction [0.490, 1.396] | I2 85% [55, 99] | tau2 DL 0.0220 vs REML 0.0281
- genderMale (k=5): RE-REML OR 2.604 | normal CI [1.724, 3.935] | **HK CI [1.445, 4.693]** p=0.0107 q=0.0376 | prediction [0.643, 10.554] | I2 95% [87, 99] | tau2 DL 0.1540 vs REML 0.2090
- gaming_z:genderMale (k=5): RE-REML OR 1.054 | normal CI [0.958, 1.159] | **HK CI [0.926, 1.199]** p=0.323 q=0.323 | prediction [0.926, 1.199] | I2 0% [0, 88] | tau2 DL 0.0000 vs REML 0.0000

## lowses_main

- gaming_z (k=5): RE-REML OR 1.221 | normal CI [1.079, 1.382] | **HK CI [1.021, 1.461]** p=0.0363 q=0.0544 | prediction [0.861, 1.733] | I2 61% [0, 96] | tau2 DL 0.0116 vs REML 0.0117
- social_z (k=5): RE-REML OR 0.928 | normal CI [0.867, 0.993] | **HK CI [0.849, 1.013]** p=0.0778 q=0.0778 | prediction [0.849, 1.013] | I2 0% [0, 86] | tau2 DL 0.0000 vs REML 0.0000
- genderMale (k=5): RE-REML OR 2.823 | normal CI [1.741, 4.576] | **HK CI [1.410, 5.653]** p=0.0143 q=0.0428 | prediction [0.586, 13.594] | I2 88% [63, 99] | tau2 DL 0.2040 vs REML 0.2579

## lowses_int

- gaming_z (k=5): RE-REML OR 1.113 | normal CI [0.954, 1.298] | **HK CI [0.895, 1.384]** p=0.246 q=0.246 | prediction [0.895, 1.384] | I2 0% [0, 90] | tau2 DL 0.0000 vs REML 0.0000
- social_z (k=5): RE-REML OR 0.927 | normal CI [0.865, 0.992] | **HK CI [0.851, 1.009]** p=0.0685 q=0.137 | prediction [0.851, 1.009] | I2 0% [0, 86] | tau2 DL 0.0000 vs REML 0.0000
- genderMale (k=5): RE-REML OR 2.831 | normal CI [1.740, 4.607] | **HK CI [1.402, 5.719]** p=0.0147 q=0.0589 | prediction [0.579, 13.852] | I2 87% [63, 99] | tau2 DL 0.2115 vs REML 0.2629
- gaming_z:genderMale (k=5): RE-REML OR 1.125 | normal CI [0.945, 1.340] | **HK CI [0.899, 1.409]** p=0.219 q=0.246 | prediction [0.847, 1.494] | I2 9% [0, 87] | tau2 DL 0.0000 vs REML 0.0039

## Leave-one-country-out (headline terms)

- [fullsample_main] gaming_z without au (k=4): OR 1.160 [0.931, 1.446], I2 86% (OR shift -0.021, I2 shift +0 pts)
- [fullsample_main] gaming_z without germany (k=4): OR 1.209 [0.981, 1.490], I2 87% (OR shift +0.028, I2 shift +1 pts)
- [fullsample_main] gaming_z without korea (k=4): OR 1.201 [0.967, 1.492], I2 89% (OR shift +0.021, I2 shift +3 pts)
- [fullsample_main] gaming_z without uk (k=4): OR 1.133 [0.999, 1.285], I2 73% (OR shift -0.048, I2 shift -13 pts)
- [fullsample_main] gaming_z without usa (k=4): OR 1.208 [0.980, 1.491], I2 87% (OR shift +0.028, I2 shift +1 pts)
- [fullsample_main] social_z without au (k=4): OR 0.812 [0.688, 0.959], I2 83% (OR shift -0.031, I2 shift -7 pts)
- [fullsample_main] social_z without germany (k=4): OR 0.846 [0.678, 1.057], I2 92% (OR shift +0.003, I2 shift +2 pts)
- [fullsample_main] social_z without korea (k=4): OR 0.860 [0.702, 1.053], I2 92% (OR shift +0.017, I2 shift +2 pts)
- [fullsample_main] social_z without uk (k=4): OR 0.875 [0.742, 1.032], I2 86% (OR shift +0.032, I2 shift -3 pts)
- [fullsample_main] social_z without usa (k=4): OR 0.822 [0.672, 1.006], I2 90% (OR shift -0.021, I2 shift +0 pts)
- [fullsample_main] genderMale without au (k=4): OR 2.588 [1.102, 6.078], I2 95% (OR shift +0.004, I2 shift +0 pts)
- [fullsample_main] genderMale without germany (k=4): OR 2.782 [1.256, 6.162], I2 96% (OR shift +0.197, I2 shift +1 pts)
- [fullsample_main] genderMale without korea (k=4): OR 2.176 [1.385, 3.417], I2 89% (OR shift -0.409, I2 shift -6 pts)
- [fullsample_main] genderMale without uk (k=4): OR 2.516 [1.085, 5.833], I2 97% (OR shift -0.069, I2 shift +1 pts)
- [fullsample_main] genderMale without usa (k=4): OR 2.940 [1.514, 5.710], I2 94% (OR shift +0.356, I2 shift -2 pts)
- [fullsample_int] gaming_z:genderMale without au (k=4): OR 1.026 [0.855, 1.230], I2 0% (OR shift -0.028, I2 shift +0 pts)
- [fullsample_int] gaming_z:genderMale without germany (k=4): OR 1.094 [0.982, 1.219], I2 0% (OR shift +0.041, I2 shift +0 pts)
- [fullsample_int] gaming_z:genderMale without korea (k=4): OR 1.065 [0.897, 1.264], I2 0% (OR shift +0.011, I2 shift +0 pts)
- [fullsample_int] gaming_z:genderMale without uk (k=4): OR 1.038 [0.885, 1.217], I2 0% (OR shift -0.016, I2 shift +0 pts)
- [fullsample_int] gaming_z:genderMale without usa (k=4): OR 1.041 [0.850, 1.274], I2 20% (OR shift -0.013, I2 shift +20 pts)

## Bounds on gaming x gender moderation

- Pooled interaction OR 1.054, HK 95% CI [0.926, 1.199] (male vs female slope).
- The point estimate sits ABOVE 1, i.e. boys' slope is marginally the larger; the equity argument requires the opposite.
- Largest female advantage still consistent with the data: girls' gaming slope at most 8% larger than boys'.
- Largest male advantage still consistent with the data: 20%.

Report these bounds directly. Do NOT describe this as a well-powered null:
with k = 5 the interval is wide enough to admit modest moderation in either
direction. Whether the permitted female advantage is large enough to matter
is answered by script 41 (required-slope), which anchors the question to the
lever claim rather than to an arbitrary equivalence bound.

## How to read this
- Quote the HK interval, not the normal one, wherever k = 5.
- Where the prediction interval crosses 1, a new country's true effect could
  plausibly point the other way: report the pooled mean as descriptive of these
  five studies rather than as a global average.
- Large I2 shifts in the leave-one-out table identify the country carrying the
  heterogeneity; large OR shifts identify the country carrying the result.
