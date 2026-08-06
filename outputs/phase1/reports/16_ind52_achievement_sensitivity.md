# Does achievement explain the digital-use associations?

Generated: 2026-08-06

Script 14's models adjust for sex and ESCS. Here academic achievement is added,
with the ten plausible values combined by Rubin's rules (imputation variance from
the ten PV estimates; sampling variance from 80 BRR-Fay replicates on PV1).

## Adjusted for science achievement

- [interaction] gaming_z (k=51): OR 1.058, HK [1.016, 1.100], p=0.00676, q=0.00812 | prediction [0.889, 1.258] | I2=39%
- [interaction] sexMale (k=51): OR 2.386, HK [2.219, 2.565], p=3.43e-29, q=4.11e-28 | prediction [1.504, 3.783] | I2=81%
- [interaction] social_z (k=51): OR 0.860, HK [0.827, 0.894], p=3.54e-10, q=7.72e-10 | prediction [0.724, 1.022] | I2=38%
- [interaction] escs (k=51): OR 1.118, HK [1.084, 1.153], p=1.88e-09, q=3.29e-09 | prediction [0.926, 1.350] | I2=74%
- [interaction] sci_z (k=51): OR 1.563, HK [1.499, 1.631], p=1.12e-26, q=3.84e-26 | prediction [1.179, 2.073] | I2=86%
- [interaction] gaming_z:sexMale (k=51): OR 1.040, HK [0.985, 1.099], p=0.15, q=0.15 | prediction [0.817, 1.326] | I2=43%
- [interaction] sexMale:social_z (k=51): OR 0.940, HK [0.896, 0.987], p=0.0133, q=0.0145 | prediction [0.792, 1.116] | I2=27%
- [main] gaming_z (k=51): OR 1.090, HK [1.061, 1.120], p=5.19e-08, q=7.78e-08 | prediction [0.965, 1.231] | I2=46%
- [main] social_z (k=51): OR 0.821, HK [0.799, 0.843], p=8.07e-20, q=2.15e-19 | prediction [0.708, 0.952] | I2=58%
- [main] sexMale (k=51): OR 2.390, HK [2.230, 2.562], p=4.46e-30, q=1.07e-28 | prediction [1.538, 3.715] | I2=81%
- [main] escs (k=51): OR 1.118, HK [1.084, 1.152], p=1.92e-09, q=3.29e-09 | prediction [0.926, 1.350] | I2=74%
- [main] sci_z (k=51): OR 1.564, HK [1.499, 1.632], p=1.4e-26, q=4.19e-26 | prediction [1.177, 2.078] | I2=86%

## Adjusted for maths achievement

- [interaction] gaming_z (k=51): OR 1.065, HK [1.024, 1.109], p=0.0024, q=0.00303 | prediction [0.897, 1.265] | I2=38%
- [interaction] sexMale (k=51): OR 2.255, HK [2.096, 2.427], p=1.22e-27, q=6.41e-27 | prediction [1.412, 3.603] | I2=82%
- [interaction] social_z (k=51): OR 0.861, HK [0.828, 0.896], p=7.59e-10, q=1.52e-09 | prediction [0.719, 1.032] | I2=40%
- [interaction] escs (k=51): OR 1.093, HK [1.060, 1.126], p=2.93e-07, q=3.95e-07 | prediction [0.908, 1.315] | I2=74%
- [interaction] sci_z (k=51): OR 1.600, HK [1.534, 1.670], p=1.38e-27, q=6.41e-27 | prediction [1.205, 2.126] | I2=86%
- [interaction] gaming_z:sexMale (k=51): OR 1.046, HK [0.991, 1.105], p=0.103, q=0.108 | prediction [0.822, 1.331] | I2=42%
- [interaction] sexMale:social_z (k=51): OR 0.937, HK [0.893, 0.983], p=0.00874, q=0.00999 | prediction [0.795, 1.104] | I2=26%
- [main] gaming_z (k=51): OR 1.103, HK [1.072, 1.134], p=5.02e-09, q=8.03e-09 | prediction [0.970, 1.253] | I2=48%
- [main] social_z (k=51): OR 0.820, HK [0.797, 0.843], p=2.83e-19, q=6.78e-19 | prediction [0.702, 0.958] | I2=60%
- [main] sexMale (k=51): OR 2.258, HK [2.105, 2.422], p=1.55e-28, q=1.24e-27 | prediction [1.444, 3.533] | I2=81%
- [main] escs (k=51): OR 1.093, HK [1.060, 1.126], p=2.97e-07, q=3.95e-07 | prediction [0.908, 1.315] | I2=74%
- [main] sci_z (k=51): OR 1.601, HK [1.534, 1.671], p=1.6e-27, q=6.41e-27 | prediction [1.203, 2.130] | I2=86%

## Adjusted vs unadjusted (the comparison that matters)

- [maths/interaction] gaming_z: unadjusted 1.003 [0.961, 1.046] -> adjusted 1.065 [1.024, 1.109]  (log-OR shift +0.061)
- [maths/interaction] gaming_z:sexMale: unadjusted 1.099 [1.039, 1.162] -> adjusted 1.046 [0.991, 1.105]  (log-OR shift -0.049, -52%)
- [maths/interaction] sexMale: unadjusted 2.352 [2.186, 2.531] -> adjusted 2.255 [2.096, 2.427]  (log-OR shift -0.042, -5%)
- [maths/interaction] social_z: unadjusted 0.818 [0.785, 0.853] -> adjusted 0.861 [0.828, 0.896]  (log-OR shift +0.051, -26%)
- [maths/main] gaming_z: unadjusted 1.069 [1.038, 1.101] -> adjusted 1.103 [1.072, 1.134]  (log-OR shift +0.031, +46%)
- [maths/main] sexMale: unadjusted 2.359 [2.202, 2.527] -> adjusted 2.258 [2.105, 2.422]  (log-OR shift -0.043, -5%)
- [maths/main] social_z: unadjusted 0.754 [0.729, 0.780] -> adjusted 0.820 [0.797, 0.843]  (log-OR shift +0.083, -30%)
- [science/interaction] gaming_z: unadjusted 1.003 [0.961, 1.046] -> adjusted 1.058 [1.016, 1.100]  (log-OR shift +0.053)
- [science/interaction] gaming_z:sexMale: unadjusted 1.099 [1.039, 1.162] -> adjusted 1.040 [0.985, 1.099]  (log-OR shift -0.055, -58%)
- [science/interaction] sexMale: unadjusted 2.352 [2.186, 2.531] -> adjusted 2.386 [2.219, 2.565]  (log-OR shift +0.014, +2%)
- [science/interaction] social_z: unadjusted 0.818 [0.785, 0.853] -> adjusted 0.860 [0.827, 0.894]  (log-OR shift +0.050, -25%)
- [science/main] gaming_z: unadjusted 1.069 [1.038, 1.101] -> adjusted 1.090 [1.061, 1.120]  (log-OR shift +0.019, +29%)
- [science/main] sexMale: unadjusted 2.359 [2.202, 2.527] -> adjusted 2.390 [2.230, 2.562]  (log-OR shift +0.013, +2%)
- [science/main] social_z: unadjusted 0.754 [0.729, 0.780] -> adjusted 0.821 [0.799, 0.843]  (log-OR shift +0.085, -30%)

## How to read this
- Substantial attenuation of gaming or social media means achievement was doing
  the work and the association should be reported as achievement-confounded.
- Little movement means achievement is not the explanation, which is the claim
  the paper needs in order to keep its digital-use results.
- Achievement is measured contemporaneously, so this adjustment may also remove
  genuine mediation. It bounds the confounding rather than resolving the causal
  ordering, and should be described that way.
