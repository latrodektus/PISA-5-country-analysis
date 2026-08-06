# Full-Sample Harmonised Models + Fixed/Random-Effects Meta (k per row; 5 countries when KELS present)

Generated: 2026-08-06

Per-country full-sample models use each country's own design (BRR-Fay AUS; svyglm UK/DE;
BRR USA) with the harmonised single gaming_z and social_z. Interaction model:
`stem_aspiration ~ gaming_z * gender + social_z * gender`. Main-effects model: `stem_aspiration ~ gaming_z + gender + social_z`.

### Full sample, main effects

- gaming_z (k=5): FE OR 1.18 [1.14, 1.23], p=3.46e-17 | RE OR 1.18 [1.07, 1.30], p=0.00107 | Q=24.52 (p=6.3e-05), I2=84%, tau=0.103
- social_z (k=5): FE OR 0.88 [0.85, 0.91], p=4.7e-14 | RE OR 0.84 [0.76, 0.94], p=0.00163 | Q=37.97 (p=1.1e-07), I2=89%, tau=0.114
- genderMale (k=5): FE OR 2.40 [2.22, 2.61], p=8.85e-100 | RE OR 2.58 [1.82, 3.64], p=7.87e-08 | Q=63.92 (p=4.3e-13), I2=94%, tau=0.379

### Full sample, interaction model (the powered gender-moderation test)

- gaming_z (k=5): FE OR 1.13 [1.04, 1.23], p=0.00443 | RE OR 1.13 [1.04, 1.23], p=0.00443 | Q=2.22 (p=0.69), I2=0%, tau=0.000
- social_z (k=5): FE OR 0.90 [0.85, 0.95], p=0.000182 | RE OR 0.83 [0.72, 0.96], p=0.0141 | Q=22.24 (p=0.00018), I2=82%, tau=0.148
- genderMale (k=5): FE OR 2.39 [2.20, 2.60], p=2.79e-90 | RE OR 2.60 [1.82, 3.71], p=1.7e-07 | Q=63.75 (p=4.7e-13), I2=94%, tau=0.392
- gaming_z:genderMale (k=5): FE OR 1.05 [0.96, 1.16], p=0.282 | RE OR 1.05 [0.96, 1.16], p=0.282 | Q=3.64 (p=0.46), I2=0%, tau=0.000

### Low-SES, main effects (re-pooled with RE)

- gaming_z (k=5): FE OR 1.21 [1.13, 1.30], p=2.23e-07 | RE OR 1.22 [1.08, 1.38], p=0.0015 | Q=10.29 (p=0.036), I2=61%, tau=0.108
- social_z (k=5): FE OR 0.93 [0.87, 0.99], p=0.0315 | RE OR 0.93 [0.87, 0.99], p=0.0315 | Q=3.33 (p=0.5), I2=0%, tau=0.000
- genderMale (k=5): FE OR 2.55 [2.18, 2.98], p=6.08e-32 | RE OR 2.81 [1.81, 4.35], p=3.74e-06 | Q=26.72 (p=2.3e-05), I2=85%, tau=0.452

### Low-SES, interaction model (re-pooled with RE)

- gaming_z (k=5): FE OR 1.11 [0.95, 1.30], p=0.175 | RE OR 1.11 [0.95, 1.30], p=0.175 | Q=3.99 (p=0.41), I2=0%, tau=0.000
- social_z (k=5): FE OR 0.93 [0.87, 0.99], p=0.0292 | RE OR 0.93 [0.87, 0.99], p=0.0292 | Q=3.10 (p=0.54), I2=0%, tau=0.000
- genderMale (k=5): FE OR 2.57 [2.18, 3.02], p=8.47e-30 | RE OR 2.82 [1.81, 4.40], p=4.8e-06 | Q=26.39 (p=2.6e-05), I2=85%, tau=0.460
- gaming_z:genderMale (k=5): FE OR 1.13 [0.96, 1.33], p=0.132 | RE OR 1.13 [0.96, 1.33], p=0.132 | Q=3.70 (p=0.45), I2=0%, tau=0.000

Read: where I2 is small and tau ~ 0, FE and RE agree and either can be quoted;
where I2 is material, quote the RE estimate and report Q/I2/tau. The full-sample
gaming_z:genderMale RE row is the manuscript's powered test of gender moderation.
