# Pooled STEM levers — low-SES subgroup (Australia + Germany + Korea + UK + USA)
Generated: 2026-08-06

Countries pooled: Australia, Germany, Korea, UK, USA. Low-SES pooled n = 16284.

## Two-stage meta (PRIMARY; design-correct per country, then combined)
- Gaming (z): OR 1.11 [0.95, 1.30], p=0.175
- Gaming x Male (interaction): OR 1.13 [0.96, 1.33], p=0.132
- Male: OR 2.57 [2.18, 3.02], p=8.47e-30
- Social media (z): OR 0.93 [0.87, 0.99], p=0.0292

## Two-stage meta — MAIN-EFFECTS ONLY (interaction dropped; more power for the lever)
- Gaming (z): OR 1.21 [1.13, 1.30], p=2.23e-07
- Social media (z): OR 0.93 [0.87, 0.99], p=0.0315
- Male: OR 2.55 [2.18, 2.98], p=6.08e-32

## Design-light IPD (SECONDARY; stacked, country fixed effect)
- Gaming (z): OR 1.15 [0.98, 1.34], p=0.0811
- Gaming x Male: OR 1.08 [0.91, 1.28], p=0.393
- Social media (z): OR 0.92 [0.86, 0.99], p=0.0213
- Gaming (z), main-effects model: OR 1.22 [1.14, 1.31], p=2.34e-08

Per-country (design-correct) tables: au_lowses_coefs.csv, uk_lowses_coefs.csv,
and the AUS-only no-STEM-family refinement: au_lowses_nostemfam_coefs.csv.

NOTE: exploratory, low power; the gaming x gender interaction is included by request and
can be dropped (drop the '* gender' term) for a main-effects-only lever model.
