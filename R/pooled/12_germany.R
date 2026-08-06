## ---------------------------------------------------------------------------
## 12_germany.R  --  NEPS (Germany) subgroup model (design-correct svyglm) + extract
## Outcome: stem_aspiration (narrow ISCO 21/25/31/35). Lever: gaming_z with full
## gaming x gender interaction + a main-effects-only variant; social_z (2010 proxy).
## Subgroup: low SES (pooled axis), bottom tertile of parental HISEI.
## Germany DOES carry a no-STEM-family flag (parent ISCO), kept for completeness.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

p <- file.path(NEPS_PROC, "neps_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)

d$gender   <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z)
d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d$low_ses  <- low_flag(d$hisei_z)                      # bottom tertile of parental HISEI
d <- d[!is.na(d$weight_de) & d$weight_de > 0 & !is.na(d$ID_i) & !is.na(d$stratum_exp), ]

suppressMessages(library(survey))
des <- svydesign(ids = ~ID_i, strata = ~stratum_exp, weights = ~weight_de, data = d, nest = TRUE)

fit <- function(form) tryCatch(svyglm(as.formula(form), design = subset(des, low_ses == 1),
                                      family = quasibinomial()), error = function(e) NULL)
f1  <- fit("stem_aspiration ~ gaming_z * gender + social_z")          # interaction
if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, "germany_lowses_coefs.csv"))
f1m <- fit("stem_aspiration ~ gaming_z + gender + social_z")          # main-effects only
if (!is.null(f1m)) write_csv(tidy_svy(f1m), file.path(TAB_DIR, "germany_lowses_main_coefs.csv"))

ex <- data.frame(country = "Germany", id = d$ID_t, w = num(d$weight_de),
                 gender = as.character(d$gender), gaming_z = d$gaming_z, social_z = d$social_z,
                 low_ses = d$low_ses, no_stem_family = d$no_stem_family,
                 stem_aspiration = d$stem_aspiration, stringsAsFactors = FALSE)
saveRDS(ex[, HARMON_COLS], file.path(DATA_DIR, "harmonised_germany.rds"))

progress("Germany: low-SES n=%d", sum(d$low_ses == 1 & !is.na(d$stem_aspiration), na.rm = TRUE))
