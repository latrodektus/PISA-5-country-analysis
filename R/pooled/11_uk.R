## ---------------------------------------------------------------------------
## 11_uk.R  --  MCS subgroup model (design-correct svyglm) + harmonised extract
## Outcome: stem_aspiration_soc.  Lever: gaming_sr_z (self-report = affinity) with
## full gaming x gender interaction; social_sr_z. Subgroup: low SES (pooled axis).
## No-STEM-family is NOT available in MCS (no parent occupation field) -> set NA.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

p <- file.path(MCS_PROC, "mcs_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)

d$gender   <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_sr_z)
d$social_z <- num(d$social_sr_z)
d$stem_aspiration <- num(d$stem_aspiration_soc)
d$low_ses  <- low_flag(d$escs_z)                       # escs_z = z of income quintile
d$no_stem_family <- NA_integer_                        # not measurable in MCS EUL
d$strata   <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]

des <- svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk, data = d, nest = TRUE)
f1 <- tryCatch(svyglm(stem_aspiration ~ gaming_z * gender + social_z,
                      design = subset(des, low_ses == 1), family = quasibinomial()),
               error = function(e) { progress("UK fit failed: %s", conditionMessage(e)); NULL })
if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, "uk_lowses_coefs.csv"))

## main-effects-only (interaction dropped) -- more power for the gaming lever
f1m <- tryCatch(svyglm(stem_aspiration ~ gaming_z + gender + social_z,
                       design = subset(des, low_ses == 1), family = quasibinomial()),
                error = function(e) NULL)
if (!is.null(f1m)) write_csv(tidy_svy(f1m), file.path(TAB_DIR, "uk_lowses_main_coefs.csv"))

ex <- data.frame(country = "UK", id = d$MCSID, w = num(d$weight_uk),
                 gender = as.character(d$gender), gaming_z = d$gaming_z, social_z = d$social_z,
                 low_ses = d$low_ses, no_stem_family = d$no_stem_family,
                 stem_aspiration = d$stem_aspiration, stringsAsFactors = FALSE)
saveRDS(ex[, HARMON_COLS], file.path(DATA_DIR, "harmonised_uk.rds"))

progress("UK: low-SES n=%d", sum(d$low_ses == 1 & !is.na(d$stem_aspiration), na.rm = TRUE))
