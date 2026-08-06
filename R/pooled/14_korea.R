## ---------------------------------------------------------------------------
## 14_korea.R  --  KELS 2013 (Korea) subgroup model (school-clustered) + extract
## Outcome: stem_aspiration (narrow STEM from free-text occupation lookup).
## Lever: gaming_z with full gaming x gender interaction + main-effects variant;
## social_z. Subgroup: low SES (bottom tertile of household income). No sampling
## weight in KELS -> school-clustered design; no-STEM-family not available (NA).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

p <- file.path("..", "KELS", "processed_data", "kels_analysis.rds")
if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)

d$gender   <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d$low_ses  <- low_flag(d$escs_z)                       # bottom tertile of household income
d <- d[!is.na(d$school), ]

suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")
des <- svydesign(ids = ~school, weights = ~1, data = d)

fit <- function(form) tryCatch(svyglm(as.formula(form), design = subset(des, low_ses == 1),
                                      family = quasibinomial()), error = function(e) NULL)
f1  <- fit("stem_aspiration ~ gaming_z * gender + social_z")
if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, "korea_lowses_coefs.csv"))
f1m <- fit("stem_aspiration ~ gaming_z + gender + social_z")
if (!is.null(f1m)) write_csv(tidy_svy(f1m), file.path(TAB_DIR, "korea_lowses_main_coefs.csv"))

ex <- data.frame(country = "Korea", id = d$L2SID, w = 1,
                 gender = as.character(d$gender), gaming_z = d$gaming_z, social_z = d$social_z,
                 low_ses = d$low_ses, no_stem_family = NA_integer_,
                 stem_aspiration = d$stem_aspiration, stringsAsFactors = FALSE)
saveRDS(ex[, HARMON_COLS], file.path(DATA_DIR, "harmonised_korea.rds"))

progress("Korea: low-SES n=%d", sum(d$low_ses == 1 & !is.na(d$stem_aspiration), na.rm = TRUE))
