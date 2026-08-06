## ---------------------------------------------------------------------------
## 13_usa.R  --  HSLS:09 (USA) subgroup model (design-correct BRR) + extract
## Outcome: stem_aspiration (narrow core STEM). Lever: gaming_z with full
## gaming x gender interaction + main-effects variant; social_z. Subgroup: low SES
## (bottom tertile of X1SES). USA also carries a no-STEM-family flag (parent occ).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

p <- file.path("..", "USA", "processed_data", "usa_analysis.rds")
if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)

d$gender   <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d$low_ses  <- low_flag(d$escs_z)                        # bottom tertile of X1SES
d <- d[!is.na(d$weight_us) & d$weight_us > 0, ]

suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")
REPS <- paste0("W1STUDENT", sprintf("%03d", 1:200)); REPS <- intersect(REPS, names(d))
des <- svrepdesign(weights = ~weight_us, repweights = d[, REPS], type = "BRR",
                   combined.weights = TRUE, data = d)

fit <- function(form) tryCatch(svyglm(as.formula(form), design = subset(des, low_ses == 1),
                                      family = quasibinomial()), error = function(e) NULL)
f1  <- fit("stem_aspiration ~ gaming_z * gender + social_z")
if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, "usa_lowses_coefs.csv"))
f1m <- fit("stem_aspiration ~ gaming_z + gender + social_z")
if (!is.null(f1m)) write_csv(tidy_svy(f1m), file.path(TAB_DIR, "usa_lowses_main_coefs.csv"))

ex <- data.frame(country = "USA", id = d$STU_ID, w = num(d$weight_us),
                 gender = as.character(d$gender), gaming_z = d$gaming_z, social_z = d$social_z,
                 low_ses = d$low_ses, no_stem_family = d$no_stem_family,
                 stem_aspiration = d$stem_aspiration, stringsAsFactors = FALSE)
saveRDS(ex[, HARMON_COLS], file.path(DATA_DIR, "harmonised_usa.rds"))

progress("USA: low-SES n=%d", sum(d$low_ses == 1 & !is.na(d$stem_aspiration), na.rm = TRUE))
