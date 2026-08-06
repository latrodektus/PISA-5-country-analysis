## ---------------------------------------------------------------------------
## 04_diary_selection.R -- who completes the time-use diary?
##
## The manuscript's affinity-vs-dose contrast (self-reported gaming predicts
## aspiration; diary minutes do not) rests on the ~3.4k diary subsample. If
## diary completion is related to the focal predictors, the dose null could
## partly reflect who completes diaries rather than what dose does. This
## script models DIARY COMPLETION from the focal predictors under the full
## MCS design, and re-fits the self-report aspiration model inside the diary
## subsample so affinity and dose are compared on identical students.
##
## Run from MCS/ (the folder containing R/00_setup.R).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")

d <- readRDS(file.path(PROC_DIR, "mcs_analysis.rds"))
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$strata <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]

## Diary completion = has any valid diary tech measure.
d$has_diary <- as.numeric(is.finite(as.numeric(d$gaming_diary_z)) |
                          is.finite(as.numeric(d$social_diary_z)) |
                          is.finite(as.numeric(d$total_digital_z)))
message(sprintf("[04] diary completion: %d of %d (%.1f%%)",
                sum(d$has_diary), nrow(d), 100 * mean(d$has_diary)))

des <- svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk, data = d, nest = TRUE)

tidy_or <- function(fit, label) {
  s <- summary(fit)$coefficients
  data.frame(model = label, term = rownames(s), estimate = s[, 1], std_error = s[, 2],
             p_value = s[, 4], odds_ratio = exp(s[, 1]),
             or_conf_low = exp(s[, 1] - 1.96 * s[, 2]),
             or_conf_high = exp(s[, 1] + 1.96 * s[, 2]),
             n_model = length(fit$y), stringsAsFactors = FALSE, row.names = NULL)
}

## (1) Selection model: diary completion ~ focal predictors.
f_sel <- tryCatch(
  svyglm(has_diary ~ gaming_sr_z + social_sr_z + tv_sr_z + gender + escs_z + parent_nssec_z,
         design = des, family = quasibinomial()),
  error = function(e) { message("[04] selection fit failed: ", conditionMessage(e)); NULL })

## (2) Self-report aspiration model INSIDE the diary subsample (same students
##     as the dose model), so affinity vs dose is a like-for-like comparison.
f_sr_diary <- tryCatch(
  svyglm(stem_aspiration_soc ~ gaming_sr_z + social_sr_z + tv_sr_z + gender + escs_z + parent_nssec_z,
         design = subset(des, has_diary == 1), family = quasibinomial()),
  error = function(e) { message("[04] within-diary fit failed: ", conditionMessage(e)); NULL })

out <- rbind(
  if (!is.null(f_sel)) tidy_or(f_sel, "diary_completion_selection"),
  if (!is.null(f_sr_diary)) tidy_or(f_sr_diary, "selfreport_aspiration_within_diary_subsample"))
write_csv(out, file.path(TAB_DIR, "mcs_diary_selection_and_within_subsample.csv"))

## Markdown summary.
orc <- function(t, m, tm) {
  r <- t[t$model == m & t$term == tm, ]
  if (!nrow(r)) return("(na)")
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio, r$or_conf_low, r$or_conf_high, r$p_value)
}
lines <- c("# MCS Diary Selection Check", "",
           paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           sprintf("Diary completion: %d of %d cohort members (%.1f%%).",
                   sum(d$has_diary), nrow(d), 100 * mean(d$has_diary)), "",
           "## (1) Who completes the diary (full design):", "",
           paste0("- gaming (self-report): ", orc(out, "diary_completion_selection", "gaming_sr_z")),
           paste0("- social media (self-report): ", orc(out, "diary_completion_selection", "social_sr_z")),
           paste0("- male: ", orc(out, "diary_completion_selection", "genderMale")),
           paste0("- SES: ", orc(out, "diary_completion_selection", "escs_z")), "",
           "## (2) Self-report gaming -> aspiration WITHIN the diary subsample:", "",
           paste0("- gaming (self-report): ", orc(out, "selfreport_aspiration_within_diary_subsample", "gaming_sr_z")),
           paste0("- social media (self-report): ", orc(out, "selfreport_aspiration_within_diary_subsample", "social_sr_z")), "",
           "Read: if self-reported gaming still predicts aspiration among the SAME students",
           "whose diary minutes do not, the affinity-vs-dose dissociation is not a subsample",
           "artefact. If gaming predicts diary completion, report the selection in limitations.")
dir.create(file.path(dirname(TAB_DIR), "reports"), showWarnings = FALSE, recursive = TRUE)
writeLines(lines, file.path(dirname(TAB_DIR), "reports", "04_diary_selection.md"), useBytes = TRUE)
message("[04] Done.")
