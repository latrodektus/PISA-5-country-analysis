## ---------------------------------------------------------------------------
## 03_models_mcs.R  --  harmonised Phase-2 models for the UK (MCS), Case 2
##
## Mirrors the LSAY Case-1 design (publication_addendum .../51 + 53) but with the
## MCS survey design: Taylor-linearisation via survey::svyglm
##   design: strata = country x pttype2,  PSU = sptn00,  weight = fovwt2 (whole-UK)
##
## Outcome (spine): stem_aspiration_soc  (narrow STEM from SOC2010, health separate;
##   built by 02 with SOC211_AS_STEM toggle).
## Tech: PRIMARY = self-report bands (full sample); ROBUSTNESS = time-use diary
##   (gold standard, ~3.4k with valid aspiration). total digital time = diary null control.
##
## Outputs (outputs/tables/, names parallel to the LSAY p2_* tables):
##   mcs_full_model.csv, mcs_techtype_gender_interactions.csv,
##   mcs_sex_stratified.csv, mcs_diary_robustness.csv, mcs_fdr.csv,
##   mcs_aspiration_rate_by_sex.csv  + outputs/reports/03_models_mcs.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("survey", quietly = TRUE)) stop("install.packages('survey')")
library(survey)
options(survey.lonely.psu = "adjust")

d <- readRDS(file.path(PROC_DIR, "mcs_analysis.rds"))
d$strata <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]
des <- svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk, data = d, nest = TRUE)

## ---- helpers ---------------------------------------------------------------
svy_or <- function(fit, keep = NULL) {
  s <- summary(fit)$coefficients
  out <- data.frame(term = rownames(s), odds_ratio = exp(s[, 1]),
                    or_conf_low = exp(s[, 1] - 1.96 * s[, 2]),
                    or_conf_high = exp(s[, 1] + 1.96 * s[, 2]),
                    p_value = s[, 4], stringsAsFactors = FALSE)
  if (!is.null(keep)) out <- out[out$term %in% keep, ]
  rownames(out) <- NULL; out
}
fit_svy <- function(form, design = des)
  svyglm(form, design = design, family = quasibinomial(), na.action = na.omit)

COVARS <- "gender + escs_z + parent_nssec_z"
SR     <- c("gaming_sr_z", "social_sr_z", "tv_sr_z")            # self-report tech (primary)
DIARY  <- c("gaming_diary_z", "social_diary_z", "total_digital_z")

## ===========================================================================
## (1) Full harmonised model (self-report primary)
## ===========================================================================
full <- fit_svy(as.formula(paste("stem_aspiration_soc ~", COVARS, "+", paste(SR, collapse = " + "))))
full_tab <- svy_or(full); write_csv(full_tab, file.path(TAB_DIR, "mcs_full_model.csv"))

## ===========================================================================
## (2) Tech-type x gender interactions
## ===========================================================================
ixf <- fit_svy(as.formula(paste("stem_aspiration_soc ~", COVARS, "+", paste(SR, collapse = " + "),
                                "+ gender:gaming_sr_z + gender:social_sr_z")))
## svyglm codes the factor as genderMale automatically; capture interaction rows
ix_tab <- svy_or(ixf); ix_tab <- ix_tab[grepl(":", ix_tab$term), ]
write_csv(ix_tab, file.path(TAB_DIR, "mcs_techtype_gender_interactions.csv"))

## ===========================================================================
## (3) Sex-stratified (self-report)
## ===========================================================================
strat <- list()
for (g in c("Female", "Male")) {
  sub <- subset(des, gender == g)
  f <- tryCatch(fit_svy(as.formula(paste("stem_aspiration_soc ~ escs_z + parent_nssec_z +",
                                          paste(SR, collapse = " + "))), design = sub),
                error = function(e) NULL)
  if (!is.null(f)) { t <- svy_or(f, keep = SR); t$stratum <- g; strat[[g]] <- t }
}
if (length(strat)) write_csv(do.call(rbind, strat), file.path(TAB_DIR, "mcs_sex_stratified.csv"))

## ===========================================================================
## (4) Diary robustness (gold-standard time-use; total digital = null control)
## ===========================================================================
dia <- tryCatch(fit_svy(as.formula(paste("stem_aspiration_soc ~", COVARS, "+",
                                          paste(DIARY, collapse = " + ")))), error = function(e) NULL)
if (!is.null(dia)) write_csv(svy_or(dia), file.path(TAB_DIR, "mcs_diary_robustness.csv"))

## ===========================================================================
## (5) FDR over the tech family (BH), parallel to LSAY script 53
## ===========================================================================
techterms <- intersect(c(SR, paste0("genderMale:", SR)), c(full_tab$term, ix_tab$term))
fam <- rbind(full_tab[full_tab$term %in% SR, ], ix_tab[ix_tab$term %in% paste0("genderMale:", SR), ])
fam$q_value_BH <- p.adjust(fam$p_value, method = "BH")
fam$survives_FDR05 <- fam$q_value_BH < 0.05
write_csv(fam[order(fam$p_value), c("term","odds_ratio","p_value","q_value_BH","survives_FDR05")],
          file.path(TAB_DIR, "mcs_fdr.csv"))

## ===========================================================================
## (6) Weighted STEM/health aspiration rate by sex (Flag-3 analogue)
## ===========================================================================
rate_tab <- tryCatch({
  st <- svyby(~stem_aspiration_soc, ~gender, des, svymean, na.rm = TRUE)
  he <- svyby(~health_aspiration_soc, ~gender, des, svymean, na.rm = TRUE)
  data.frame(gender = st$gender,
             stem_pct = round(100 * st$stem_aspiration_soc, 1),
             health_pct = round(100 * he$health_aspiration_soc, 1))
}, error = function(e) NULL)
if (!is.null(rate_tab)) write_csv(rate_tab, file.path(TAB_DIR, "mcs_aspiration_rate_by_sex.csv"))

## ===========================================================================
## (7) SOC-211 SENSITIVITY: refit full model + rate-by-sex on the excl-211 spine
## ===========================================================================
full_s <- NULL; rate_s <- NULL
if ("stem_aspiration_soc_excl211" %in% names(d)) {
  full_s <- tryCatch(fit_svy(as.formula(paste("stem_aspiration_soc_excl211 ~", COVARS, "+",
                     paste(SR, collapse = " + ")))), error = function(e) NULL)
  if (!is.null(full_s)) write_csv(svy_or(full_s), file.path(TAB_DIR, "mcs_full_model_excl211.csv"))
  rate_s <- tryCatch(svyby(~stem_aspiration_soc_excl211, ~gender, des, svymean, na.rm = TRUE),
                     error = function(e) NULL)
  if (!is.null(rate_s)) write_csv(
    data.frame(gender = rate_s$gender, stem_pct = round(100 * rate_s$stem_aspiration_soc_excl211, 1)),
    file.path(TAB_DIR, "mcs_aspiration_rate_by_sex_excl211.csv"))
} else progress("NOTE: stem_aspiration_soc_excl211 not in frame -- re-run 02 to enable the sensitivity.")

## ---- markdown summary -------------------------------------------------------
orc <- function(t, term) { r <- t[t$term == term, ]; if (!nrow(r)) return("—")
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio[1], r$or_conf_low[1], r$or_conf_high[1], r$p_value[1]) }
lines <- c("# Phase 2 — Case 2: United Kingdom (MCS), harmonised STEM-aspiration models",
  paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
  "Design: survey::svyglm — strata = country x pttype2, PSU = sptn00, weight = fovwt2.",
  "Outcome: stem_aspiration_soc (narrow SOC2010 STEM; health separate). Tech PRIMARY = self-report.",
  "",
  "## Aspiration rate by sex (compare Phase-1 PISA UK: F 5.4% / M 15.1%)")
if (!is.null(rate_tab)) for (i in seq_len(nrow(rate_tab)))
  lines <- c(lines, sprintf("- %s: STEM %.1f%% | health %.1f%%", rate_tab$gender[i], rate_tab$stem_pct[i], rate_tab$health_pct[i]))
lines <- c(lines, "",
  "## Full model (self-report primary)",
  paste0("- Male: ", orc(full_tab, "genderMale")),
  paste0("- Gaming (self-report): ", orc(full_tab, "gaming_sr_z")),
  paste0("- Social media (self-report): ", orc(full_tab, "social_sr_z")),
  paste0("- TV/screen: ", orc(full_tab, "tv_sr_z")),
  "",
  "## Diary robustness (gold standard; total digital = null control)",
  if (!is.null(dia)) paste0("- Gaming (diary): ", orc(svy_or(dia), "gaming_diary_z")) else "- (diary model unavailable)",
  if (!is.null(dia)) paste0("- Social media (diary): ", orc(svy_or(dia), "social_diary_z")) else "",
  if (!is.null(dia)) paste0("- Total digital time (null control): ", orc(svy_or(dia), "total_digital_z")) else "",
  "",
  "## FDR (tech family): see mcs_fdr.csv ; interactions: mcs_techtype_gender_interactions.csv",
  "",
  "## SOC-211 sensitivity (excl. 211; conservative STEM definition)")
if (!is.null(rate_s))
  for (i in seq_len(nrow(rate_s)))
    lines <- c(lines, sprintf("- %s: STEM(excl211) %.1f%%", rate_s$gender[i], 100*rate_s$stem_aspiration_soc_excl211[i]))
if (!is.null(full_s)) { st <- svy_or(full_s)
  lines <- c(lines,
    paste0("- Male: ", orc(st, "genderMale")),
    paste0("- Gaming (self-report): ", orc(st, "gaming_sr_z")),
    paste0("- Social media (self-report): ", orc(st, "social_sr_z"))) }
writeLines(lines, file.path(REP_DIR, "03_models_mcs.md"), useBytes = TRUE)
progress("models complete: %d outputs in %s", 6, TAB_DIR)
