## ---------------------------------------------------------------------------
## 03_models_neps.R  --  harmonised Phase-2 models for Germany (NEPS), Case 3
##
## Mirrors the LSAY/MCS Case design with the NEPS survey design (Taylor
## linearisation via survey::svyglm):
##   design: PSU = ID_i (institution/school), strata = stratum_exp (school type),
##           weight = w_t1 (wave-1 cross-sectional).  [NEPS bootstrap replicate
##           weights in SC4_RepWeights are the alternative variance route.]
##
## Outcome (spine): stem_aspiration (narrow ISCO 21/25/31/35; health separate).
## Tech: gaming_z (well measured) + social_z (2010-era internet/ICT PROXY).
##
## Outputs (outputs/tables/, names parallel to MCS):
##   neps_full_model.csv, neps_techtype_gender_interactions.csv,
##   neps_sex_stratified.csv, neps_fdr.csv, neps_aspiration_rate_by_sex.csv
##   + outputs/reports/03_models_neps.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("survey", quietly = TRUE)) stop("install.packages('survey')")
library(survey)
options(survey.lonely.psu = "adjust")

d <- readRDS(file.path(PROC_DIR, "neps_analysis.rds"))
d <- d[!is.na(d$weight_de) & d$weight_de > 0 & !is.na(d$ID_i) & !is.na(d$stratum_exp), ]
des <- svydesign(ids = ~ID_i, strata = ~stratum_exp, weights = ~weight_de, data = d, nest = TRUE)

svy_or <- function(fit, keep = NULL) {
  s <- summary(fit)$coefficients
  out <- data.frame(term = rownames(s), odds_ratio = exp(s[, 1]),
                    or_conf_low = exp(s[, 1] - 1.96 * s[, 2]), or_conf_high = exp(s[, 1] + 1.96 * s[, 2]),
                    p_value = s[, 4], stringsAsFactors = FALSE)
  if (!is.null(keep)) out <- out[out$term %in% keep, ]
  rownames(out) <- NULL; out
}
fit_svy <- function(form, design = des)
  svyglm(form, design = design, family = quasibinomial(), na.action = na.omit)

COVARS <- "gender + hisei_z"
TECH   <- c("gaming_z", "social_z")

## (1) full model
full <- fit_svy(as.formula(paste("stem_aspiration ~", COVARS, "+", paste(TECH, collapse = " + "))))
full_tab <- svy_or(full); write_csv(full_tab, file.path(TAB_DIR, "neps_full_model.csv"))

## (2) tech-type x gender interactions
ixf <- fit_svy(as.formula(paste("stem_aspiration ~", COVARS, "+", paste(TECH, collapse = " + "),
                                "+ gender:gaming_z + gender:social_z")))
ix_tab <- svy_or(ixf); ix_tab <- ix_tab[grepl(":", ix_tab$term), ]
write_csv(ix_tab, file.path(TAB_DIR, "neps_techtype_gender_interactions.csv"))

## (3) sex-stratified
strat <- list()
for (g in c("Female", "Male")) {
  sub <- subset(des, gender == g)
  f <- tryCatch(fit_svy(as.formula(paste("stem_aspiration ~ hisei_z +", paste(TECH, collapse = " + "))),
                        design = sub), error = function(e) NULL)
  if (!is.null(f)) { t <- svy_or(f, keep = TECH); t$stratum <- g; strat[[g]] <- t }
}
if (length(strat)) write_csv(do.call(rbind, strat), file.path(TAB_DIR, "neps_sex_stratified.csv"))

## (4) FDR over the tech family (BH)
fam <- rbind(full_tab[full_tab$term %in% TECH, ], ix_tab[grepl(":", ix_tab$term), ])
fam$q_value_BH <- p.adjust(fam$p_value, method = "BH")
fam$survives_FDR05 <- fam$q_value_BH < 0.05
write_csv(fam[order(fam$p_value), c("term","odds_ratio","p_value","q_value_BH","survives_FDR05")],
          file.path(TAB_DIR, "neps_fdr.csv"))

## (5) weighted STEM/health aspiration rate by sex
rate_tab <- tryCatch({
  st <- svyby(~stem_aspiration, ~gender, des, svymean, na.rm = TRUE)
  he <- svyby(~health_aspiration, ~gender, des, svymean, na.rm = TRUE)
  data.frame(gender = st$gender, stem_pct = round(100 * st$stem_aspiration, 1),
             health_pct = round(100 * he$health_aspiration, 1))
}, error = function(e) NULL)
if (!is.null(rate_tab)) write_csv(rate_tab, file.path(TAB_DIR, "neps_aspiration_rate_by_sex.csv"))

## ---- markdown summary -------------------------------------------------------
orc <- function(t, term) { r <- t[t$term == term, ]; if (!nrow(r)) return("—")
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio[1], r$or_conf_low[1], r$or_conf_high[1], r$p_value[1]) }
lines <- c("# Phase 2 — Case 3: Germany (NEPS SC4), harmonised STEM-aspiration models",
  paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
  "Design: survey::svyglm — PSU = ID_i (school), strata = stratum_exp, weight = w_t1.",
  "Outcome: stem_aspiration (narrow ISCO 21/25/31/35; health separate, native ISCO-08).",
  "Tech: gaming_z (well measured); social_z = 2010-era internet/ICT PROXY (no social-media item).",
  "",
  "## Aspiration rate by sex (compare Phase-1 PISA Germany: F 5.5% / M 9.5%)")
if (!is.null(rate_tab)) for (i in seq_len(nrow(rate_tab)))
  lines <- c(lines, sprintf("- %s: STEM %.1f%% | health %.1f%%", rate_tab$gender[i], rate_tab$stem_pct[i], rate_tab$health_pct[i]))
lines <- c(lines, "",
  "## Full model",
  paste0("- Male: ", orc(full_tab, "genderMale")),
  paste0("- Gaming: ", orc(full_tab, "gaming_z")),
  paste0("- Social/online (proxy): ", orc(full_tab, "social_z")),
  paste0("- Parental HISEI (z): ", orc(full_tab, "hisei_z")),
  "",
  "## Interactions: see neps_techtype_gender_interactions.csv ; FDR: neps_fdr.csv ; by sex: neps_sex_stratified.csv")
writeLines(lines, file.path(REP_DIR, "03_models_neps.md"), useBytes = TRUE)
progress("Case 3 (Germany) models complete -> outputs/tables/neps_*.csv")
