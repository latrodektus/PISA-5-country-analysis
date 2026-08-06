## ---------------------------------------------------------------------------
## 03_models_kels.R  --  harmonised Phase-2 models for Korea (KELS 2013), Case 5
##
## Design: school-clustered (svydesign ids=~school). No sampling-weight variable
## is provided in the public KELS file, so we use the school cluster for
## design-correct standard errors (weights = 1). Mirrors the other cases.
## Outcome: stem_aspiration (narrow STEM from the free-text occupation lookup;
## health separate). Tech: gaming_z, social/online_z; total_screen_z = null control.
##
## Outputs (outputs/tables/, names parallel to the other cases):
##   kels_full_model.csv, kels_techtype_gender_interactions.csv,
##   kels_sex_stratified.csv, kels_fdr.csv, kels_aspiration_rate_by_sex.csv
##   + outputs/reports/03_models_kels.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("survey", quietly = TRUE)) stop("install.packages('survey')")
library(survey)
options(survey.lonely.psu = "adjust")

d <- readRDS(file.path(PROC_DIR, "kels_analysis.rds"))
d <- d[!is.na(d$school), ]
des <- svydesign(ids = ~school, weights = ~1, data = d)

svy_or <- function(fit, keep = NULL) {
  s <- summary(fit)$coefficients
  out <- data.frame(term = rownames(s), odds_ratio = exp(s[, 1]),
                    or_conf_low = exp(s[, 1] - 1.96 * s[, 2]), or_conf_high = exp(s[, 1] + 1.96 * s[, 2]),
                    p_value = s[, 4], stringsAsFactors = FALSE)
  if (!is.null(keep)) out <- out[out$term %in% keep, ]; rownames(out) <- NULL; out
}
fit_svy <- function(form, design = des)
  svyglm(form, design = design, family = quasibinomial(), na.action = na.omit)

COVARS <- "gender + escs_z"
TECH   <- c("gaming_z", "social_z", "total_screen_z")

full <- fit_svy(as.formula(paste("stem_aspiration ~", COVARS, "+", paste(TECH, collapse = " + "))))
full_tab <- svy_or(full); write_csv(full_tab, file.path(TAB_DIR, "kels_full_model.csv"))

ixf <- fit_svy(as.formula(paste("stem_aspiration ~", COVARS, "+", paste(TECH, collapse = " + "),
                                "+ gender:gaming_z + gender:social_z")))
ix_tab <- svy_or(ixf); ix_tab <- ix_tab[grepl(":", ix_tab$term), ]
write_csv(ix_tab, file.path(TAB_DIR, "kels_techtype_gender_interactions.csv"))

strat <- list()
for (g in c("Female", "Male")) {
  sub <- subset(des, gender == g)
  f <- tryCatch(fit_svy(as.formula(paste("stem_aspiration ~ escs_z +", paste(TECH, collapse = " + "))),
                        design = sub), error = function(e) NULL)
  if (!is.null(f)) { t <- svy_or(f, keep = TECH); t$stratum <- g; strat[[g]] <- t }
}
if (length(strat)) write_csv(do.call(rbind, strat), file.path(TAB_DIR, "kels_sex_stratified.csv"))

fam <- rbind(full_tab[full_tab$term %in% TECH, ], ix_tab[grepl(":", ix_tab$term), ])
fam$q_value_BH <- p.adjust(fam$p_value, method = "BH"); fam$survives_FDR05 <- fam$q_value_BH < 0.05
write_csv(fam[order(fam$p_value), c("term","odds_ratio","p_value","q_value_BH","survives_FDR05")],
          file.path(TAB_DIR, "kels_fdr.csv"))

rate_tab <- tryCatch({
  st <- svyby(~stem_aspiration, ~gender, des, svymean, na.rm = TRUE)
  he <- svyby(~health_aspiration, ~gender, des, svymean, na.rm = TRUE)
  data.frame(gender = st$gender, stem_pct = round(100 * st$stem_aspiration, 1),
             health_pct = round(100 * he$health_aspiration, 1))
}, error = function(e) NULL)
if (!is.null(rate_tab)) write_csv(rate_tab, file.path(TAB_DIR, "kels_aspiration_rate_by_sex.csv"))

orc <- function(t, term) { r <- t[t$term == term, ]; if (!nrow(r)) return("—")
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio[1], r$or_conf_low[1], r$or_conf_high[1], r$p_value[1]) }
lines <- c("# Phase 2 — Case 5: Korea (KELS 2013), harmonised STEM-aspiration models",
  paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
  "Design: survey::svyglm, school-clustered (ids=~school; no sampling weight in the file).",
  "Outcome: stem_aspiration (narrow STEM from free-text occupation lookup; health separate).",
  "Tech: gaming (L2Y5S3604), social/online (L2Y5S3603+3605).",
  "", "## Aspiration rate by sex (compare Phase-1 PISA Korea: F 7.7% / M 16.4%)")
if (!is.null(rate_tab)) for (i in seq_len(nrow(rate_tab)))
  lines <- c(lines, sprintf("- %s: STEM %.1f%% | health %.1f%%", rate_tab$gender[i], rate_tab$stem_pct[i], rate_tab$health_pct[i]))
lines <- c(lines, "", "## Full model",
  paste0("- Male: ", orc(full_tab, "genderMale")),
  paste0("- Gaming: ", orc(full_tab, "gaming_z")),
  paste0("- Social/online: ", orc(full_tab, "social_z")),
  paste0("- Total screen time (null control): ", orc(full_tab, "total_screen_z")),
  paste0("- SES/income (z): ", orc(full_tab, "escs_z")),
  "", "## Interactions: kels_techtype_gender_interactions.csv ; FDR: kels_fdr.csv ; by sex: kels_sex_stratified.csv")
writeLines(lines, file.path(REP_DIR, "03_models_kels.md"), useBytes = TRUE)
progress("Case 5 (Korea) models complete -> outputs/tables/kels_*.csv")
