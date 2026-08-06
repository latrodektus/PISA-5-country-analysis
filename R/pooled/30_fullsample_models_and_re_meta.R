## ---------------------------------------------------------------------------
## 30_fullsample_models_and_re_meta.R
##
## Fixes the two major audit issues in the cross-national manuscript:
##
##   ISSUE A (missing synthesis): the analysis plan promised meta-analytic
##     pooling of the gaming/social main effects AND the tech x gender
##     interactions across the four FULL national samples; only the low-SES
##     subgroup was ever pooled. This script fits harmonised full-sample
##     models per country (identical design machinery to scripts 10-13) and
##     pools them. The pooled interaction estimate across ~48,000 students is
##     the powered test of "no gender moderation".
##
##   ISSUE B (fixed-effect meta under asserted heterogeneity): meta_combine()
##     is fixed-effect. Here every pooled term is estimated BOTH fixed-effect
##     and RANDOM-EFFECTS (DerSimonian-Laird), with Q, I-squared and tau
##     reported, and the existing low-SES pooled terms are re-pooled the same
##     way. Where heterogeneity is material, the RE estimate is the one to
##     quote.
##
##   Bonus (construct harmonisation): the Australian model here uses the single
##     harmonised gaming_z (as in script 10), making the four countries'
##     "gaming" rows directly comparable (the richer AUS subtype model remains
##     the country-specific sensitivity).
##
## Run from pooled_stem_levers/ (the folder containing R/00_setup.R).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")

fit_or_null <- function(form, design) tryCatch(
  svyglm(as.formula(form), design = design, family = quasibinomial()),
  error = function(e) { progress("fit failed: %s", conditionMessage(e)); NULL })

FORM_INT  <- "stem_aspiration ~ gaming_z * gender + social_z * gender"
FORM_MAIN <- "stem_aspiration ~ gaming_z + gender + social_z"

save_pair <- function(country, des) {
  f1 <- fit_or_null(FORM_INT, des)
  if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, paste0(country, "_fullsample_coefs.csv")))
  f2 <- fit_or_null(FORM_MAIN, des)
  if (!is.null(f2)) write_csv(tidy_svy(f2), file.path(TAB_DIR, paste0(country, "_fullsample_main_coefs.csv")))
  n <- tryCatch(sum(!is.na(des$variables$stem_aspiration)), error = function(e) NA)
  progress("%s full-sample models done (valid aspiration n=%s)", country, n)
}

## ===========================================================================
## (1) Per-country FULL-SAMPLE harmonised models (design blocks mirror 10-13)
## ===========================================================================

## ---- Australia (BRR-Fay; harmonised single gaming_z) -----------------------
rds <- function(f) { p <- file.path(LSAY_PROC, f); if (!file.exists(p)) stop("missing ", p); readRDS(p) }
foc  <- rds("lsay_y15_focused_equity_story_dataset.rds")
des0 <- rds("lsay_y15_pisa_design_variables.rds")
iso  <- rds("lsay_y15_stem_aspiration_iso.rds")
odl  <- rds("lsay_y15_other_digital_leisure_dataset.rds")
pick <- function(cands, d) { h <- cands[cands %in% names(d)]; if (length(h)) h[1] else NA_character_ }
g_col <- pick(c("gaming_frequency_mean_z_imp", "game_one_player_freq_z_imp"), foc)
s_col <- pick(c("other_digital_social_communication_index_z_imp"), odl)
rep_vars <- paste0("W_FSTURWT", 1:80)
d <- merge(foc, des0[c("LSAYID", intersect(rep_vars, names(des0)))], by = "LSAYID", all.x = TRUE, sort = FALSE)
d <- merge(d, iso[, c("LSAYID", "stem_aspiration_iso")], by = "LSAYID", all.x = TRUE, sort = FALSE)
d <- merge(d, odl[, c("LSAYID", s_col)], by = "LSAYID", all.x = TRUE, sort = FALSE)
if ("sample_group" %in% names(d)) d <- d[!is.na(d$sample_group) & d$sample_group == "PISA", ]
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d[[g_col]]); d$social_z <- num(d[[s_col]])
d$stem_aspiration <- num(d$stem_aspiration_iso)
des_au <- svrepdesign(data = d, weights = ~W_FSTUWT,
                      repweights = d[, intersect(rep_vars, names(d))],
                      type = "Fay", rho = 0.5, mse = TRUE, combined.weights = TRUE)
## NOTE: W_FSTURWT1-80 are PISA/LSAY FULL final replicate weights (each is a
## complete weight, mean ~= the mean of W_FSTUWT), so combined.weights MUST be
## TRUE. Declaring FALSE makes survey multiply them by the sampling weight,
## which effectively weights each replicate by the SQUARE of the base weight
## and corrupts every Australian standard error. survey warns about this
## ("Data look like combined weights").
save_pair("au", des_au)

## ---- UK (svyglm; strata = country x pttype2, PSU = sptn00) ------------------
p <- file.path(MCS_PROC, "mcs_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_sr_z); d$social_z <- num(d$social_sr_z)
d$stem_aspiration <- num(d$stem_aspiration_soc)
d$strata <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]
des_uk <- svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk, data = d, nest = TRUE)
save_pair("uk", des_uk)

## ---- Germany (svyglm; PSU = school, strata = school type) -------------------
p <- file.path(NEPS_PROC, "neps_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d <- d[!is.na(d$weight_de) & d$weight_de > 0 & !is.na(d$ID_i) & !is.na(d$stratum_exp), ]
des_de <- svydesign(ids = ~ID_i, strata = ~stratum_exp, weights = ~weight_de, data = d, nest = TRUE)
save_pair("germany", des_de)

## ---- USA (BRR, 200 replicate weights) ---------------------------------------
p <- file.path("..", "USA", "processed_data", "usa_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d <- d[!is.na(d$weight_us) & d$weight_us > 0, ]
REPS <- intersect(paste0("W1STUDENT", sprintf("%03d", 1:200)), names(d))
des_us <- svrepdesign(weights = ~weight_us, repweights = d[, REPS], type = "BRR",
                      combined.weights = TRUE, data = d)
save_pair("usa", des_us)

## ---- Korea (KELS; school-clustered, unweighted -- no sampling weight in the
## public file; the meta treats its SEs like any other design-correct SEs) -----
p <- file.path("..", "KELS", "processed_data", "kels_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
  d$stem_aspiration <- num(d$stem_aspiration)
  d <- d[!is.na(d$school), ]
  des_kr <- svydesign(ids = ~school, weights = ~1, data = d)
  save_pair("korea", des_kr)
} else {
  progress("KOREA SKIPPED: %s not found (run the KELS pipeline first).", p)
}

## ===========================================================================
## (2) Fixed-effect + RANDOM-EFFECTS meta with heterogeneity, for every family
## ===========================================================================
meta_both <- function(est, se) {
  ok <- is.finite(est) & is.finite(se) & se > 0
  est <- est[ok]; se <- se[ok]; k <- length(est)
  if (k == 0) return(NULL)
  w <- 1 / se^2
  b_fe <- sum(w * est) / sum(w); se_fe <- sqrt(1 / sum(w))
  Q <- sum(w * (est - b_fe)^2); df <- k - 1
  tau2 <- max(0, (Q - df) / (sum(w) - sum(w^2) / sum(w)))
  I2 <- if (Q > 0) max(0, (Q - df) / Q) else 0
  w_re <- 1 / (se^2 + tau2)
  b_re <- sum(w_re * est) / sum(w_re); se_re <- sqrt(1 / sum(w_re))
  data.frame(k = k,
             or_FE = exp(b_fe), or_FE_lo = exp(b_fe - 1.96 * se_fe), or_FE_hi = exp(b_fe + 1.96 * se_fe),
             p_FE = 2 * pnorm(-abs(b_fe / se_fe)),
             or_RE = exp(b_re), or_RE_lo = exp(b_re - 1.96 * se_re), or_RE_hi = exp(b_re + 1.96 * se_re),
             p_RE = 2 * pnorm(-abs(b_re / se_re)),
             Q = Q, Q_p = if (df > 0) pchisq(Q, df, lower.tail = FALSE) else NA,
             I2 = I2, tau = sqrt(tau2))
}

pool_family <- function(pattern, out_name, terms) {
  files <- list.files(TAB_DIR, pattern = pattern, full.names = TRUE)
  if (!length(files)) { progress("SKIP %s (no files match %s)", out_name, pattern); return(NULL) }
  pc <- do.call(rbind, lapply(files, function(f) {
    x <- utils::read.csv(f, stringsAsFactors = FALSE); x$country <- basename(f); x }))
  rows <- list()
  for (tm in terms) {
    sub <- pc[pc$term == tm, ]
    m <- meta_both(sub$estimate, sub$std_error)
    if (!is.null(m)) { m <- cbind(data.frame(term = tm), m); rows[[tm]] <- m }
  }
  out <- do.call(rbind, rows)
  write_csv(out, file.path(TAB_DIR, out_name))
  out
}

int_terms  <- c("gaming_z", "social_z", "genderMale", "gaming_z:genderMale", "social_z:genderMale")
main_terms <- c("gaming_z", "social_z", "genderMale")

m_full_int  <- pool_family("_fullsample_coefs\\.csv$",      "meta_fullsample_interactions_fe_re.csv", int_terms)
m_full_main <- pool_family("_fullsample_main_coefs\\.csv$", "meta_fullsample_main_fe_re.csv",         main_terms)
m_low_int   <- pool_family("_lowses_coefs\\.csv$",          "meta_lowses_interactions_fe_re.csv",
                           c("gaming_z", "social_z", "genderMale", "gaming_z:genderMale"))
m_low_main  <- pool_family("_lowses_main_coefs\\.csv$",     "meta_lowses_main_fe_re.csv",             main_terms)

## ===========================================================================
## Markdown report
## ===========================================================================
fmt_meta <- function(m, label) {
  if (is.null(m)) return(paste0("- ", label, ": not computed"))
  out <- c(paste0("### ", label), "")
  for (i in seq_len(nrow(m))) {
    out <- c(out, sprintf("- %s (k=%d): FE OR %.2f [%.2f, %.2f], p=%.3g | RE OR %.2f [%.2f, %.2f], p=%.3g | Q=%.2f (p=%.2g), I2=%.0f%%, tau=%.3f",
                          m$term[i], m$k[i], m$or_FE[i], m$or_FE_lo[i], m$or_FE_hi[i], m$p_FE[i],
                          m$or_RE[i], m$or_RE_lo[i], m$or_RE_hi[i], m$p_RE[i],
                          m$Q[i], m$Q_p[i], 100 * m$I2[i], m$tau[i]))
  }
  c(out, "")
}
lines <- c("# Full-Sample Harmonised Models + Fixed/Random-Effects Meta (k per row; 5 countries when KELS present)",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "Per-country full-sample models use each country's own design (BRR-Fay AUS; svyglm UK/DE;",
           "BRR USA) with the harmonised single gaming_z and social_z. Interaction model:",
           paste0("`", FORM_INT, "`. Main-effects model: `", FORM_MAIN, "`."), "",
           fmt_meta(m_full_main, "Full sample, main effects"),
           fmt_meta(m_full_int,  "Full sample, interaction model (the powered gender-moderation test)"),
           fmt_meta(m_low_main,  "Low-SES, main effects (re-pooled with RE)"),
           fmt_meta(m_low_int,   "Low-SES, interaction model (re-pooled with RE)"),
           "Read: where I2 is small and tau ~ 0, FE and RE agree and either can be quoted;",
           "where I2 is material, quote the RE estimate and report Q/I2/tau. The full-sample",
           "gaming_z:genderMale RE row is the manuscript's powered test of gender moderation.")
dir.create(file.path(dirname(TAB_DIR), "reports"), showWarnings = FALSE, recursive = TRUE)
writeLines(lines, file.path(dirname(TAB_DIR), "reports", "30_fullsample_and_re_meta.md"), useBytes = TRUE)
message("[30] Done.")
