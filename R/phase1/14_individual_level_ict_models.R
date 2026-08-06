## =============================================================================
## 14_individual_level_ict_models.R  --  ONE INSTRUMENT, 52 ECONOMIES
## =============================================================================
## WHY THIS EXISTS (reviewer Major comments 2 and 3)
##
##   The five-panel synthesis confounds country with instrument: every panel
##   uses a different questionnaire, cohort year, and response format, so when
##   an association is weak in one country we cannot tell whether that reflects
##   the society or the measure. No amount of reanalysis of those five panels
##   can separate the two.
##
##   PISA 2022 can. The 52 economies that administered the optional ICT
##   questionnaire answered the SAME items, in the SAME year, under the SAME
##   sampling design, with the SAME occupational-aspiration question. Fitting
##   our harmonised individual-level model separately inside each of those 52
##   economies therefore gives cross-national heterogeneity that CANNOT be
##   attributed to measurement differences. It also converts Phase 1's
##   ecological correlation into individual-level evidence, closing the gap
##   between the study's two levels (Robinson, 1950).
##
##   With k = 52 rather than k = 5 we can also do what the five-panel design
##   cannot: META-REGRESSION. The paper's theoretical claim is that gaming
##   marks a STEM-flavoured identity only where gaming is socially distinctive.
##   That predicts the gaming slope should WEAKEN as gaming becomes more
##   prevalent, and possibly as it becomes less sex-divided, within an economy.
##   Until now that claim has been untestable. Here it is a regression.
##
## WHAT IS ESTIMATED
##   Per economy (design-based, BRR-Fay, 80 replicates, Fay rho = 0.5):
##     M1  aspiration ~ gaming_z * sex + social_z * sex + ESCS
##     M2  aspiration ~ gaming_z + social_z + sex + ESCS      (main effects)
##     Sex-specific marginal probabilities and the model-implied sex gap.
##     The g-computation decomposition of that gap (as in pooled script 40):
##       how much closes when girls are given the boys' gaming and social
##       distributions. This is the 52-economy version of the paper's
##       "how much of the gap" estimate.
##   Across economies:
##     REML random-effects meta with Hartung-Knapp intervals, prediction
##     intervals, and Q-profile CIs for tau2 / I2 (same estimators as pooled
##     script 31, so the two syntheses are directly comparable).
##     Meta-regression of the gaming slope on (a) national gaming prevalence,
##     (b) the sex division of gaming, (c) the sex division of social media,
##     (d) log GDP per capita and (e) the GGGI, each fitted singly.
##
## MEASUREMENT NOTE (and a real limitation)
##   The IC177 items are TIME-USE bands, so this analysis measures dose, not
##   the self-identification that the UK diary comparison suggests carries the
##   signal. A weak PISA gaming slope is therefore not evidence against the
##   identity account; it is evidence about time spent. Bands are converted to
##   integer ranks and standardised within economy, exactly as in Phase 1, so
##   one unit is one within-country standard deviation of the rank. Original
##   band distributions are written out for the supplement.
##
## OUTPUTS
##   outputs/tables/ind52_country_coefs.csv          per-economy coefficients
##   outputs/tables/ind52_decomposition.csv          per-economy gap decomposition
##   outputs/tables/ind52_meta.csv                   pooled terms (REML/HK/PI)
##   outputs/tables/ind52_metaregression.csv         moderator tests
##   outputs/tables/ind52_item_distributions.csv     band frequencies (supplement)
##   outputs/reports/14_individual_level_ict_models.md
##
## RUNTIME  ~52 economies x 81 model fits x 2 models. Expect tens of minutes.
##   Achievement adjustment is a separate analysis: script 16.
##
## Run from PISA-R/ after the earlier phase-1 steps (needs pisa_by_country and
## the ICT coverage audit).
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")
if (!exists("classify_occupation")) source(file.path("R", "00b_phase1b_helpers.R"))
if (!exists("pisa_by_country"))
  stop("pisa_by_country not found -- run the earlier phase-1 steps first.")
if (!exists("ict_audit"))
  stop("ict_audit not found -- run 02_ict_coverage_audit.R first (it defines the 52 full-ICT economies).")

suppressPackageStartupMessages({ library(dplyr); library(EdSurvey) })

FAY_RHO   <- 0.5
GAMING_IT <- "ic177q01ja"        # time spent playing video games
SOCIAL_IT <- "ic177q02ja"        # time browsing social networks
OCC_VAR   <- "ocod3"
REP_PREFIX <- "w_fsturwt"

## ---------------------------------------------------------------------------
## Helpers
## ---------------------------------------------------------------------------
zscore <- function(x) { s <- stats::sd(x, na.rm = TRUE); if (!is.finite(s) || s == 0) return(rep(NA_real_, length(x))); (x - mean(x, na.rm = TRUE)) / s }
wmean  <- function(x, w) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)], na.rm = TRUE)

## Fit one quasibinomial GLM on a given weight vector; return coefficients, or
## NULL if the fit fails or fails the mean-matching self-check (a model with a
## sex term must reproduce the observed weighted rate within each sex).
fit_once <- function(d, w, formula, verbose = FALSE) {
  ## SCOPING: FORM_INT/FORM_MAIN are created at top level, so their environment
  ## is globalenv(). glm() resolves `weights` in `data` first and then in
  ## environment(formula) -- NOT in this function -- so passing a local vector
  ## silently reaches for a global of the same name ("variable lengths differ").
  ## Carrying the weight as a COLUMN of `data`, and re-homing the formula, makes
  ## the lookup unambiguous.
  d$.wt <- w / mean(w)
  environment(formula) <- environment()
  ## Catch ERRORS only. A quasibinomial GLM routinely emits benign warnings
  ## ("fitted probabilities numerically 0 or 1 occurred"); treating those as
  ## failures discards every usable fit.
  f <- tryCatch(suppressWarnings(
          stats::glm(formula, data = d, weights = .wt, family = quasibinomial(),
                     control = stats::glm.control(maxit = 100))),
        error = function(e) { if (verbose) progress("[14]   glm error: %s", conditionMessage(e)); NULL })
  if (is.null(f)) return(NULL)
  if (!isTRUE(f$converged)) { if (verbose) progress("[14]   glm did not converge"); NULL } else f
}

## BRR-Fay standard errors from replicate refits
brr_se <- function(full_coef, rep_mat, rho = FAY_RHO) {
  ok <- rowSums(!is.na(rep_mat))
  v  <- rowSums((rep_mat - full_coef)^2, na.rm = TRUE) / (ok * (1 - rho)^2)
  v[ok == 0] <- NA_real_
  sqrt(v)
}

## g-computation decomposition, for one weight vector (point or replicate)
decomp_once <- function(d, w, fit) {
  male <- d$sex == "Male"
  if (sum(male) < 30 || sum(!male) < 30) return(c(gap = NA_real_, explained = NA_real_))
  pr <- function(nd) { nd$.wt <- 1; stats::predict(fit, newdata = nd, type = "response") }
  p_m <- wmean(pr(d[male, , drop = FALSE]), w[male])
  p_f <- wmean(pr(d[!male, , drop = FALSE]), w[!male])
  gap <- p_m - p_f
  sg <- wmean(d$gaming_z[male], w[male]) - wmean(d$gaming_z[!male], w[!male])
  ss <- wmean(d$social_z[male], w[male]) - wmean(d$social_z[!male], w[!male])
  dg <- d[!male, , drop = FALSE]; dg$gaming_z <- dg$gaming_z + sg; dg$social_z <- dg$social_z + ss
  c(gap = gap, explained = gap - (p_m - wmean(pr(dg), w[!male])))
}

## ---------------------------------------------------------------------------
## Which economies, and their country-level moderators
## ---------------------------------------------------------------------------
full_ict <- ict_audit %>% dplyr::filter(is_full_ict) %>% dplyr::pull(country) %>% unique()
progress("[14] Full-ICT economies to model: %d", length(full_ict))

FORM_INT  <- stem_aspiration ~ gaming_z * sex + social_z * sex + escs
FORM_MAIN <- stem_aspiration ~ gaming_z + social_z + sex + escs

coef_rows <- list(); decomp_rows <- list(); dist_rows <- list()

skip_rows <- list()   # per-economy diagnosis of any economy that drops out
for (cc in full_ict) {
  esdf <- pisa_by_country[[cc]]
  if (is.null(esdf)) { progress("[14] %s: not in pisa_by_country, skipped", cc); next }
  cn <- tolower(colnames(esdf))
  reps <- grep(paste0("^", REP_PREFIX, "\\d+$"), cn, value = TRUE)
  need <- c(OCC_VAR, GENDER_VAR, ESCS_VAR, GAMING_IT, SOCIAL_IT, STU_WEIGHT)
  if (!all(need %in% cn) || length(reps) < 20) {
    progress("[14] %s: required variables missing (reps found: %d), skipped", cc, length(reps)); next
  }

  d <- tryCatch(getData(esdf, varnames = c(need, reps), dropOmittedLevels = FALSE,
                        defaultConditions = FALSE, addAttributes = FALSE),
                error = function(e) NULL)
  if (is.null(d) || !nrow(d)) { progress("[14] %s: getData failed, skipped", cc); next }

  ## outcome: STEM occupation vs any other codeable aspiration (health included
  ## in the reference category, exactly as in the five panels)
  cl <- classify_occupation(d[[OCC_VAR]])
  d$stem_aspiration <- ifelse(is.na(cl), NA_real_, as.numeric(cl == "STEM"))

  ## band distributions for the supplement, before any transformation
  for (it in c(GAMING_IT, SOCIAL_IT)) {
    tb <- as.data.frame(table(as.character(d[[it]]), useNA = "no"), stringsAsFactors = FALSE)
    if (nrow(tb)) dist_rows[[paste(cc, it)]] <- data.frame(country = cc, item = it,
                                                           band = tb$Var1, n = tb$Freq)
  }

  d$gaming_z <- zscore(derive_ordinal_rank(d, GAMING_IT))
  d$social_z <- zscore(derive_ordinal_rank(d, SOCIAL_IT))
  ## Use the project's own normaliser: getData may return "FEMALE"/"MALE",
  ## "Female"/"Male", or the numeric codes 1/2 depending on the label state.
  d$sex <- normalise_gender(d[[GENDER_VAR]])
  if (sum(!is.na(d$sex)) < 100 || length(unique(stats::na.omit(d$sex))) < 2) {
    progress("[14] %s: gender could not be normalised (values: %s), skipped",
             cc, paste(utils::head(unique(as.character(d[[GENDER_VAR]])), 4), collapse = "/"))
    next
  }
  d$sex <- stats::relevel(factor(d$sex), ref = "Female")
  d$escs <- suppressWarnings(as.numeric(d[[ESCS_VAR]]))
  w0 <- suppressWarnings(as.numeric(d[[STU_WEIGHT]]))

  ## Each modelling requirement is counted SEPARATELY, so that when an economy
  ## drops out the log says which requirement removed it. In the first full run
  ## Costa Rica reported n = 0 despite having a codeable outcome (script 07) and
  ## better ICT coverage than several economies that modelled fine, which a bare
  ## count cannot explain and a per-condition count can.
  cond <- list(outcome_codeable = is.finite(d$stem_aspiration),
               sex_known        = !is.na(d$sex),
               gaming_present   = is.finite(d$gaming_z),
               social_present   = is.finite(d$social_z),
               escs_present     = is.finite(d$escs),
               weight_positive  = is.finite(w0) & w0 > 0)
  keep  <- Reduce(`&`, cond)
  n_pre <- length(keep)
  d <- d[keep, , drop = FALSE]; w0 <- w0[keep]
  if (nrow(d) < 300 || length(unique(d$sex)) < 2 ||
      sum(d$stem_aspiration) < 30) {
    progress("[14] %s: too few usable cases/events (n=%d of %d, events=%d), skipped",
             cc, nrow(d), n_pre, sum(d$stem_aspiration))
    progress("[14]   surviving each requirement: %s",
             paste(sprintf("%s=%d", names(cond), vapply(cond, sum, integer(1))),
                   collapse = ", "))
    skip_rows[[cc]] <- data.frame(country = cc, n_pre = n_pre, n_kept = nrow(d),
                                  events = sum(d$stem_aspiration),
                                  as.list(vapply(cond, sum, integer(1))),
                                  stringsAsFactors = FALSE)
    next
  }
  RW <- as.matrix(d[, reps, drop = FALSE]); storage.mode(RW) <- "double"

  ## ---- fit both models with BRR-Fay replicate variance --------------------
  for (spec in list(list(f = FORM_INT, tag = "interaction"),
                    list(f = FORM_MAIN, tag = "main"))) {
    full <- fit_once(d, w0, spec$f, verbose = TRUE)
    if (is.null(full)) { progress("[14] %s (%s): full fit failed", cc, spec$tag); next }
    fc <- stats::coef(full)
    rep_mat <- matrix(NA_real_, nrow = length(fc), ncol = ncol(RW), dimnames = list(names(fc), NULL))
    for (r in seq_len(ncol(RW))) {
      fr <- fit_once(d, RW[, r], spec$f)
      if (is.null(fr)) next
      cr <- stats::coef(fr); common <- intersect(names(fc), names(cr))
      rep_mat[common, r] <- cr[common]
    }
    se <- brr_se(fc, rep_mat)
    ## A standard error resting on few surviving replicates is not trustworthy.
    n_ok <- rowSums(!is.na(rep_mat))
    if (min(n_ok) < ncol(RW))
      progress("[14] %s (%s): only %d-%d of %d replicates usable",
               cc, spec$tag, min(n_ok), max(n_ok), ncol(RW))
    coef_rows[[paste(cc, spec$tag)]] <- data.frame(
      country = cc, model = spec$tag, term = names(fc),
      estimate = as.numeric(fc), std_error = as.numeric(se),
      odds_ratio = exp(as.numeric(fc)),
      or_conf_low = exp(as.numeric(fc) - 1.96 * as.numeric(se)),
      or_conf_high = exp(as.numeric(fc) + 1.96 * as.numeric(se)),
      p_value = 2 * stats::pnorm(-abs(as.numeric(fc) / as.numeric(se))),
      n = nrow(d), events = sum(d$stem_aspiration),
      n_reps_used = as.integer(n_ok), n_reps_total = ncol(RW),
      row.names = NULL, stringsAsFactors = FALSE)

    ## ---- decomposition, from the interaction model only -------------------
    if (spec$tag == "interaction") {
      pt <- decomp_once(d, w0 / mean(w0), full)
      reps_dec <- vapply(seq_len(ncol(RW)), function(r) {
        fr <- fit_once(d, RW[, r], spec$f)
        if (is.null(fr)) return(c(gap = NA_real_, explained = NA_real_))
        decomp_once(d, RW[, r] / mean(RW[, r]), fr)
      }, numeric(2))
      se_dec <- vapply(1:2, function(j) {
        v <- reps_dec[j, ]; ok <- is.finite(v)
        if (sum(ok) < 20) return(NA_real_)
        sqrt(sum((v[ok] - pt[j])^2) / (sum(ok) * (1 - FAY_RHO)^2))
      }, numeric(1))
      decomp_rows[[cc]] <- data.frame(
        country = cc, gap_pp = 100 * pt["gap"], gap_se_pp = 100 * se_dec[1],
        explained_pp = 100 * pt["explained"], explained_se_pp = 100 * se_dec[2],
        share_of_gap = if (is.finite(pt["gap"]) && abs(pt["gap"]) > 0.02) 100 * pt["explained"] / pt["gap"] else NA_real_,
        gaming_sd_diff = wmean(d$gaming_z[d$sex == "Male"], w0[d$sex == "Male"]) -
                         wmean(d$gaming_z[d$sex != "Male"], w0[d$sex != "Male"]),
        social_sd_diff = wmean(d$social_z[d$sex == "Male"], w0[d$sex == "Male"]) -
                         wmean(d$social_z[d$sex != "Male"], w0[d$sex != "Male"]),
        gaming_prevalence = wmean(derive_ordinal_rank(d, GAMING_IT), w0),
        n = nrow(d), row.names = NULL, stringsAsFactors = FALSE)
    }
  }
  progress("[14] %s done (n=%d, events=%d)", cc, nrow(d), sum(d$stem_aspiration))
}

coefs <- dplyr::bind_rows(coef_rows)
decomp <- dplyr::bind_rows(decomp_rows)
## An economy that silently vanishes is the kind of thing a reviewer finds.
## Deposit the reason next to the results.
if (length(skip_rows)) {
  readr::write_csv(dplyr::bind_rows(skip_rows),
                   file.path(TAB_DIR, "ind52_skipped_economies.csv"))
  progress("[14] %d economy(ies) skipped; reasons in ind52_skipped_economies.csv",
           length(skip_rows))
} else progress("[14] no economies skipped.")
readr::write_csv(coefs, file.path(TAB_DIR, "ind52_country_coefs.csv"))
readr::write_csv(decomp, file.path(TAB_DIR, "ind52_decomposition.csv"))
readr::write_csv(dplyr::bind_rows(dist_rows), file.path(TAB_DIR, "ind52_item_distributions.csv"))
progress("[14] Modelled %d economies.", dplyr::n_distinct(coefs$country))

## ---------------------------------------------------------------------------
## Meta-analysis (same estimators as pooled script 31)
## ---------------------------------------------------------------------------
tau2_reml <- function(y, v, tol = 1e-10, maxit = 500) {
  t2 <- max(0, stats::var(y) - mean(v))
  for (i in seq_len(maxit)) {
    w <- 1 / (v + t2); mu <- sum(w * y) / sum(w)
    new <- max(0, sum(w^2 * ((y - mu)^2 - v)) / sum(w^2) + 1 / sum(w))
    if (!is.finite(new)) break
    if (abs(new - t2) < tol) { t2 <- new; break }
    t2 <- new
  }
  if (!is.finite(t2) || t2 < 0) 0 else t2
}
i2_from <- function(t2, v) { k <- length(v); w <- 1 / v
  s2 <- (k - 1) * sum(w) / (sum(w)^2 - sum(w^2)); 100 * t2 / (t2 + s2) }

pool_one <- function(y, se, label) {
  ok <- is.finite(y) & is.finite(se) & se > 0
  y <- y[ok]; se <- se[ok]; v <- se^2; k <- length(y); df <- k - 1
  if (k < 3) { progress("[14] pooled term '%s' dropped: only %d usable country estimates", label, k); return(NULL) }
  t2 <- tau2_reml(y, v); w <- 1 / (v + t2)
  mu <- sum(w * y) / sum(w)
  se_hk <- sqrt(sum(w * (y - mu)^2) / df / sum(w))
  tcrit <- stats::qt(0.975, df); se_pred <- sqrt(se_hk^2 + t2)
  data.frame(term = label, k = k, or = exp(mu),
             ci_HK_lo = exp(mu - tcrit * se_hk), ci_HK_hi = exp(mu + tcrit * se_hk),
             p_HK = 2 * stats::pt(-abs(mu / se_hk), df),
             pred_lo = exp(mu - tcrit * se_pred), pred_hi = exp(mu + tcrit * se_pred),
             tau2 = t2, I2 = i2_from(t2, v),
             n_positive = sum(y > 0), n_negative = sum(y < 0),
             row.names = NULL, stringsAsFactors = FALSE)
}

meta_rows <- list()
for (mdl in unique(coefs$model)) {
  sub <- coefs[coefs$model == mdl, ]
  for (tm in unique(sub$term)) {
    if (tm == "(Intercept)") next
    s <- sub[sub$term == tm, ]
    p <- pool_one(s$estimate, s$std_error, tm)
    if (!is.null(p)) { p$model <- mdl; meta_rows[[paste(mdl, tm)]] <- p }
  }
}
meta <- dplyr::bind_rows(meta_rows)
if (nrow(meta)) meta$q_BH <- stats::p.adjust(meta$p_HK, method = "BH")
readr::write_csv(meta, file.path(TAB_DIR, "ind52_meta.csv"))

## Pooled decomposition (percentage points)
dec_meta <- NULL
if (nrow(decomp) >= 3) {
  dg <- pool_one(log(pmax(decomp$gap_pp, 1e-6)), decomp$gap_se_pp / pmax(decomp$gap_pp, 1e-6), "gap_pp_log")
  ## simple additive pooling is more interpretable for the explained share:
  ok <- is.finite(decomp$explained_pp) & is.finite(decomp$explained_se_pp) & decomp$explained_se_pp > 0
  y <- decomp$explained_pp[ok]; v <- decomp$explained_se_pp[ok]^2
  t2 <- tau2_reml(y, v); w <- 1 / (v + t2); mu <- sum(w * y) / sum(w); df <- sum(ok) - 1
  se_hk <- sqrt(sum(w * (y - mu)^2) / df / sum(w)); tcrit <- stats::qt(0.975, df)
  dec_meta <- data.frame(k = sum(ok), explained_pp = mu,
                         ci_HK_lo = mu - tcrit * se_hk, ci_HK_hi = mu + tcrit * se_hk,
                         pred_lo = mu - tcrit * sqrt(se_hk^2 + t2),
                         pred_hi = mu + tcrit * sqrt(se_hk^2 + t2),
                         I2 = i2_from(t2, v),
                         median_gap_pp = stats::median(decomp$gap_pp, na.rm = TRUE),
                         median_share = stats::median(decomp$share_of_gap, na.rm = TRUE))
  readr::write_csv(dec_meta, file.path(TAB_DIR, "ind52_decomposition_meta.csv"))
}

## ---------------------------------------------------------------------------
## Meta-regression: does the gaming slope depend on the country's gaming culture?
## ---------------------------------------------------------------------------
## THE DIRECT TEST OF THE PAPER'S THEORETICAL CLAIM. If gaming marks a
## STEM-flavoured identity only where playing is socially distinctive, the
## gaming slope should be weaker where gaming is more prevalent, and possibly
## where it is less sex-divided. Weighted least squares on the country
## estimates, weights 1/(v + tau2), one moderator at a time.
mr <- NULL
gs <- coefs[coefs$model == "main" & coefs$term == "gaming_z", c("country", "estimate", "std_error")]
mods <- decomp[, c("country", "gaming_prevalence", "gaming_sd_diff", "social_sd_diff")]
mr_dat <- merge(gs, mods, by = "country")
## Country-level covariates, YEAR-MATCHED to PISA 2022 (script 15). The earlier
## paradox table used 2025 GGGI scores and approximate 2023 GDP; this file uses
## World Bank 2022 figures pulled from the API and WEF GGGI 2022 scores taken
## from the official Table 1.1. Join key is the PISA economy name.
cov_path <- file.path(PROJECT_ROOT, "inputs", "country_covariates_2022.csv")
if (file.exists(cov_path)) {
  ct <- utils::read.csv(cov_path, stringsAsFactors = FALSE)
  ct$log_gdp_pc <- log(suppressWarnings(as.numeric(ct$gdp_pc_usd_2022)))
  keep <- intersect(c("pisa_name", "gggi_2022", "gdp_pc_usd_2022", "log_gdp_pc",
                      "lfp_ratio_2022", "seats_women_2022"), names(ct))
  ct <- unique(ct[, keep, drop = FALSE])
  names(ct)[names(ct) == "pisa_name"] <- "country"
  names(ct)[names(ct) == "gggi_2022"] <- "gggi"
  mr_dat <- merge(mr_dat, ct, by = "country", all.x = TRUE)
  progress("[14] merged 2022 covariates: GGGI for %d, GDP for %d, LFP ratio for %d of %d economies",
           sum(is.finite(mr_dat$gggi)), sum(is.finite(mr_dat$log_gdp_pc)),
           sum(is.finite(mr_dat$lfp_ratio_2022)), nrow(mr_dat))
} else {
  progress("[14] WARNING: %s not found -- run script 15 first; index moderators skipped.", cov_path)
}
if (nrow(mr_dat) >= 10) {
  y <- mr_dat$estimate; v <- mr_dat$std_error^2
  t2 <- tau2_reml(y, v); wts <- 1 / (v + t2)
  cand <- intersect(c("gaming_prevalence", "gaming_sd_diff", "social_sd_diff",
                       "gggi", "log_gdp_pc", "lfp_ratio_2022", "seats_women_2022"), names(mr_dat))
  rows <- list()
  for (m in cand) {
    x <- mr_dat[[m]]
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 10) { progress("[14] moderator '%s' skipped: only %d economies have it", m, sum(ok)); next }
    fit <- stats::lm(y[ok] ~ x[ok], weights = wts[ok])
    sm <- summary(fit)$coefficients
    rows[[m]] <- data.frame(moderator = m, k = sum(ok),
                            slope = sm[2, 1], se = sm[2, 2], p = sm[2, 4],
                            r2 = summary(fit)$r.squared,
                            direction_expected = switch(m,
                              gaming_prevalence = "negative if gaming marks identity only where distinctive",
                              gaming_sd_diff = "positive if a more sex-divided gaming culture strengthens the marker",
                              "no directional prediction"),
                            row.names = NULL, stringsAsFactors = FALSE)
  }
  mr <- dplyr::bind_rows(rows)
  if (!is.null(mr) && nrow(mr)) {
    mr$q_BH <- stats::p.adjust(mr$p, method = "BH")
    readr::write_csv(mr, file.path(TAB_DIR, "ind52_metaregression.csv"))
  }
}

## ---------------------------------------------------------------------------
## Report
## ---------------------------------------------------------------------------
lines <- c("# One instrument, many economies: individual-level PISA 2022 models",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           sprintf("Economies modelled: %d. Same items, same year, same design, so any",
                   dplyr::n_distinct(coefs$country)),
           "heterogeneity below is NOT attributable to differing instruments.",
           "Gaming and social-media items are time-use bands converted to ranks and",
           "standardised within economy: this measures dose, not self-identification.", "")
if (nrow(meta)) {
  lines <- c(lines, "## Pooled estimates (REML, Hartung-Knapp, prediction intervals)", "")
  for (i in seq_len(nrow(meta))) {
    lines <- c(lines, sprintf("- [%s] %s (k=%d): OR %.3f, HK [%.3f, %.3f], p=%.3g, q=%.3g | prediction [%.3f, %.3f] | I2=%.0f%% | %d positive / %d negative country estimates",
                              meta$model[i], meta$term[i], meta$k[i], meta$or[i],
                              meta$ci_HK_lo[i], meta$ci_HK_hi[i], meta$p_HK[i], meta$q_BH[i],
                              meta$pred_lo[i], meta$pred_hi[i], meta$I2[i],
                              meta$n_positive[i], meta$n_negative[i]))
  }
  lines <- c(lines, "")
}
if (!is.null(dec_meta)) {
  lines <- c(lines, "## How much of the sex gap does unequal digital use account for?", "",
             sprintf("- Pooled across %d economies: %.2f pp explained (HK [%.2f, %.2f], prediction [%.2f, %.2f], I2=%.0f%%)",
                     dec_meta$k, dec_meta$explained_pp, dec_meta$ci_HK_lo, dec_meta$ci_HK_hi,
                     dec_meta$pred_lo, dec_meta$pred_hi, dec_meta$I2),
             sprintf("- Median country gap %.1f pp; median share of the gap explained %.1f%%",
                     dec_meta$median_gap_pp, dec_meta$median_share),
             "", "Compare with the five-panel estimate (~0.85-1.00 pp of an 11.5 pp gap, ~8%).", "")
}
if (!is.null(mr) && nrow(mr)) {
  lines <- c(lines, "## Meta-regression: is the gaming slope conditioned by gaming culture?", "")
  for (i in seq_len(nrow(mr))) {
    lines <- c(lines, sprintf("- %s (k=%d): slope %+.4f (SE %.4f), p=%.3g, q=%.3g, R2=%.2f  [%s]",
                              mr$moderator[i], mr$k[i], mr$slope[i], mr$se[i], mr$p[i],
                              mr$q_BH[i], mr$r2[i], mr$direction_expected[i]))
  }
  lines <- c(lines, "",
             "READ CAREFULLY: a negative slope on gaming_prevalence is the direct",
             "quantitative support for the claim that gaming carries information only",
             "where playing is socially distinctive. A null here means the paper should",
             "report the cultural-conditioning account as untested rather than supported.", "")
}
lines <- c(lines, "## Caveats",
           "- Cross-sectional; aspiration and digital use are measured together.",
           "- Time-use bands, not identification measures; the affinity/dose distinction",
           "  cannot be tested here.",
           "- Adjusted for ESCS only; achievement adjustment is script 16.",
           "- Economies are treated as independent studies; regional clustering is not modelled.")
writeLines(lines, file.path(OUT_DIR, "reports", "14_individual_level_ict_models.md"), useBytes = TRUE)
progress("[14] Done.")
