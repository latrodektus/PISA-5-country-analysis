## ---------------------------------------------------------------------------
## 40_gap_decomposition.R
##
## WHY THIS EXISTS (reviewer Major comment 1)
##   The manuscript is framed around the GENDER GAP in STEM aspiration, but the
##   models estimate slopes and sex interactions. Those do not answer the
##   framing question. A sex interaction is not required for unequal exposure
##   distributions to relate to a gap: if gaming carries the same positive
##   slope for boys and girls but boys game far more, the exposure difference
##   can still be associated with a gap. Conversely a nonzero interaction would
##   not establish that gaming causes the gap.
##
##   The estimand the framing requires is therefore:
##       gap_observed   = P(aspire | male) - P(aspire | female)         [marginal]
##       gap_equalised  = the same gap PREDICTED under a counterfactual in which
##                        girls' digital-use distribution is set to boys'
##       gap_explained  = gap_observed - gap_equalised   (pp, and % of the gap)
##
##   All quantities are on the PROBABILITY scale via g-computation, because
##   logistic coefficients are non-collapsible: comparing the male odds ratio
##   before and after adjustment (what the manuscript currently does) cannot
##   answer this question.
##
## WHAT IS ESTIMATED, PER COUNTRY
##   Part A  Exposure distributions by sex: weighted means, SDs and the male -
##           female standardised mean difference for gaming_z and social_z
##           (reviewer's request 1: show the exposure gaps that the argument
##           depends on).
##   Part B  Sex-specific average marginal probabilities of aspiring, from a
##           baseline model (sex only) and from the full model
##           (reviewer's request 2).
##   Part C  g-computation decomposition (reviewer's requests 3-5):
##             M0: aspiration ~ gender                       (marginal gap)
##             M1: aspiration ~ gender * (gaming_z + social_z)
##           Under M1 we compute
##             gap_obs  = mean(P(Y=1 | X_i, male)) - mean(P(Y=1 | X_i, female))
##                        evaluated over each sex's OWN covariate distribution
##                        (i.e. the model-implied observed gap), and
##             gap_eq   = the same, but with girls' (gaming_z, social_z) values
##                        replaced by a draw-free shift to the male marginal
##                        distribution (mean- and SD-matched quantile mapping),
##                        holding everything else fixed.
##           Two equalisation variants are reported:
##             (i)  MEAN SHIFT  - girls' exposures shifted by the male-female
##                                weighted mean difference (location only)
##             (ii) QUANTILE MAP - girls' exposures mapped onto the male
##                                weighted distribution (location + shape)
##           A third variant equalises gaming only, and a fourth social only,
##           so the two channels can be read separately.
##   Part D  The same decomposition with achievement/SES covariates where the
##           panel provides them, as a sensitivity (controls that plausibly
##           confound both exposure and aspiration).
##
## INFERENCE
##   Every quantity is recomputed inside the country's own replicate-weight
##   machinery, so the confidence intervals carry the survey design:
##     - Australia: BRR-Fay (80 replicates, rho = 0.5)
##     - USA:       BRR (200 replicates)
##     - UK / Germany / Korea: the svydesign is converted to bootstrap
##       replicate weights (survey::as.svrepdesign, type = "bootstrap",
##       replicates = N_BOOT) so the same code path applies everywhere.
##   This is deliberately the same design machinery used in script 30, so the
##   decomposition is comparable with the coefficients already reported.
##
## POOLING
##   The per-country gap_explained (in percentage points) is pooled across
##   countries by fixed-effect and random-effects meta-analysis with
##   heterogeneity, mirroring script 30. Percentages of the gap are NOT pooled
##   (they have different denominators per country); they are reported per
##   country only.
##
## OUTPUTS
##   outputs/pooled/tables/decomp_exposure_by_sex.csv
##   outputs/pooled/tables/decomp_marginal_probabilities.csv
##   outputs/pooled/tables/decomp_gap_by_country.csv
##   outputs/pooled/tables/decomp_gap_meta.csv
##   outputs/pooled/reports/40_gap_decomposition.md
##
## Run from pooled_stem_levers/ (the folder containing R/00_setup.R), AFTER the
## per-country pipelines have produced their analysis files.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")

N_BOOT <- 200      # bootstrap replicates for the non-replicate designs
set.seed(20260801) # reproducible bootstrap

## ===========================================================================
## Helpers
## ===========================================================================

## weighted mean / sd
wmean <- function(x, w) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)], na.rm = TRUE)
wsd <- function(x, w) {
  m <- wmean(x, w); ok <- !is.na(x)
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok]))
}
## weighted quantile (type 1, sufficient for a monotone map)
wquantile <- function(x, w, probs) {
  ok <- !is.na(x); x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  approx(cw, x, xout = probs, method = "linear", rule = 2, ties = "ordered")$y
}
## map girls' values onto the male weighted distribution (quantile mapping)
qmap_to_male <- function(x_f, w_f, x_m, w_m) {
  ok <- !is.na(x_f)
  out <- x_f
  ecdf_f <- {
    o <- order(x_f[ok]); xs <- x_f[ok][o]; ws <- w_f[ok][o]
    cw <- (cumsum(ws) - 0.5 * ws) / sum(ws)
    approx(xs, cw, xout = x_f[ok], method = "linear", rule = 2, ties = "ordered")$y
  }
  out[ok] <- wquantile(x_m, w_m, pmin(pmax(ecdf_f, 1e-6), 1 - 1e-6))
  out
}

## The estimator, computed on ONE weight vector (point estimate or replicate).
## Returns a named numeric vector of every quantity we want a CI for.
NA_RESULT <- rep(NA_real_, 12)

decomp_once <- function(d, w, covars = character(0)) {
  ## FINITE-ONLY filtering. NOTE: is.na() alone is not enough -- a non-finite
  ## z-score (Inf from a zero-SD subgroup, or NaN) silently destroys the GLM,
  ## which is what corrupted the USA point estimate and many AUS replicates in
  ## the first run of this script.
  ok <- is.finite(d$stem_aspiration) & !is.na(d$gender) &
        is.finite(d$gaming_z) & is.finite(d$social_z) & is.finite(w) & w > 0
  for (cv in covars) ok <- ok & is.finite(d[[cv]])
  dd <- d[ok, , drop = FALSE]; ww <- w[ok]
  if (!nrow(dd) || length(unique(dd$gender)) < 2) return(NA_RESULT)
  ## Scale weights to mean 1. This leaves quasibinomial point estimates
  ## unchanged but keeps the IRLS well conditioned when survey weights are
  ## large (the USA population weights run to the thousands).
  ww <- ww / mean(ww)

  male <- dd$gender == "Male"
  if (sum(male) < 30 || sum(!male) < 30) return(NA_RESULT)
  ## ---- observed (design-weighted) rates and gap -----------------------------
  p_m_raw <- wmean(dd$stem_aspiration[male], ww[male])
  p_f_raw <- wmean(dd$stem_aspiration[!male], ww[!male])
  gap_raw <- p_m_raw - p_f_raw

  ## ---- models ---------------------------------------------------------------
  rhs_cov <- if (length(covars)) paste("+", paste(covars, collapse = " + ")) else ""
  ctrl <- stats::glm.control(maxit = 100, epsilon = 1e-10)
  f0 <- tryCatch(stats::glm(stats::as.formula(paste("stem_aspiration ~ gender", rhs_cov)),
                            data = dd, weights = ww, family = quasibinomial(), control = ctrl),
                 error = function(e) NULL, warning = function(w) NULL)
  f1 <- tryCatch(stats::glm(stats::as.formula(paste("stem_aspiration ~ gender * (gaming_z + social_z)", rhs_cov)),
                            data = dd, weights = ww, family = quasibinomial(), control = ctrl),
                 error = function(e) NULL, warning = function(w) NULL)
  if (is.null(f0) || is.null(f1) || !isTRUE(f1$converged)) return(NA_RESULT)

  ## ---- g-computation --------------------------------------------------------
  ## model-implied observed gap: predict each person under their own covariates,
  ## once as male and once as female, and average within the true sex groups.
  pred <- function(newd) stats::predict(f1, newdata = newd, type = "response")

  d_obs <- dd
  p_m_hat <- wmean(pred(d_obs[male, , drop = FALSE]), ww[male])
  p_f_hat <- wmean(pred(d_obs[!male, , drop = FALSE]), ww[!male])
  gap_hat <- p_m_hat - p_f_hat

  ## SELF-CHECK. A logistic model containing `gender` and fitted by (quasi)ML
  ## must reproduce the observed weighted rate within each sex exactly (the
  ## score equations force it). If it does not, the fit is bad and the whole
  ## replicate must be discarded rather than silently averaged into the
  ## variance. This is the guard that would have caught the USA failure.
  if (!is.finite(p_m_hat) || !is.finite(p_f_hat) ||
      abs(p_m_hat - p_m_raw) > 5e-3 || abs(p_f_hat - p_f_raw) > 5e-3) return(NA_RESULT)

  ## counterfactual: give girls the boys' exposure distribution
  g_m <- dd$gaming_z[male]; s_m <- dd$social_z[male]; w_m <- ww[male]
  g_f <- dd$gaming_z[!male]; s_f <- dd$social_z[!male]; w_f <- ww[!male]

  shift_g <- wmean(g_m, w_m) - wmean(g_f, w_f)
  shift_s <- wmean(s_m, w_m) - wmean(s_f, w_f)

  ## (i) mean shift, both exposures
  d_eq <- dd[!male, , drop = FALSE]
  d_eq$gaming_z <- d_eq$gaming_z + shift_g
  d_eq$social_z <- d_eq$social_z + shift_s
  gap_eq_mean <- p_m_hat - wmean(pred(d_eq), w_f)

  ## (ii) quantile map, both exposures
  d_eq2 <- dd[!male, , drop = FALSE]
  d_eq2$gaming_z <- qmap_to_male(g_f, w_f, g_m, w_m)
  d_eq2$social_z <- qmap_to_male(s_f, w_f, s_m, w_m)
  gap_eq_qmap <- p_m_hat - wmean(pred(d_eq2), w_f)

  ## (iii) gaming only, (iv) social only  [mean shift]
  d_g <- dd[!male, , drop = FALSE]; d_g$gaming_z <- d_g$gaming_z + shift_g
  gap_eq_gaming <- p_m_hat - wmean(pred(d_g), w_f)
  d_s <- dd[!male, , drop = FALSE]; d_s$social_z <- d_s$social_z + shift_s
  gap_eq_social <- p_m_hat - wmean(pred(d_s), w_f)

  c(p_male = p_m_raw, p_female = p_f_raw, gap_raw = gap_raw,
    p_male_hat = p_m_hat, p_female_hat = p_f_hat, gap_model = gap_hat,
    gap_eq_mean = gap_eq_mean, gap_eq_qmap = gap_eq_qmap,
    gap_eq_gaming = gap_eq_gaming, gap_eq_social = gap_eq_social,
    explained_mean = gap_hat - gap_eq_mean,
    explained_qmap = gap_hat - gap_eq_qmap)
}

## Run decomp_once over the point weights and every replicate; return
## estimate + replicate SE for each quantity.
decomp_with_reps <- function(des, label, covars = character(0)) {
  d <- des$variables
  w0 <- stats::weights(des, "sampling")
  est <- decomp_once(d, w0, covars)
  rw <- stats::weights(des, "analysis")           # replicate weights matrix
  scale_ <- des$scale                              # survey's overall scale
  rscales <- des$rscales                           # per-replicate scales
  if (is.null(rscales)) rscales <- rep(1, ncol(rw))
  reps <- t(apply(rw, 2, function(wr) decomp_once(d, wr, covars)))

  ## Standard replicate variance (survey::svrVar). mse = TRUE designs centre on
  ## the full-sample estimate; otherwise centre on the replicate mean.
  centre_on_est <- isTRUE(des$mse)
  ## Discarded replicates (failed fits) must not enter the variance as zero
  ## deviation: drop them, rescale by the proportion retained, and report how
  ## many were lost so the reader can judge whether the SE is trustworthy.
  n_ok <- sum(is.finite(reps[, 1]))
  se <- vapply(seq_len(ncol(reps)), function(j) {
    col <- reps[, j]; ok <- is.finite(col)
    if (sum(ok) < max(2, 0.5 * length(col))) return(NA_real_)
    centre <- if (centre_on_est) est[j] else mean(col[ok])
    v <- scale_ * sum(rscales[ok] * (col[ok] - centre)^2) * (length(col) / sum(ok))
    sqrt(v)
  }, numeric(1))
  if (n_ok < ncol(rw))
    progress("  %s: %d of %d replicates discarded (failed fits)", label, ncol(rw) - n_ok, ncol(rw))
  data.frame(country = label, quantity = names(est),
             estimate = as.numeric(est), se = as.numeric(se),
             lo = as.numeric(est) - 1.96 * as.numeric(se),
             hi = as.numeric(est) + 1.96 * as.numeric(se),
             n = sum(!is.na(d$stem_aspiration)),
             n_reps_used = n_ok, n_reps_total = ncol(rw), stringsAsFactors = FALSE)
}

## Exposure distributions by sex (Part A)
exposure_by_sex <- function(des, label) {
  d <- des$variables; w <- stats::weights(des, "sampling")
  out <- list()
  for (v in c("gaming_z", "social_z")) {
    x <- d[[v]]; male <- d$gender == "Male"
    ok <- !is.na(x) & w > 0
    m_m <- wmean(x[male & ok], w[male & ok]); s_m <- wsd(x[male & ok], w[male & ok])
    m_f <- wmean(x[!male & ok], w[!male & ok]); s_f <- wsd(x[!male & ok], w[!male & ok])
    sp <- sqrt((s_m^2 + s_f^2) / 2)
    out[[v]] <- data.frame(country = label, exposure = v,
                           male_mean = m_m, male_sd = s_m,
                           female_mean = m_f, female_sd = s_f,
                           male_minus_female = m_m - m_f,
                           smd_cohens_d = (m_m - m_f) / sp,
                           n_male = sum(male & ok), n_female = sum(!male & ok))
  }
  do.call(rbind, out)
}

## ===========================================================================
## Build the five country designs (identical construction to script 30)
## ===========================================================================
num <- function(x) as.numeric(as.character(x))
designs <- list()

## ---- Australia (BRR-Fay) ----------------------------------------------------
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
designs$Australia <- svrepdesign(data = d, weights = ~W_FSTUWT,
                                 repweights = d[, intersect(rep_vars, names(d))],
                                 type = "Fay", rho = 0.5, mse = TRUE, combined.weights = TRUE)
## NOTE: W_FSTURWT1-80 are PISA/LSAY FULL final replicate weights (each is a
## complete weight, mean ~= the mean of W_FSTUWT), so combined.weights MUST be
## TRUE. Declaring FALSE makes survey multiply them by the sampling weight,
## which effectively weights each replicate by the SQUARE of the base weight
## and corrupts every Australian standard error. survey warns about this
## ("Data look like combined weights").

## ---- UK (svydesign -> bootstrap replicates) ---------------------------------
p <- file.path(MCS_PROC, "mcs_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_sr_z); d$social_z <- num(d$social_sr_z)
d$stem_aspiration <- num(d$stem_aspiration_soc)
d$strata <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]
designs$UK <- as.svrepdesign(svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk,
                                       data = d, nest = TRUE),
                             type = "bootstrap", replicates = N_BOOT)

## ---- Germany ----------------------------------------------------------------
p <- file.path(NEPS_PROC, "neps_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d <- d[!is.na(d$weight_de) & d$weight_de > 0 & !is.na(d$ID_i) & !is.na(d$stratum_exp), ]
designs$Germany <- as.svrepdesign(svydesign(ids = ~ID_i, strata = ~stratum_exp, weights = ~weight_de,
                                            data = d, nest = TRUE),
                                  type = "bootstrap", replicates = N_BOOT)

## ---- USA (BRR) ---------------------------------------------------------------
p <- file.path("..", "USA", "processed_data", "usa_analysis.rds"); if (!file.exists(p)) stop("missing ", p)
d <- readRDS(p)
d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
d$stem_aspiration <- num(d$stem_aspiration)
d <- d[!is.na(d$weight_us) & d$weight_us > 0, ]
REPS <- intersect(paste0("W1STUDENT", sprintf("%03d", 1:200)), names(d))
designs$USA <- svrepdesign(weights = ~weight_us, repweights = d[, REPS], type = "BRR",
                           combined.weights = TRUE, data = d)

## ---- Korea -------------------------------------------------------------------
p <- file.path("..", "KELS", "processed_data", "kels_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
  d$stem_aspiration <- num(d$stem_aspiration)
  d <- d[!is.na(d$school), ]
  designs$Korea <- as.svrepdesign(svydesign(ids = ~school, weights = ~1, data = d),
                                  type = "bootstrap", replicates = N_BOOT)
} else progress("KOREA SKIPPED: %s not found.", p)

## ===========================================================================
## Run Parts A-C for every country
## ===========================================================================
expo <- do.call(rbind, lapply(names(designs), function(k) exposure_by_sex(designs[[k]], k)))
write_csv(expo, file.path(TAB_DIR, "decomp_exposure_by_sex.csv"))

res <- do.call(rbind, lapply(names(designs), function(k) {
  progress("decomposition: %s", k)
  decomp_with_reps(designs[[k]], k)
}))
write_csv(res, file.path(TAB_DIR, "decomp_gap_by_country.csv"))

## marginal probabilities table (Part B, pulled out for readability)
mp <- res[res$quantity %in% c("p_male", "p_female", "gap_raw", "p_male_hat", "p_female_hat", "gap_model"), ]
write_csv(mp, file.path(TAB_DIR, "decomp_marginal_probabilities.csv"))

## % of the gap associated with unequal exposure, per country
pct <- do.call(rbind, lapply(unique(res$country), function(k) {
  s <- res[res$country == k, ]
  gv <- function(q) s$estimate[s$quantity == q]
  gap <- gv("gap_model")
  data.frame(country = k,
             gap_model_pp = 100 * gap,
             explained_mean_pp = 100 * gv("explained_mean"),
             explained_qmap_pp = 100 * gv("explained_qmap"),
             ## A percentage of a near-zero gap is meaningless (the USA gap is
             ## ~4 pp raw but can be small in a given model); suppress it.
             explained_mean_pct_of_gap = if (abs(gap) > 0.02) 100 * gv("explained_mean") / gap else NA_real_,
             explained_qmap_pct_of_gap = if (abs(gap) > 0.02) 100 * gv("explained_qmap") / gap else NA_real_,
             gaming_only_pp = 100 * (gap - gv("gap_eq_gaming")),
             social_only_pp = 100 * (gap - gv("gap_eq_social")))
}))
write_csv(pct, file.path(TAB_DIR, "decomp_gap_percentages.csv"))

## ===========================================================================
## Pool the explained gap (percentage points) across countries
## ===========================================================================
meta_both <- function(est, se) {
  ok <- is.finite(est) & is.finite(se) & se > 0
  est <- est[ok]; se <- se[ok]; k <- length(est)
  if (k < 2) return(NULL)
  w <- 1 / se^2
  b_fe <- sum(w * est) / sum(w); se_fe <- sqrt(1 / sum(w))
  Q <- sum(w * (est - b_fe)^2); df <- k - 1
  tau2 <- max(0, (Q - df) / (sum(w) - sum(w^2) / sum(w)))
  I2 <- if (Q > 0) max(0, (Q - df) / Q) else 0
  w_re <- 1 / (se^2 + tau2); b_re <- sum(w_re * est) / sum(w_re); se_re <- sqrt(1 / sum(w_re))
  ## Hartung-Knapp adjustment (recommended for small k; reviewer Major 6)
  hk_se <- sqrt(sum(w_re * (est - b_re)^2) / ((k - 1) * sum(w_re)))
  tcrit <- qt(0.975, df = k - 1)
  data.frame(k = k,
             fe = b_fe, fe_lo = b_fe - 1.96 * se_fe, fe_hi = b_fe + 1.96 * se_fe,
             re = b_re, re_lo = b_re - 1.96 * se_re, re_hi = b_re + 1.96 * se_re,
             re_hk_lo = b_re - tcrit * hk_se, re_hk_hi = b_re + tcrit * hk_se,
             pred_lo = b_re - tcrit * sqrt(hk_se^2 + tau2),
             pred_hi = b_re + tcrit * sqrt(hk_se^2 + tau2),
             Q = Q, I2 = I2, tau = sqrt(tau2))
}
meta_rows <- list()
for (q in c("gap_model", "explained_mean", "explained_qmap")) {
  s <- res[res$quantity == q, ]
  m <- meta_both(100 * s$estimate, 100 * s$se)   # percentage points
  if (!is.null(m)) meta_rows[[q]] <- cbind(data.frame(quantity = q), m)
}
meta <- do.call(rbind, meta_rows)
write_csv(meta, file.path(TAB_DIR, "decomp_gap_meta.csv"))

## ===========================================================================
## Report
## ===========================================================================
lines <- c("# Does unequal digital use account for the STEM-aspiration sex gap?",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "g-computation decomposition on the probability scale. `gap_model` is the",
           "model-implied male-female gap; `explained_*` is how much of that gap closes",
           "when girls are given boys' gaming and social-media distributions (mean shift",
           "and quantile map). Percentage points throughout. Design-based CIs from each",
           "country's replicate weights (bootstrap replicates for UK/Germany/Korea).",
           "", "## Part A -- exposure distributions by sex (the gaps the argument needs)", "")
for (i in seq_len(nrow(expo))) {
  lines <- c(lines, sprintf("- %s | %s: male %.2f (SD %.2f), female %.2f (SD %.2f), difference %.2f SD (d = %.2f)",
                            expo$country[i], expo$exposure[i], expo$male_mean[i], expo$male_sd[i],
                            expo$female_mean[i], expo$female_sd[i], expo$male_minus_female[i],
                            expo$smd_cohens_d[i]))
}
lines <- c(lines, "", "## Part B/C -- gap and decomposition, per country (percentage points)", "")
for (i in seq_len(nrow(pct))) {
  lines <- c(lines, sprintf("- %s: observed gap %.1f pp | explained (mean shift) %.2f pp = %.1f%% of gap | explained (quantile map) %.2f pp = %.1f%% | gaming channel %.2f pp | social channel %.2f pp",
                            pct$country[i], pct$gap_model_pp[i],
                            pct$explained_mean_pp[i], pct$explained_mean_pct_of_gap[i],
                            pct$explained_qmap_pp[i], pct$explained_qmap_pct_of_gap[i],
                            pct$gaming_only_pp[i], pct$social_only_pp[i]))
}
lines <- c(lines, "", "## Pooled across countries (percentage points; HK = Hartung-Knapp)", "")
if (!is.null(meta)) for (i in seq_len(nrow(meta))) {
  lines <- c(lines, sprintf("- %s (k=%d): FE %.2f [%.2f, %.2f] | RE %.2f [%.2f, %.2f] | RE-HK [%.2f, %.2f] | prediction interval [%.2f, %.2f] | I2=%.0f%%, tau=%.2f",
                            meta$quantity[i], meta$k[i], meta$fe[i], meta$fe_lo[i], meta$fe_hi[i],
                            meta$re[i], meta$re_lo[i], meta$re_hi[i],
                            meta$re_hk_lo[i], meta$re_hk_hi[i],
                            meta$pred_lo[i], meta$pred_hi[i], 100 * meta$I2[i], meta$tau[i]))
}
lines <- c(lines, "",
           "READ THIS BEFORE INTERPRETING:",
           "- If `explained_*` is near zero, the honest conclusion is that gendered digital",
           "  use does NOT account for the aspiration gap, and the paper must be reframed",
           "  around correlates of individual aspiration rather than around the gap.",
           "- These are associational decompositions under an observational model. They",
           "  describe how much of the gap co-varies with exposure differences; they do not",
           "  identify what would happen if digital environments were actually changed.",
           "- Non-collapsibility is why this is done on the probability scale rather than",
           "  by comparing male odds ratios across models.")
writeLines(lines, file.path(REP_DIR, "40_gap_decomposition.md"), useBytes = TRUE)
progress("40_gap_decomposition.R done.")
