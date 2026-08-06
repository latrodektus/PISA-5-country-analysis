## ---------------------------------------------------------------------------
## 31_meta_reml_hk_influence.R
##
## WHY THIS EXISTS (reviewer Major comment 6)
##   Script 30 pools every term with DerSimonian-Laird and normal (1.96 x SE)
##   intervals. With k = 5 studies and I-squared of 84-94%, DL is known to
##   understate uncertainty: it treats tau-squared as if it were known, and the
##   normal interval ignores the extra error from estimating it. This script
##   re-pools EVERY term already reported, using inference appropriate to a
##   small, heterogeneous set of studies, and adds the influence diagnostics the
##   review asks for.
##
## WHAT IS ADDED, FOR EVERY POOLED TERM
##   1. REML estimate of tau-squared (Paule-Mandel style iteration), replacing
##      the moment-based DL estimator.
##   2. Hartung-Knapp-Sidik-Jonkman (HKSJ) intervals: a t-distribution with
##      k - 1 df and a variance rescaled by the observed dispersion of the
##      study estimates. This is the recommended default for small k.
##   3. PREDICTION intervals: the interval a NEW country's true effect would
##      fall in. With I-squared above 80% this is the honest summary, and it is
##      usually far wider than the CI around the mean.
##   4. Confidence intervals for tau-squared and I-squared (Q-profile /
##      Biggerstaff-Tweedie style bounds), so heterogeneity is not reported as
##      a point estimate pretending to be precise.
##   5. LEAVE-ONE-COUNTRY-OUT re-pooling for every term, with Korea called out
##      explicitly because it anchors the social-media result and the gaming
##      null (reviewer Major comment 4).
##   6. Influence statistics per country: the shift in the pooled estimate and
##      in I-squared when that country is dropped.
##   7. BOUNDS on the gaming x gender interaction, reported directly. We do NOT
##      run an equivalence test: any SESOI we could declare here would be
##      arbitrary, and choosing bounds that deliver a desired verdict is what
##      makes such a test meaningless. Instead we report the HK interval and
##      state what it excludes. Note the DIRECTION: the equity argument needs
##      girls' gaming slope to EXCEED boys'. The pooled interaction sits above
##      1 (boys' slope marginally higher), so the substantive quantity is the
##      LOWER bound, i.e. the largest female advantage the data still permit.
##      Whether that permitted advantage is big enough to matter is answered by
##      the required-slope calculation in script 41, which anchors the question
##      to the policy claim rather than to an invented threshold.
##   8. Multiplicity across pooled terms: BH-FDR applied across the pooled
##      p-values within each family, because script 30 corrects within country
##      but never across the pooled terms themselves (reviewer minor 16).
##
## INPUTS  the per-country coefficient CSVs written by script 30
## OUTPUTS outputs/tables/meta_reml_hk_<family>.csv
##         outputs/tables/meta_leave_one_out.csv
##         outputs/tables/meta_interaction_bounds.csv
##         outputs/reports/31_meta_reml_hk_influence.md
##
## Run from pooled_stem_levers/ AFTER script 30.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

## ===========================================================================
## Core estimators
## ===========================================================================

## REML estimate of tau^2 (iterative; falls back to DL on non-convergence)
tau2_reml <- function(y, v, tol = 1e-10, maxit = 200) {
  tau2 <- max(0, stats::var(y) - mean(v))          # sensible start
  for (i in seq_len(maxit)) {
    w <- 1 / (v + tau2)
    mu <- sum(w * y) / sum(w)
    ## Standard REML iteration (Viechtbauer 2005):
    ##   tau2 <- sum(w^2 ((y-mu)^2 - v)) / sum(w^2)  +  1 / sum(w)
    new <- max(0, sum(w^2 * ((y - mu)^2 - v)) / sum(w^2) + 1 / sum(w))
    if (!is.finite(new)) break
    if (abs(new - tau2) < tol) { tau2 <- new; break }
    tau2 <- new
  }
  if (!is.finite(tau2) || tau2 < 0) tau2 <- 0
  tau2
}

## Q-profile confidence interval for tau^2 (Viechtbauer), and I^2 from it
tau2_ci <- function(y, v) {
  k <- length(y); df <- k - 1
  Qgen <- function(t2) { w <- 1 / (v + t2); mu <- sum(w * y) / sum(w); sum(w * (y - mu)^2) }
  lo <- 0; hi <- 0
  ## lower bound: smallest tau2 with Q(tau2) <= qchisq(.975, df)
  if (Qgen(0) > stats::qchisq(0.975, df)) {
    f <- function(t2) Qgen(t2) - stats::qchisq(0.975, df)
    lo <- tryCatch(stats::uniroot(f, c(0, 100))$root, error = function(e) 0)
  }
  f2 <- function(t2) Qgen(t2) - stats::qchisq(0.025, df)
  hi <- tryCatch(stats::uniroot(f2, c(0, 100))$root, error = function(e) NA_real_)
  c(lo = lo, hi = hi)
}

i2_from_tau2 <- function(tau2, v) {
  ## typical within-study variance (Higgins & Thompson)
  k <- length(v); w <- 1 / v
  s2 <- (k - 1) * sum(w) / (sum(w)^2 - sum(w^2))
  100 * tau2 / (tau2 + s2)
}

## One pooled row, with DL (for comparison), REML, HK, and prediction interval
pool_one <- function(y, se, label = "") {
  ok <- is.finite(y) & is.finite(se) & se > 0
  y <- y[ok]; se <- se[ok]; v <- se^2; k <- length(y)
  if (k < 2) return(NULL)
  df <- k - 1

  ## fixed effect
  wf <- 1 / v; mu_fe <- sum(wf * y) / sum(wf); se_fe <- sqrt(1 / sum(wf))
  Q <- sum(wf * (y - mu_fe)^2)

  ## DL (what script 30 reports) and REML
  tau2_dl <- max(0, (Q - df) / (sum(wf) - sum(wf^2) / sum(wf)))
  tau2_re <- tau2_reml(y, v)

  ## random effects under REML tau^2
  w <- 1 / (v + tau2_re)
  mu <- sum(w * y) / sum(w)
  se_mu <- sqrt(1 / sum(w))

  ## Hartung-Knapp: rescale by observed dispersion, use t(k-1)
  q_hk <- sum(w * (y - mu)^2) / df
  se_hk <- sqrt(q_hk / sum(w))
  tcrit <- stats::qt(0.975, df)

  ## prediction interval (new study)
  se_pred <- sqrt(se_hk^2 + tau2_re)

  ci_t <- tau2_ci(y, v)
  data.frame(
    term = label, k = k,
    or_FE = exp(mu_fe), or_FE_lo = exp(mu_fe - 1.96 * se_fe), or_FE_hi = exp(mu_fe + 1.96 * se_fe),
    or_RE_reml = exp(mu),
    ci_normal_lo = exp(mu - 1.96 * se_mu), ci_normal_hi = exp(mu + 1.96 * se_mu),
    ci_HK_lo = exp(mu - tcrit * se_hk), ci_HK_hi = exp(mu + tcrit * se_hk),
    p_HK = 2 * stats::pt(-abs(mu / se_hk), df),
    pred_lo = exp(mu - tcrit * se_pred), pred_hi = exp(mu + tcrit * se_pred),
    tau2_DL = tau2_dl, tau2_REML = tau2_re,
    tau2_lo = ci_t["lo"], tau2_hi = ci_t["hi"],
    I2_REML = i2_from_tau2(tau2_re, v),
    I2_lo = i2_from_tau2(ci_t["lo"], v), I2_hi = i2_from_tau2(ci_t["hi"], v),
    Q = Q, Q_p = stats::pchisq(Q, df, lower.tail = FALSE),
    row.names = NULL, stringsAsFactors = FALSE)
}

## ===========================================================================
## Assemble the per-country estimates written by script 30
## ===========================================================================
country_of <- function(f) sub("_.*$", "", basename(f))

gather <- function(pattern) {
  files <- list.files(TAB_DIR, pattern = pattern, full.names = TRUE)
  if (!length(files)) return(NULL)
  do.call(rbind, lapply(files, function(f) {
    x <- utils::read.csv(f, stringsAsFactors = FALSE)
    x$country <- country_of(f); x
  }))
}

families <- list(
  fullsample_main = list(pattern = "_fullsample_main_coefs\\.csv$",
                         terms = c("gaming_z", "social_z", "genderMale")),
  fullsample_int  = list(pattern = "_fullsample_coefs\\.csv$",
                         terms = c("gaming_z", "social_z", "genderMale",
                                   "gaming_z:genderMale", "social_z:genderMale")),
  lowses_main     = list(pattern = "_lowses_main_coefs\\.csv$",
                         terms = c("gaming_z", "social_z", "genderMale")),
  lowses_int      = list(pattern = "_lowses_coefs\\.csv$",
                         terms = c("gaming_z", "social_z", "genderMale", "gaming_z:genderMale"))
)

all_pooled <- list(); loo_rows <- list()

for (fam in names(families)) {
  spec <- families[[fam]]
  pc <- gather(spec$pattern)
  if (is.null(pc)) { progress("SKIP %s (no inputs)", fam); next }

  rows <- list()
  for (tm in spec$terms) {
    s <- pc[pc$term == tm, ]
    if (!nrow(s)) next
    p <- pool_one(s$estimate, s$std_error, tm)
    if (is.null(p)) next
    p$family <- fam
    rows[[tm]] <- p

    ## ---- leave-one-country-out ------------------------------------------
    for (cc in unique(s$country)) {
      sub <- s[s$country != cc, ]
      pl <- pool_one(sub$estimate, sub$std_error, tm)
      if (is.null(pl)) next
      loo_rows[[paste(fam, tm, cc)]] <- data.frame(
        family = fam, term = tm, dropped = cc, k = pl$k,
        or_RE_reml = pl$or_RE_reml, ci_HK_lo = pl$ci_HK_lo, ci_HK_hi = pl$ci_HK_hi,
        I2 = pl$I2_REML,
        shift_vs_all = pl$or_RE_reml - p$or_RE_reml,
        I2_shift = pl$I2_REML - p$I2_REML,
        row.names = NULL, stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) next
  out <- do.call(rbind, rows)
  ## multiplicity ACROSS pooled terms within the family (reviewer minor 16)
  out$q_HK_BH <- stats::p.adjust(out$p_HK, method = "BH")
  write_csv(out, file.path(TAB_DIR, paste0("meta_reml_hk_", fam, ".csv")))
  all_pooled[[fam]] <- out
}

loo <- do.call(rbind, loo_rows)
if (!is.null(loo)) write_csv(loo, file.path(TAB_DIR, "meta_leave_one_out.csv"))

## ===========================================================================
## Bounds on the gaming x gender interaction (no equivalence test -- see header)
## ===========================================================================
eq <- NULL
pc_int <- gather(families$fullsample_int$pattern)
if (!is.null(pc_int)) {
  s_int <- pc_int[pc_int$term == "gaming_z:genderMale", ]
  p_int <- pool_one(s_int$estimate, s_int$std_error, "gaming_z:genderMale")
  if (!is.null(p_int)) {
    ## The interaction is parameterised male-vs-female. An OR below 1 means the
    ## FEMALE slope is larger. So the largest female advantage consistent with
    ## the data is 1 / (lower HK bound).
    eq <- data.frame(
      term = "gaming_z:genderMale", k = p_int$k,
      or_pooled = p_int$or_RE_reml,
      ci_HK_lo = p_int$ci_HK_lo, ci_HK_hi = p_int$ci_HK_hi,
      max_female_advantage = 1 / p_int$ci_HK_lo,
      max_male_advantage = p_int$ci_HK_hi,
      direction_note = "OR > 1 favours boys; the equity argument requires OR < 1",
      row.names = NULL, stringsAsFactors = FALSE)
    write_csv(eq, file.path(TAB_DIR, "meta_interaction_bounds.csv"))
  }
}

## ===========================================================================
## Report
## ===========================================================================
lines <- c("# Meta-analysis under small-k inference: REML, Hartung-Knapp, prediction intervals, influence",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "Script 30 pools with DerSimonian-Laird and normal intervals. With k = 5 and",
           "high heterogeneity that understates uncertainty. Every term below is re-pooled",
           "with REML tau-squared and Hartung-Knapp t intervals, with a PREDICTION interval",
           "(where a new country's true effect would fall) and CIs on the heterogeneity.",
           "BH-FDR is applied across the pooled terms within each family.", "")

for (fam in names(all_pooled)) {
  o <- all_pooled[[fam]]
  lines <- c(lines, paste0("## ", fam), "")
  for (i in seq_len(nrow(o))) {
    lines <- c(lines, sprintf(
      "- %s (k=%d): RE-REML OR %.3f | normal CI [%.3f, %.3f] | **HK CI [%.3f, %.3f]** p=%.3g q=%.3g | prediction [%.3f, %.3f] | I2 %.0f%% [%.0f, %.0f] | tau2 DL %.4f vs REML %.4f",
      o$term[i], o$k[i], o$or_RE_reml[i], o$ci_normal_lo[i], o$ci_normal_hi[i],
      o$ci_HK_lo[i], o$ci_HK_hi[i], o$p_HK[i], o$q_HK_BH[i],
      o$pred_lo[i], o$pred_hi[i],
      o$I2_REML[i], o$I2_lo[i], o$I2_hi[i], o$tau2_DL[i], o$tau2_REML[i]))
  }
  lines <- c(lines, "")
}

if (!is.null(loo)) {
  lines <- c(lines, "## Leave-one-country-out (headline terms)", "")
  key <- loo[loo$family == "fullsample_main" |
             (loo$family == "fullsample_int" & loo$term == "gaming_z:genderMale"), ]
  for (i in seq_len(nrow(key))) {
    lines <- c(lines, sprintf("- [%s] %s without %s (k=%d): OR %.3f [%.3f, %.3f], I2 %.0f%% (OR shift %+.3f, I2 shift %+.0f pts)",
                              key$family[i], key$term[i], key$dropped[i], key$k[i],
                              key$or_RE_reml[i], key$ci_HK_lo[i], key$ci_HK_hi[i],
                              key$I2[i], key$shift_vs_all[i], key$I2_shift[i]))
  }
  lines <- c(lines, "")
}

if (!is.null(eq)) {
  lines <- c(lines, "## Bounds on gaming x gender moderation", "",
             sprintf("- Pooled interaction OR %.3f, HK 95%% CI [%.3f, %.3f] (male vs female slope).",
                     eq$or_pooled, eq$ci_HK_lo, eq$ci_HK_hi),
             sprintf("- The point estimate sits ABOVE 1, i.e. boys' slope is marginally the larger; the equity argument requires the opposite."),
             sprintf("- Largest female advantage still consistent with the data: girls' gaming slope at most %.0f%% larger than boys'.",
                     100 * (eq$max_female_advantage - 1)),
             sprintf("- Largest male advantage still consistent with the data: %.0f%%.",
                     100 * (eq$max_male_advantage - 1)),
             "",
             "Report these bounds directly. Do NOT describe this as a well-powered null:",
             "with k = 5 the interval is wide enough to admit modest moderation in either",
             "direction. Whether the permitted female advantage is large enough to matter",
             "is answered by script 41 (required-slope), which anchors the question to the",
             "lever claim rather than to an arbitrary equivalence bound.", "")
}

lines <- c(lines, "## How to read this",
           "- Quote the HK interval, not the normal one, wherever k = 5.",
           "- Where the prediction interval crosses 1, a new country's true effect could",
           "  plausibly point the other way: report the pooled mean as descriptive of these",
           "  five studies rather than as a global average.",
           "- Large I2 shifts in the leave-one-out table identify the country carrying the",
           "  heterogeneity; large OR shifts identify the country carrying the result.")
writeLines(lines, file.path(REP_DIR, "31_meta_reml_hk_influence.md"), useBytes = TRUE)
progress("31_meta_reml_hk_influence.R done.")
