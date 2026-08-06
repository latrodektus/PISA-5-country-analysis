## =============================================================================
## 16_ind52_achievement_sensitivity.R  --  IS THE GAMING ASSOCIATION ACHIEVEMENT?
## =============================================================================
## WHY THIS EXISTS
##   Script 14 adjusts for sex and ESCS only. The obvious alternative reading of
##   its gaming and social-media associations is achievement: students who do
##   better in science and mathematics may both aspire to STEM and differ in how
##   they spend time online. This script re-fits the same models with academic
##   achievement added, so the paper can say whether the associations survive.
##
##   NOTE ON A PREVIOUS ERROR: script 14 declared an ACHIEVEMENT_ADJUST flag and
##   its report claimed the adjustment was "available", but the branch was never
##   implemented. That claim was wrong. This script is the actual analysis, and
##   the misleading line in script 14's report has been removed.
##
## PLAUSIBLE VALUES, DONE PROPERLY
##   PISA achievement is not a measured score but ten plausible values drawn from
##   a posterior. Using one PV understates uncertainty. Rubin's rules require:
##       point estimate  = mean of the ten PV-specific estimates
##       sampling var    = the (design-based) variance, averaged over PVs
##       imputation var  = (1 + 1/M) * variance BETWEEN the PV estimates
##       total var       = sampling var + imputation var
##   Running 80 replicate refits for each of ten PVs would mean 800 fits per
##   country per model. We use the standard economy: the ten PV point estimates
##   give the estimate and the imputation variance, and the 80 BRR-Fay replicate
##   refits are run on PV1 to give the sampling variance. That is 90 fits per
##   country rather than 800, and the sampling component is stable across PVs by
##   construction. The choice is stated here so a reader can audit it.
##
## MODELS (identical to script 14 plus achievement)
##   A1  aspiration ~ gaming_z * sex + social_z * sex + escs + sci_z
##   A2  aspiration ~ gaming_z + social_z + sex + escs + sci_z
##   with sci_z the within-economy standardised science plausible value. A math
##   variant is written alongside because the maths-gender stereotype is the
##   version most often invoked in the paradox literature.
##
## WHAT TO LOOK FOR
##   Compare the pooled gaming and social-media estimates against script 14's
##   unadjusted ones. If they attenuate to null, the associations are largely
##   achievement. If they hold, achievement is not the explanation. Either way
##   the answer belongs in the paper.
##
## OUTPUTS
##   outputs/tables/ind52_achievement_country_coefs.csv
##   outputs/tables/ind52_achievement_meta.csv
##   outputs/tables/ind52_achievement_comparison.csv   (adjusted vs unadjusted)
##   outputs/reports/16_ind52_achievement_sensitivity.md
##
## RUNTIME  ~51 economies x 90 fits x 2 models x 2 achievement domains.
##   Comparable to script 14. Set DOMAINS <- "scie" to halve it.
##
## Run from PISA-R/ after scripts 02 and 14.
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")
if (!exists("classify_occupation")) source(file.path("R", "00b_phase1b_helpers.R"))
if (!exists("pisa_by_country")) stop("pisa_by_country not found -- run the earlier phase-1 steps first.")
if (!exists("ict_audit")) stop("ict_audit not found -- run 02_ict_coverage_audit.R first.")

suppressPackageStartupMessages({ library(dplyr); library(EdSurvey) })

DOMAINS    <- c(science = PV_SCIENCE, maths = PV_MATH)   # set to just one to halve runtime
FAY_RHO    <- 0.5
GAMING_IT  <- "ic177q01ja"
SOCIAL_IT  <- "ic177q02ja"
OCC_VAR    <- "ocod3"
REP_PREFIX <- "w_fsturwt"
FOCAL      <- c("gaming_z", "social_z", "sexMale", "gaming_z:sexMale", "sexMale:social_z", "sci_z")

zscore <- function(x) { s <- stats::sd(x, na.rm = TRUE); if (!is.finite(s) || s == 0) return(rep(NA_real_, length(x))); (x - mean(x, na.rm = TRUE)) / s }

## Same fitting contract as script 14: weight travels as a column, formula is
## re-homed, errors (not warnings) are fatal.
fit_once <- function(d, w, formula) {
  d$.wt <- w / mean(w)
  environment(formula) <- environment()
  f <- tryCatch(suppressWarnings(
        stats::glm(formula, data = d, weights = .wt, family = quasibinomial(),
                   control = stats::glm.control(maxit = 100))),
       error = function(e) NULL)
  if (is.null(f) || !isTRUE(f$converged)) NULL else f
}

FORM_INT  <- stem_aspiration ~ gaming_z * sex + social_z * sex + escs + sci_z
FORM_MAIN <- stem_aspiration ~ gaming_z + social_z + sex + escs + sci_z

full_ict <- ict_audit %>% dplyr::filter(is_full_ict) %>% dplyr::pull(country) %>% unique()
progress("[16] Economies to model: %d | achievement domains: %s",
         length(full_ict), paste(names(DOMAINS), collapse = ", "))

rows <- list()

for (cc in full_ict) {
  esdf <- pisa_by_country[[cc]]
  if (is.null(esdf)) { progress("[16] %s: not in pisa_by_country, skipped", cc); next }
  cn <- tolower(colnames(esdf))
  reps <- grep(paste0("^", REP_PREFIX, "\\d+$"), cn, value = TRUE)
  if (length(reps) < 20) { progress("[16] %s: replicate weights missing, skipped", cc); next }

  for (dom in names(DOMAINS)) {
    pvs <- tryCatch(getPlausibleValue(DOMAINS[[dom]], esdf), error = function(e) character(0))
    pvs <- intersect(tolower(pvs), cn)
    if (length(pvs) < 2) { progress("[16] %s/%s: plausible values not found, skipped", cc, dom); next }

    need <- c(OCC_VAR, GENDER_VAR, ESCS_VAR, GAMING_IT, SOCIAL_IT, STU_WEIGHT)
    d <- tryCatch(getData(esdf, varnames = c(need, pvs, reps), dropOmittedLevels = FALSE,
                          defaultConditions = FALSE, addAttributes = FALSE),
                  error = function(e) NULL)
    if (is.null(d) || !nrow(d)) { progress("[16] %s/%s: getData failed, skipped", cc, dom); next }

    cl <- classify_occupation(d[[OCC_VAR]])
    d$stem_aspiration <- ifelse(is.na(cl), NA_real_, as.numeric(cl == "STEM"))
    d$gaming_z <- zscore(derive_ordinal_rank(d, GAMING_IT))
    d$social_z <- zscore(derive_ordinal_rank(d, SOCIAL_IT))
    d$sex  <- normalise_gender(d[[GENDER_VAR]])
    if (length(unique(stats::na.omit(d$sex))) < 2) {
      progress("[16] %s/%s: gender could not be normalised, skipped", cc, dom); next }
    d$sex  <- stats::relevel(factor(d$sex), ref = "Female")
    d$escs <- suppressWarnings(as.numeric(d[[ESCS_VAR]]))
    w0 <- suppressWarnings(as.numeric(d[[STU_WEIGHT]]))

    ## Counted per requirement for the same reason as script 14: a skip should
    ## name its cause rather than leave one to be reverse-engineered later.
    cond <- list(outcome_codeable = is.finite(d$stem_aspiration),
                 sex_known        = !is.na(d$sex),
                 gaming_present   = is.finite(d$gaming_z),
                 social_present   = is.finite(d$social_z),
                 escs_present     = is.finite(d$escs),
                 weight_positive  = is.finite(w0) & w0 > 0,
                 achievement_pv   = is.finite(suppressWarnings(as.numeric(d[[pvs[1]]]))))
    keep  <- Reduce(`&`, cond)
    n_pre <- length(keep)
    d <- d[keep, , drop = FALSE]; w0 <- w0[keep]
    if (nrow(d) < 300 || sum(d$stem_aspiration) < 30) {
      progress("[16] %s/%s: too few usable cases/events (n=%d of %d, events=%d), skipped",
               cc, dom, nrow(d), n_pre, sum(d$stem_aspiration))
      progress("[16]   surviving each requirement: %s",
               paste(sprintf("%s=%d", names(cond), vapply(cond, sum, integer(1))),
                     collapse = ", "))
      next }
    RW <- as.matrix(d[, reps, drop = FALSE]); storage.mode(RW) <- "double"

    for (spec in list(list(f = FORM_INT, tag = "interaction"), list(f = FORM_MAIN, tag = "main"))) {
      ## ---- (a) ten PV point estimates -> estimate + imputation variance ----
      pv_coefs <- list()
      for (pv in pvs) {
        d$sci_z <- zscore(suppressWarnings(as.numeric(d[[pv]])))
        fit <- fit_once(d, w0, spec$f)
        if (!is.null(fit)) pv_coefs[[pv]] <- stats::coef(fit)
      }
      if (length(pv_coefs) < 2) { progress("[16] %s/%s/%s: PV fits failed", cc, dom, spec$tag); next }
      nm <- Reduce(intersect, lapply(pv_coefs, names))
      M  <- length(pv_coefs)
      mat <- do.call(rbind, lapply(pv_coefs, function(x) x[nm]))
      est <- colMeans(mat)
      var_imp <- (1 + 1 / M) * apply(mat, 2, stats::var)

      ## ---- (b) BRR-Fay replicates on PV1 -> sampling variance --------------
      d$sci_z <- zscore(suppressWarnings(as.numeric(d[[pvs[1]]])))
      base <- fit_once(d, w0, spec$f)
      if (is.null(base)) { progress("[16] %s/%s/%s: PV1 base fit failed, model skipped", cc, dom, spec$tag); next }
      bc <- stats::coef(base)[nm]
      rep_mat <- matrix(NA_real_, nrow = length(nm), ncol = ncol(RW), dimnames = list(nm, NULL))
      for (r in seq_len(ncol(RW))) {
        fr <- fit_once(d, RW[, r], spec$f)
        if (is.null(fr)) next
        cr <- stats::coef(fr); common <- intersect(nm, names(cr))
        rep_mat[common, r] <- cr[common]
      }
      ok <- rowSums(!is.na(rep_mat))
      var_samp <- rowSums((rep_mat - bc)^2, na.rm = TRUE) / (ok * (1 - FAY_RHO)^2)
      var_samp[ok == 0] <- NA_real_
      ## A standard error built on few surviving replicates is not trustworthy:
      ## record the count and say so loudly rather than letting it pass.
      if (min(ok) < ncol(RW))
        progress("[16] %s/%s/%s: only %d-%d of %d replicates usable",
                 cc, dom, spec$tag, min(ok), max(ok), ncol(RW))

      se <- sqrt(var_samp + var_imp[nm])
      rows[[paste(cc, dom, spec$tag)]] <- data.frame(
        country = cc, domain = dom, model = spec$tag, term = nm,
        estimate = as.numeric(est[nm]), std_error = as.numeric(se),
        odds_ratio = exp(as.numeric(est[nm])),
        or_conf_low = exp(as.numeric(est[nm]) - 1.96 * as.numeric(se)),
        or_conf_high = exp(as.numeric(est[nm]) + 1.96 * as.numeric(se)),
        p_value = 2 * stats::pnorm(-abs(as.numeric(est[nm]) / as.numeric(se))),
        var_sampling = as.numeric(var_samp[nm]), var_imputation = as.numeric(var_imp[nm]),
        n_pv = M, n_reps_used = as.integer(ok[nm]), n_reps_total = ncol(RW),
        n = nrow(d), events = sum(d$stem_aspiration),
        row.names = NULL, stringsAsFactors = FALSE)
    }
    progress("[16] %s / %s done (n=%d)", cc, dom, nrow(d))
  }
}

coefs <- dplyr::bind_rows(rows)
readr::write_csv(coefs, file.path(TAB_DIR, "ind52_achievement_country_coefs.csv"))
progress("[16] Modelled %d economies.", dplyr::n_distinct(coefs$country))

## ---------------------------------------------------------------------------
## Meta-analysis (same estimators as scripts 14 and 31)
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
pool_one <- function(y, se, label, dom, mdl) {
  ok <- is.finite(y) & is.finite(se) & se > 0
  y <- y[ok]; se <- se[ok]; v <- se^2; k <- length(y); df <- k - 1
  if (k < 3) return(NULL)
  t2 <- tau2_reml(y, v); w <- 1 / (v + t2); mu <- sum(w * y) / sum(w)
  se_hk <- sqrt(sum(w * (y - mu)^2) / df / sum(w)); tcrit <- stats::qt(0.975, df)
  data.frame(domain = dom, model = mdl, term = label, k = k, or = exp(mu),
             ci_HK_lo = exp(mu - tcrit * se_hk), ci_HK_hi = exp(mu + tcrit * se_hk),
             p_HK = 2 * stats::pt(-abs(mu / se_hk), df),
             pred_lo = exp(mu - tcrit * sqrt(se_hk^2 + t2)),
             pred_hi = exp(mu + tcrit * sqrt(se_hk^2 + t2)),
             I2 = i2_from(t2, v), row.names = NULL, stringsAsFactors = FALSE)
}
meta_rows <- list()
for (dom in unique(coefs$domain)) for (mdl in unique(coefs$model)) {
  s <- coefs[coefs$domain == dom & coefs$model == mdl, ]
  for (tm in setdiff(unique(s$term), "(Intercept)")) {
    x <- s[s$term == tm, ]
    p <- pool_one(x$estimate, x$std_error, tm, dom, mdl)
    if (!is.null(p)) meta_rows[[paste(dom, mdl, tm)]] <- p
  }
}
meta <- dplyr::bind_rows(meta_rows)
if (nrow(meta)) meta$q_BH <- stats::p.adjust(meta$p_HK, method = "BH")
readr::write_csv(meta, file.path(TAB_DIR, "ind52_achievement_meta.csv"))

## ---------------------------------------------------------------------------
## Side-by-side with the unadjusted estimates from script 14
## ---------------------------------------------------------------------------
cmp <- NULL
unadj_path <- file.path(TAB_DIR, "ind52_meta.csv")
if (file.exists(unadj_path)) {
  un <- utils::read.csv(unadj_path, stringsAsFactors = FALSE)
  un <- un[, c("model", "term", "or", "ci_HK_lo", "ci_HK_hi", "p_HK")]
  names(un) <- c("model", "term", "or_unadjusted", "lo_unadjusted", "hi_unadjusted", "p_unadjusted")
  cmp <- merge(meta, un, by = c("model", "term"), all.x = TRUE)
  ## Percentage change in a log-OR is meaningless when the unadjusted log-OR is
  ## near zero (it divides by ~0 and produces absurd values like +1971%).
  ## Report it only when the baseline is far enough from the null, and give the
  ## absolute shift in log-OR always.
  cmp$shift_in_logOR <- log(cmp$or) - log(cmp$or_unadjusted)
  cmp$pct_change_in_logOR <- ifelse(abs(log(cmp$or_unadjusted)) > 0.02,
                                    100 * cmp$shift_in_logOR / log(cmp$or_unadjusted), NA_real_)
  readr::write_csv(cmp, file.path(TAB_DIR, "ind52_achievement_comparison.csv"))
}

## ---------------------------------------------------------------------------
## Report
## ---------------------------------------------------------------------------
lines <- c("# Does achievement explain the digital-use associations?",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "Script 14's models adjust for sex and ESCS. Here academic achievement is added,",
           "with the ten plausible values combined by Rubin's rules (imputation variance from",
           "the ten PV estimates; sampling variance from 80 BRR-Fay replicates on PV1).", "")
if (nrow(meta)) {
  for (dom in unique(meta$domain)) {
    lines <- c(lines, sprintf("## Adjusted for %s achievement", dom), "")
    s <- meta[meta$domain == dom, ]
    for (i in seq_len(nrow(s))) {
      lines <- c(lines, sprintf("- [%s] %s (k=%d): OR %.3f, HK [%.3f, %.3f], p=%.3g, q=%.3g | prediction [%.3f, %.3f] | I2=%.0f%%",
                                s$model[i], s$term[i], s$k[i], s$or[i], s$ci_HK_lo[i], s$ci_HK_hi[i],
                                s$p_HK[i], s$q_BH[i], s$pred_lo[i], s$pred_hi[i], s$I2[i]))
    }
    lines <- c(lines, "")
  }
}
if (!is.null(cmp)) {
  key <- cmp[cmp$term %in% c("gaming_z", "social_z", "gaming_z:sexMale", "sexMale") &
             is.finite(cmp$or_unadjusted), ]
  key <- key[order(key$domain, key$model, key$term), ]
  lines <- c(lines, "## Adjusted vs unadjusted (the comparison that matters)", "")
  for (i in seq_len(nrow(key))) {
    lines <- c(lines, sprintf("- [%s/%s] %s: unadjusted %.3f [%.3f, %.3f] -> adjusted %.3f [%.3f, %.3f]  (log-OR shift %+.3f%s)",
                              key$domain[i], key$model[i], key$term[i],
                              key$or_unadjusted[i], key$lo_unadjusted[i], key$hi_unadjusted[i],
                              key$or[i], key$ci_HK_lo[i], key$ci_HK_hi[i], key$shift_in_logOR[i],
                              if (is.finite(key$pct_change_in_logOR[i]))
                                sprintf(", %+.0f%%", key$pct_change_in_logOR[i]) else ""))
  }
  lines <- c(lines, "")
}
lines <- c(lines,
           "## How to read this",
           "- Substantial attenuation of gaming or social media means achievement was doing",
           "  the work and the association should be reported as achievement-confounded.",
           "- Little movement means achievement is not the explanation, which is the claim",
           "  the paper needs in order to keep its digital-use results.",
           "- Achievement is measured contemporaneously, so this adjustment may also remove",
           "  genuine mediation. It bounds the confounding rather than resolving the causal",
           "  ordering, and should be described that way.")
writeLines(lines, file.path(OUT_DIR, "reports", "16_ind52_achievement_sensitivity.md"), useBytes = TRUE)
progress("[16] Done.")
