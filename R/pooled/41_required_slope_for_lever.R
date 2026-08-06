## ---------------------------------------------------------------------------
## 41_required_slope_for_lever.R
##
## WHAT QUESTION THIS ANSWERS
##   The recruitment ("lever") argument says gaming can be used to draw girls
##   into STEM. Testing that by asking whether a gaming x sex interaction is
##   statistically distinguishable from zero answers the wrong question, and an
##   equivalence test against an invented threshold answers no question at all.
##
##   The substantive question is one of MAGNITUDE:
##
##      How strong would gaming's association with STEM aspiration among girls
##      have to be, for closing the gaming exposure gap to close a meaningful
##      share of the aspiration gap?
##
##   That target is then compared with (a) the slope actually observed in each
##   country and (b) the upper limit of its confidence interval. If the required
##   slope sits far outside what the data can support, the lever claim fails on
##   magnitude regardless of any significance test. This is a bound the data
##   genuinely license, and the threshold comes from the policy claim rather
##   than from the analyst.
##
## METHOD (per country, by g-computation, holding everything else fixed)
##   1. Fit the observed model  aspiration ~ gender * (gaming_z + social_z).
##   2. Compute the model-implied male-female gap (as in script 40).
##   3. Replace the FEMALE gaming slope with a candidate value b, give girls the
##      boys' gaming distribution (mean shift), leave every other coefficient
##      and covariate untouched, and recompute the gap.
##   4. Solve for the b at which the gap closes by TARGETS (25% and 50%).
##      Reported as an odds ratio per +1 SD of gaming.
##   5. Report the required OR next to the observed female slope and the upper
##      95% CI bound of that slope, plus the ratio between them ("how many times
##      stronger than anything observed").
##   If no finite b closes the target (the gap cannot be closed through gaming
##      at any slope), that is reported explicitly as "unreachable", which is
##      itself a decisive answer.
##
## INFERENCE
##   Point estimates only. These are threshold quantities, not estimates of a
##   population parameter: the uncertainty that matters is already carried by
##   the confidence interval on the OBSERVED slope, which is what the required
##   value is compared against.
##
## OUTPUTS
##   outputs/tables/required_slope_for_lever.csv
##   outputs/reports/41_required_slope_for_lever.md
##
## Run from pooled_stem_levers/ AFTER script 40 (it reuses the same designs).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")

TARGETS <- c(0.25, 0.50)     # share of the aspiration gap to be closed
num <- function(x) as.numeric(as.character(x))
wmean <- function(x, w) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)], na.rm = TRUE)

## ---------------------------------------------------------------------------
## The core calculation for one country
## ---------------------------------------------------------------------------
required_slope <- function(des, label) {
  d <- des$variables
  w <- stats::weights(des, "sampling")
  ok <- is.finite(d$stem_aspiration) & !is.na(d$gender) &
        is.finite(d$gaming_z) & is.finite(d$social_z) & is.finite(w) & w > 0
  dd <- d[ok, , drop = FALSE]; ww <- w[ok] / mean(w[ok])
  male <- dd$gender == "Male"

  fit <- stats::glm(stem_aspiration ~ gender * (gaming_z + social_z),
                    data = dd, weights = ww, family = quasibinomial(),
                    control = stats::glm.control(maxit = 100))
  if (!isTRUE(fit$converged)) { progress("  %s: model failed", label); return(NULL) }

  b <- stats::coef(fit)
  ## female slope = gaming_z coefficient (Female is the reference level)
  b_female <- unname(b["gaming_z"])
  se_female <- summary(fit)$coefficients["gaming_z", "Std. Error"]
  ci_hi_female <- b_female + 1.96 * se_female

  ## observed gap (model-implied)
  p_hat <- function(newd, coefs) {
    X <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = newd)
    as.numeric(1 / (1 + exp(-(X %*% coefs))))
  }
  p_m <- wmean(p_hat(dd[male, , drop = FALSE], b), ww[male])
  p_f <- wmean(p_hat(dd[!male, , drop = FALSE], b), ww[!male])
  gap <- p_m - p_f
  if (!is.finite(gap) || gap <= 0) { progress("  %s: non-positive gap, skipped", label); return(NULL) }

  ## girls given boys' gaming distribution (mean shift), female slope set to bb
  shift <- wmean(dd$gaming_z[male], ww[male]) - wmean(dd$gaming_z[!male], ww[!male])
  gap_at <- function(bb) {
    coefs <- b; coefs["gaming_z"] <- bb
    dg <- dd[!male, , drop = FALSE]
    dg$gaming_z <- dg$gaming_z + shift
    p_m - wmean(p_hat(dg, coefs), ww[!male])
  }

  ## solve gap_at(b) = (1 - target) * gap
  solve_for <- function(target) {
    goal <- (1 - target) * gap
    f <- function(bb) gap_at(bb) - goal
    ## search upward: a larger female slope shrinks the gap
    hi <- 5      # log-OR = 5 is OR ~ 148 per SD, absurd by construction
    if (f(hi) > 0) return(NA_real_)      # unreachable at any plausible slope
    tryCatch(stats::uniroot(f, c(b_female, hi))$root, error = function(e) NA_real_)
  }

  out <- lapply(TARGETS, function(tg) {
    bb <- solve_for(tg)
    data.frame(country = label, target_share_of_gap = tg,
               gap_pp = 100 * gap,
               observed_female_OR = exp(b_female),
               observed_female_OR_ci_hi = exp(ci_hi_female),
               exposure_shift_sd = shift,
               required_female_OR = if (is.na(bb)) NA_real_ else exp(bb),
               times_larger_than_observed = if (is.na(bb)) NA_real_ else exp(bb) / exp(b_female),
               times_larger_than_ci_upper = if (is.na(bb)) NA_real_ else exp(bb) / exp(ci_hi_female),
               reachable = !is.na(bb),
               row.names = NULL, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

## ---------------------------------------------------------------------------
## Designs (same construction as scripts 30/40)
## ---------------------------------------------------------------------------
designs <- list()

rds <- function(f) { p <- file.path(LSAY_PROC, f); if (!file.exists(p)) stop("missing ", p); readRDS(p) }
foc <- rds("lsay_y15_focused_equity_story_dataset.rds")
des0 <- rds("lsay_y15_pisa_design_variables.rds")
iso <- rds("lsay_y15_stem_aspiration_iso.rds")
odl <- rds("lsay_y15_other_digital_leisure_dataset.rds")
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

p <- file.path(MCS_PROC, "mcs_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_sr_z); d$social_z <- num(d$social_sr_z)
  d$stem_aspiration <- num(d$stem_aspiration_soc)
  d$strata <- interaction(d$COUNTRY, d$PTTYPE2, drop = TRUE)
  d <- d[!is.na(d$weight_uk) & d$weight_uk > 0 & !is.na(d$SPTN00), ]
  designs$UK <- svydesign(ids = ~SPTN00, strata = ~strata, weights = ~weight_uk, data = d, nest = TRUE)
}

p <- file.path(NEPS_PROC, "neps_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
  d$stem_aspiration <- num(d$stem_aspiration)
  d <- d[!is.na(d$weight_de) & d$weight_de > 0 & !is.na(d$ID_i) & !is.na(d$stratum_exp), ]
  designs$Germany <- svydesign(ids = ~ID_i, strata = ~stratum_exp, weights = ~weight_de, data = d, nest = TRUE)
}

p <- file.path("..", "USA", "processed_data", "usa_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
  d$stem_aspiration <- num(d$stem_aspiration)
  d <- d[!is.na(d$weight_us) & d$weight_us > 0, ]
  REPS <- intersect(paste0("W1STUDENT", sprintf("%03d", 1:200)), names(d))
  designs$USA <- svrepdesign(weights = ~weight_us, repweights = d[, REPS], type = "BRR",
                             combined.weights = TRUE, data = d)
}

p <- file.path("..", "KELS", "processed_data", "kels_analysis.rds")
if (file.exists(p)) {
  d <- readRDS(p)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$gaming_z <- num(d$gaming_z); d$social_z <- num(d$social_z)
  d$stem_aspiration <- num(d$stem_aspiration)
  d <- d[!is.na(d$school), ]
  designs$Korea <- svydesign(ids = ~school, weights = ~1, data = d)
}

## ---------------------------------------------------------------------------
## Run
## ---------------------------------------------------------------------------
res <- do.call(rbind, lapply(names(designs), function(k) {
  progress("required slope: %s", k)
  required_slope(designs[[k]], k)
}))
write_csv(res, file.path(TAB_DIR, "required_slope_for_lever.csv"))

lines <- c("# How strong would gaming have to be, for gaming to work as a lever for girls?",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "For each country: the female gaming slope that would be REQUIRED for closing the",
           "gaming exposure gap to close 25% / 50% of the STEM-aspiration gap, compared with",
           "the slope actually observed and with the upper limit of its 95% CI. Odds ratios",
           "per +1 SD of gaming. g-computation, everything else held fixed.", "")
for (i in seq_len(nrow(res))) {
  r <- res[i, ]
  if (!r$reachable) {
    lines <- c(lines, sprintf("- %s | close %.0f%% of the %.1f pp gap: UNREACHABLE at any plausible slope (observed female OR %.2f)",
                              r$country, 100 * r$target_share_of_gap, r$gap_pp, r$observed_female_OR))
  } else {
    lines <- c(lines, sprintf("- %s | close %.0f%% of the %.1f pp gap: would require female OR %.2f per SD. Observed %.2f (95%% CI upper %.2f) -> %.1fx the observed slope, %.1fx the CI upper bound.",
                              r$country, 100 * r$target_share_of_gap, r$gap_pp,
                              r$required_female_OR, r$observed_female_OR, r$observed_female_OR_ci_hi,
                              r$times_larger_than_observed, r$times_larger_than_ci_upper))
  }
}
lines <- c(lines, "",
           "HOW TO USE THIS IN THE MANUSCRIPT",
           "- This replaces the equivalence test. The claim is about magnitude, not",
           "  significance: if the required slope is many times the observed one and well",
           "  outside its confidence interval, the lever claim fails on magnitude whatever",
           "  the interaction p-value says.",
           "- State the assumption plainly: this holds the association fixed while changing",
           "  exposure, which is exactly the (strong, observational) assumption the lever",
           "  argument itself makes. It is a bound on that argument's own terms, not a",
           "  causal estimate.",
           "- Report alongside the interaction bounds from script 31.")
writeLines(lines, file.path(REP_DIR, "41_required_slope_for_lever.md"), useBytes = TRUE)
progress("41_required_slope_for_lever.R done.")
