## =============================================================================
## 13_phase1_robustness.R -- STEP 13: robustness for the Phase-1 headline table
## =============================================================================
## The step-11 correlations (tech-use gender gaps vs the STEM-aspiration gap)
## are the manuscript's Table 2. Four audit issues are closed here, all by
## post-processing existing step outputs (no EdSurvey):
##   (a) MULTIPLICITY: BH-FDR across the correlation family;
##   (b) DISTRIBUTIONAL ROBUSTNESS: Spearman alongside Pearson;
##   (c) CONFOUNDING BY DEVELOPMENT/EQUALITY: partial correlations controlling
##       log GDP per capita and the GGGI (both axes residualised);
##   (d) INFLUENCE: leave-one-country-out max |delta r| and which country;
##   (e) GAP METRIC: the aspiration gap re-expressed as a log odds ratio
##       (girls vs boys), since percentage-point gaps depend on base rates.
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")

linked <- readr::read_csv(file.path(TAB_DIR, "tech_aspiration_gap_linked.csv"), show_col_types = FALSE)
asp    <- readr::read_csv(file.path(TAB_DIR, "stem_aspirations_by_gender.csv"), show_col_types = FALSE)
gge    <- readr::read_csv(file.path("inputs", "country_gender_equality.csv"),  show_col_types = FALSE)

## ---- log-OR aspiration gap per country (metric sensitivity) -----------------
rate <- asp %>%
  dplyr::filter(measure == "stem_occupation_rate",
                is.finite(female_est), is.finite(male_est),
                female_est > 0, female_est < 1, male_est > 0, male_est < 1) %>%
  dplyr::transmute(country,
                   logor_gap = log(female_est / (1 - female_est)) -
                               log(male_est / (1 - male_est)))
linked <- dplyr::left_join(linked, rate, by = "country")
linked <- dplyr::left_join(linked, gge %>% dplyr::transmute(country, gggi, log_gdp = log(gdp_pc_usd)),
                           by = "country")

## ---- helpers -----------------------------------------------------------------
partial_r <- function(x, y, Z) {
  ok <- stats::complete.cases(x, y, Z)
  if (sum(ok) < 8) return(c(r = NA, p = NA, n = sum(ok)))
  rx <- stats::resid(stats::lm(x[ok] ~ ., data = Z[ok, , drop = FALSE]))
  ry <- stats::resid(stats::lm(y[ok] ~ ., data = Z[ok, , drop = FALSE]))
  ct <- stats::cor.test(rx, ry)
  c(r = unname(ct$estimate), p = ct$p.value, n = sum(ok))
}
loo_max <- function(x, y) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  if (length(x) < 8) return(c(max_dr = NA, worst = NA_character_))
  r0 <- stats::cor(x, y)
  dr <- vapply(seq_along(x), function(i) abs(stats::cor(x[-i], y[-i]) - r0), numeric(1))
  c(max_dr = max(dr), worst = as.character(which.max(dr)))
}

## ---- per-item robustness table -----------------------------------------------
rows <- list()
for (it in unique(linked$item)) {
  s <- linked[linked$item == it, ]
  lab <- s$item_label[1]
  ok <- is.finite(s$tech_gap) & is.finite(s$stem_aspiration_gap)
  n <- sum(ok)
  if (n < 8) next
  pear <- stats::cor.test(s$tech_gap[ok], s$stem_aspiration_gap[ok])
  spear <- stats::cor.test(s$tech_gap[ok], s$stem_aspiration_gap[ok], method = "spearman", exact = FALSE)
  Z <- data.frame(gggi = s$gggi, log_gdp = s$log_gdp)
  part <- partial_r(s$tech_gap, s$stem_aspiration_gap, Z)
  loo <- loo_max(s$tech_gap[ok], s$stem_aspiration_gap[ok])
  worst_country <- if (!is.na(loo["worst"])) s$country[ok][as.integer(loo["worst"])] else NA_character_
  lor_ok <- is.finite(s$tech_gap) & is.finite(s$logor_gap)
  lor <- if (sum(lor_ok) >= 8) stats::cor.test(s$tech_gap[lor_ok], s$logor_gap[lor_ok]) else NULL
  rows[[it]] <- data.frame(
    item = it, item_label = lab, n = n,
    r_pearson = unname(pear$estimate), p_pearson = pear$p.value,
    r_spearman = unname(spear$estimate), p_spearman = spear$p.value,
    r_partial_gggi_gdp = unname(part["r"]), p_partial = unname(part["p"]), n_partial = unname(part["n"]),
    r_logor_gap = if (!is.null(lor)) unname(lor$estimate) else NA,
    p_logor_gap = if (!is.null(lor)) lor$p.value else NA,
    loo_max_abs_dr = as.numeric(loo["max_dr"]), loo_worst_country = worst_country,
    stringsAsFactors = FALSE)
}
rob <- do.call(rbind, rows)
rob$q_BH_pearson <- stats::p.adjust(rob$p_pearson, method = "BH")
rob <- rob[order(rob$p_pearson), ]
readr::write_csv(rob, file.path(TAB_DIR, "tech_aspiration_gap_robustness.csv"))

## ---- markdown summary ----------------------------------------------------------
lines <- c("# Phase-1 Robustness: tech-gap vs aspiration-gap correlations",
           "", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "Family-wise BH-FDR, Spearman, GGGI+logGDP partials, leave-one-out influence,",
           "and the log-OR gap-metric sensitivity, per technology item:", "")
for (i in seq_len(nrow(rob))) {
  lines <- c(lines, sprintf(
    "- %s (n=%d): Pearson r=%.3f (p=%.3g, q=%.3g) | Spearman r=%.3f (p=%.3g) | partial r=%.3f (p=%.3g) | log-OR-gap r=%.3f (p=%.3g) | LOO max |dr|=%.3f (%s)",
    substr(rob$item_label[i], 1, 34), rob$n[i],
    rob$r_pearson[i], rob$p_pearson[i], rob$q_BH_pearson[i],
    rob$r_spearman[i], rob$p_spearman[i],
    rob$r_partial_gggi_gdp[i], rob$p_partial[i],
    rob$r_logor_gap[i], rob$p_logor_gap[i],
    rob$loo_max_abs_dr[i], rob$loo_worst_country[i]))
}
lines <- c(lines, "",
           "Read: the manuscript's Table 2 claims are safe if the social-media correlations",
           "survive BH-FDR, keep their sign under Spearman/partials/log-OR metric, and are",
           "not carried by one country. Whatever weakens must be reported as weakened.")
dir.create(file.path(dirname(TAB_DIR), "reports"), showWarnings = FALSE, recursive = TRUE)
writeLines(lines, file.path(dirname(TAB_DIR), "reports", "13_phase1_robustness.md"), useBytes = TRUE)
progress("step 13 complete: robustness table + report written")
