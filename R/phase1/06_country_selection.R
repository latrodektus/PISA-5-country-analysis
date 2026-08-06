## =============================================================================
## 06_country_selection.R  --  STEP 6: Programmatic country shortlists
## =============================================================================
## (a) "High data quality": full ICT, n > 3000, not low-response-flagged.
## (b) "Theoretically interesting": science-vs-ESCS residual outliers (top/
##     bottom 20%) OR unusually large/reversed science gender gap.
## =============================================================================

if (!exists("country_summary") ||
    is.null(country_summary$resid_science_escs)) source("R/05_visualisations.R")

## ---- 6.0 Low-response-rate flags (PISA 2022) -------------------------------
## *** YOU MUST FILL THIS IN. *** PISA 2022 applied low-response-rate and other
## sampling annotations to a number of economies (see the PISA 2022 Results /
## Reader's Guide and Annex A "Technical background"). I am deliberately NOT
## hardcoding an unverified list, because a wrong entry here silently corrupts
## the shortlist. Add the alpha-3 (CNT) codes of flagged economies below.
LOW_RESPONSE_FLAG <- c(
  # e.g. "XXX", "YYY"
)
if (length(LOW_RESPONSE_FLAG) == 0)
  progress("NOTE: LOW_RESPONSE_FLAG is empty -- no countries excluded for response rate. Fill it in 06_country_selection.R from the PISA 2022 Reader's Guide.")

MIN_N <- 3000

## ---- 6.1 High data quality --------------------------------------------------
high_quality <- country_summary %>%
  dplyr::filter(ict_questionnaire == "yes",
                n_students > MIN_N,
                !(iso %in% LOW_RESPONSE_FLAG)) %>%
  dplyr::mutate(reason = sprintf(
    "full ICT; n=%s; not response-flagged", format(n_students, big.mark = ","))) %>%
  dplyr::arrange(dplyr::desc(mean_science))

## ---- 6.2 Theoretically interesting -----------------------------------------
## Residual outliers: top/bottom 20% of science-vs-ESCS residuals.
res <- country_summary$resid_science_escs
lo <- stats::quantile(res, 0.20, na.rm = TRUE)
hi <- stats::quantile(res, 0.80, na.rm = TRUE)

## Gender-gap outliers: unusually large OR reversed vs the global pattern
## (|gap| beyond the global mean +/- 1.5 SD, or sign reversed = girls ahead).
gap <- country_summary$gender_gap_sci
gmean <- mean(gap, na.rm = TRUE); gsd <- stats::sd(gap, na.rm = TRUE)

interesting <- country_summary %>%
  dplyr::mutate(
    escs_outlier  = !is.na(res) & (resid_science_escs <= lo | resid_science_escs >= hi),
    gap_reversed  = gender_gap_sci > 0,
    gap_extreme   = !is.na(gender_gap_sci) &
                    abs(gender_gap_sci - gmean) > 1.5 * gsd,
    reason = dplyr::case_when(
      escs_outlier & resid_science_escs >= hi ~ "over-performs vs ESCS",
      escs_outlier & resid_science_escs <= lo ~ "under-performs vs ESCS",
      TRUE ~ ""
    ),
    reason = paste(
      reason,
      ifelse(gap_reversed, "girls outscore boys", ""),
      ifelse(gap_extreme & !gap_reversed, "extreme gender gap", ""),
      sep = "; ")
  ) %>%
  dplyr::filter(escs_outlier | gap_reversed | gap_extreme) %>%
  dplyr::mutate(reason = trimws(gsub("(; )+", "; ", gsub("^; |; $", "", reason)))) %>%
  dplyr::arrange(dplyr::desc(resid_science_escs))

## ---- 6.3 Print + save -------------------------------------------------------
cat("\n================ SHORTLIST A: HIGH DATA QUALITY ================\n")
if (nrow(high_quality)) {
  for (i in seq_len(nrow(high_quality)))
    cat(sprintf("  %-28s [%s]  -- %s\n",
                high_quality$country[i], high_quality$iso[i], high_quality$reason[i]))
} else cat("  (none matched -- check the ICT audit and MIN_N)\n")

cat("\n============ SHORTLIST B: THEORETICALLY INTERESTING ============\n")
if (nrow(interesting)) {
  for (i in seq_len(nrow(interesting)))
    cat(sprintf("  %-28s [%s]  -- %s\n",
                interesting$country[i], interesting$iso[i], interesting$reason[i]))
} else cat("  (none matched)\n")
cat("\n")

readr::write_csv(high_quality, file.path(TAB_DIR, "shortlist_high_quality.csv"))
readr::write_csv(interesting,  file.path(TAB_DIR, "shortlist_interesting.csv"))
progress("Saved both shortlists to outputs/tables/.")
progress("Shortlist A: %d countries | Shortlist B: %d countries.",
         nrow(high_quality), nrow(interesting))
