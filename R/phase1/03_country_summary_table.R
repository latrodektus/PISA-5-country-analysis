## =============================================================================
## 03_country_summary_table.R  --  STEP 3: Country comparison summary table
## =============================================================================
## One row per country with: name, ISO/CNT code, n, ICT implemented (from the
## step-2 audit), mean science PV (SE), mean math PV (SE), science gender gap
## (girls-boys, SE), mean ESCS (SE). Sorted by mean science descending.
## All PV / weighted estimates come from EdSurvey (10 PVs pooled correctly).
## =============================================================================

if (!exists("ict_audit")) source("R/02_ict_coverage_audit.R")

## ISO/CNT code for a country (the alpha-3 PISA code, constant within country).
country_iso <- function(esdf) {
  v <- tryCatch(
    getData(esdf, varnames = CNT_VAR, dropOmittedLevels = FALSE,
            defaultConditions = FALSE, addAttributes = FALSE),
    error = function(e) NULL)
  if (is.null(v) || !nrow(v)) return(NA_character_)
  as.character(v[[CNT_VAR]][1])
}

## NOTE: purrr::imap_dfr() calls this as .f(value, name) -> (esdf, name).
build_country_row <- function(esdf, name) {
  sci  <- svy_mean_se(esdf, PV_SCIENCE)
  mat  <- svy_mean_se(esdf, PV_MATH)
  esc  <- svy_mean_se(esdf, ESCS_VAR)
  gap  <- svy_gender_gap(esdf, PV_SCIENCE)
  tibble::tibble(
    country         = name,
    iso             = country_iso(esdf),
    n_students      = nrow(esdf),
    mean_science    = round(sci["est"], 1),
    se_science      = round(sci["se"], 2),
    mean_math       = round(mat["est"], 1),
    se_math         = round(mat["se"], 2),
    gender_gap_sci  = round(gap["gap"], 1),   # girls minus boys
    se_gender_gap   = round(gap["se"], 2),
    mean_escs       = round(esc["est"], 3),
    se_escs         = round(esc["se"], 3)
  )
}

progress("Building survey-weighted summary for %d countries (pooling 10 PVs)...",
         length(pisa_by_country))

country_summary <- purrr::imap_dfr(pisa_by_country, build_country_row)

## Attach the ICT-implementation flag from step 2.
country_summary <- country_summary %>%
  dplyr::left_join(dplyr::select(ict_audit, country, is_full_ict),
                   by = "country") %>%
  dplyr::rename(ict_questionnaire = is_full_ict) %>%
  dplyr::mutate(ict_questionnaire = ifelse(ict_questionnaire, "yes", "no")) %>%
  dplyr::arrange(dplyr::desc(mean_science))

readr::write_csv(country_summary,
                 file.path(TAB_DIR, "country_summary_table.csv"))

progress("Top 5 by mean science: %s",
         paste(utils::head(country_summary$country, 5), collapse = ", "))
summarise_df(country_summary, "country_summary")
