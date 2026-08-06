## =============================================================================
## 08_technology_by_gender.R  --  STEP 8: digital-technology use by gender
## =============================================================================
## Cross-national, gendered patterns of digital-technology use -- the heart of
## the project's predictor side. For each country that administered the optional
## ICT questionnaire, we estimate use of each ICT time-use item by gender
## (design-correct Fay-BRR), so the male-skew of gaming and the female-skew of
## social media can be read directly and later related to STEM aspirations.
##
## The ICT "how much time do you usually spend ..." battery is IC177*. Items are
## ordinal time bands; we summarise each as a gendered mean *rank* (higher = more
## time) rather than assuming hour midpoints, plus the girls-minus-boys gap.
## Inspect item labels (merged from the step-2 dictionary) to identify which item
## is gaming, which is social media, etc.
## =============================================================================

if (!exists("gendered_value_brrfay")) source("R/00b_phase1b_helpers.R")
if (!exists("pisa_by_country"))
  stop("pisa_by_country not found -- run the earlier steps (run_all.R) first.")

## Countries with the full ICT questionnaire (from step 2 / step 3).
full_ict_countries <- if (exists("country_summary")) {
  country_summary$country[country_summary$ict_questionnaire == "yes"]
} else if (exists("ict_audit")) {
  ict_audit$country[ict_audit$is_full_ict]
} else character(0)
if (!length(full_ict_countries))
  stop("No full-ICT country list found -- run steps 2-3 first.")

## ICT time-use items: the IC177 battery plus the named focal gaming item.
discover_tech_items <- function(esdf) {
  cn <- colnames(esdf)
  items <- unique(c(ICT_GAMING_VAR, grep("^ic177", cn, value = TRUE, ignore.case = TRUE)))
  items[items %in% cn]
}

## Optional human-readable labels from the step-2 dictionary, if present.
ict_labels <- tryCatch(
  readr::read_csv(file.path(TAB_DIR, "ict_variable_dictionary.csv"), show_col_types = FALSE),
  error = function(e) NULL)
label_for <- function(v) {
  if (is.null(ict_labels) || !all(c("variable", "label") %in% names(ict_labels))) return(NA_character_)
  hit <- ict_labels$label[tolower(ict_labels$variable) == tolower(v)]
  if (length(hit)) hit[1] else NA_character_
}

build_tech_rows <- function(esdf, name) {
  items <- discover_tech_items(esdf)
  if (!length(items)) return(NULL)
  out <- list()
  for (v in items) {
    est <- gendered_value_brrfay(esdf, v, function(d) derive_ordinal_rank(d, v))
    if (!is.null(est))
      out[[v]] <- dplyr::mutate(est, country = name, item = v, item_label = label_for(v))
  }
  if (!length(out)) return(NULL)
  dplyr::bind_rows(out)
}

tech_pool <- pisa_by_country[names(pisa_by_country) %in% full_ict_countries]
progress("Computing technology use by gender for %d full-ICT countries...", length(tech_pool))

tech_by_gender <- purrr::imap_dfr(tech_pool, build_tech_rows) %>%
  dplyr::relocate(country, item, item_label) %>%
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3)))

readr::write_csv(tech_by_gender, file.path(TAB_DIR, "technology_use_by_gender.csv"))

## Focal gaming item, broken out for convenience (a male-skewed gap is expected).
gaming <- dplyr::filter(tech_by_gender, item == ICT_GAMING_VAR)
if (nrow(gaming))
  readr::write_csv(gaming, file.path(TAB_DIR, "gaming_use_by_gender.csv"))

summarise_df(tech_by_gender, "technology_use_by_gender")
progress("Wrote technology_use_by_gender.csv (+ gaming_use_by_gender.csv). Inspect item_label to map items.")
