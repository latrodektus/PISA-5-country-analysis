## =============================================================================
## 07_stem_aspirations.R  --  STEP 7: gendered STEM aspirations by country
## =============================================================================
## The upstream outcome the project cares about: who *wants* a STEM career, by
## gender, across countries. Two complementary measures per country:
##   (A) Mathematics-career orientation -- the PISA-provided WLE index `pqmcar`
##       (mean by gender; design-correct Fay-BRR SE).
##   (B) Expected STEM occupation at 30 -- a 0/1 indicator derived from the
##       student's expected-occupation ISCO code `ocod3`, classified with the
##       same ISCO rule as the Australian analysis (rate by gender).
## Health aspiration is also reported separately (it is large and female-skewed,
## and useful context for the gender story).
##
## CAVEAT: `ocod3` must contain numeric ISCO-08 codes. If EdSurvey returns
## occupation *titles* instead, the STEM rate will be mostly NA -- the script
## prints a coverage check so you can catch that. `pqmcar` is the robust primary.
## =============================================================================

if (!exists("gendered_value_brrfay")) source("R/00b_phase1b_helpers.R")
if (!exists("pisa_by_country"))
  stop("pisa_by_country not found -- run the earlier steps (run_all.R) first.")

## Outcome variables (lower-cased, as EdSurvey reads them). Confirm against the
## codebook; the script skips any that are absent in a country.
ASPIRATION_WLE  <- "pqmcar"   # Mathematics Career (WLE)
OCC_CODE_VAR    <- "ocod3"    # expected occupation ISCO-08, self

## One-off diagnostic: show what ocod3 actually looks like (numeric ISCO codes vs
## English occupation titles). classify_occupation() handles both, but this lets
## you confirm which path is engaging.
local({
  e1 <- pisa_by_country[[1]]
  if (OCC_CODE_VAR %in% colnames(e1)) {
    v <- tryCatch(getData(e1, varnames = OCC_CODE_VAR, dropOmittedLevels = FALSE,
                          defaultConditions = FALSE, addAttributes = FALSE)[[OCC_CODE_VAR]],
                  error = function(e) NULL)
    if (!is.null(v)) {
      ex <- utils::head(unique(as.character(v[!is.na(v) & nzchar(trimws(as.character(v)))])), 12)
      progress("ocod3 sample values (%s): %s", names(pisa_by_country)[1], paste(ex, collapse = " | "))
    }
  }
})

build_aspiration_row <- function(esdf, name) {
  cn <- colnames(esdf)
  rows <- list()

  ## (A) maths-career WLE, mean by gender
  if (ASPIRATION_WLE %in% cn) {
    a <- gendered_value_brrfay(esdf, ASPIRATION_WLE,
                               function(d) suppressWarnings(as.numeric(d[[ASPIRATION_WLE]])))
    if (!is.null(a)) rows[["maths_career_wle"]] <- dplyr::mutate(a, measure = "maths_career_wle")
  }
  ## (B) expected STEM occupation rate by gender
  if (OCC_CODE_VAR %in% cn) {
    s <- gendered_value_brrfay(esdf, OCC_CODE_VAR, function(d) derive_stem_occ(d, OCC_CODE_VAR))
    if (!is.null(s)) rows[["stem_occupation_rate"]] <- dplyr::mutate(s, measure = "stem_occupation_rate")
    h <- gendered_value_brrfay(esdf, OCC_CODE_VAR, function(d) derive_health_occ(d, OCC_CODE_VAR))
    if (!is.null(h)) rows[["health_occupation_rate"]] <- dplyr::mutate(h, measure = "health_occupation_rate")
  }
  if (!length(rows)) return(NULL)
  dplyr::bind_rows(rows) %>% dplyr::mutate(country = name, .before = 1)
}

progress("Computing gendered STEM aspirations for %d countries...", length(pisa_by_country))
aspirations <- purrr::imap_dfr(pisa_by_country, build_aspiration_row)

## Tidy headline table: one row per country per measure, with female/male and gap.
aspirations <- aspirations %>%
  dplyr::relocate(country, measure) %>%
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3)))

readr::write_csv(aspirations, file.path(TAB_DIR, "stem_aspirations_by_gender.csv"))

## Coverage check for the occupation-derived measure (flags a labels-not-codes
## problem: if female_n + male_n is tiny relative to the sample, ocod3 likely
## returned titles rather than ISCO codes).
occ <- dplyr::filter(aspirations, measure == "stem_occupation_rate")
if (nrow(occ)) {
  med_n <- stats::median(occ$female_n + occ$male_n, na.rm = TRUE)
  progress("STEM-occupation measure: median classified n per country = %.0f (check ocod3 coding if near 0).", med_n)
}

summarise_df(aspirations, "stem_aspirations_by_gender")
progress("Wrote stem_aspirations_by_gender.csv")
