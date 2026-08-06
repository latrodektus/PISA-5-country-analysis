## =============================================================================
## 04_extract_working_dataset.R  --  STEP 4: Extract a flat working dataset
## =============================================================================
## Flat data frame for ALL countries with: CNT, student ID, gender, ESCS, all
## science PVs, all math PVs, student final weight, and every ICT variable from
## step 2. Saved as data/pisa2022_all.rds for fast reload.
##
## IMPORTANT: this flat file is for descriptive/working convenience only. Any
## inference on PVs or weights must still go through EdSurvey (lm.sdf /
## edsurveyTable) so all 10 PVs and replicate weights are handled correctly --
## do NOT compute scores from the columns in this file by hand.
## =============================================================================

if (!exists("ict_vars")) source("R/02_ict_coverage_audit.R")

cached_rds <- file.path(DATA_DIR, "pisa2022_all.rds")

if (file.exists(cached_rds)) {
  progress("Found cached %s -- loading instead of re-running getData().",
           basename(cached_rds))
  pisa2022_all <- readRDS(cached_rds)
  summarise_df(pisa2022_all, "pisa2022_all (cached)")
} else {

  ## PV variable names actually present (PISA 2022 = PV1..PV10 per domain).
  ref <- pisa_by_country[[1]]
  pv_science <- getPlausibleValue(PV_SCIENCE, ref)   # e.g. pv1scie..pv10scie
  pv_math    <- getPlausibleValue(PV_MATH, ref)      # e.g. pv1math..pv10math
  progress("Science PVs: %d, Math PVs: %d (expected 10 each).",
           length(pv_science), length(pv_math))

  base_vars <- c(CNT_VAR, STU_ID_VAR, GENDER_VAR, ESCS_VAR,
                 pv_science, pv_math, STU_WEIGHT)

  extract_country <- function(esdf) {
    want    <- unique(c(base_vars, ict_vars))
    present <- intersect(want, tolower(colnames(esdf)))
    dat <- tryCatch(
      getData(esdf, varnames = present,
              dropOmittedLevels = FALSE, defaultConditions = FALSE,
              addAttributes = FALSE, dropUnusedLevels = FALSE),
      error = function(e) NULL)
    if (is.null(dat)) return(NULL)
    ## Add any requested-but-absent columns as NA so all countries align.
    missing_cols <- setdiff(want, names(dat))
    for (mc in missing_cols) dat[[mc]] <- NA
    dat[want]
  }

  progress("Extracting flat data for %d countries (this can be memory-heavy)...",
           length(pisa_by_country))
  pieces <- purrr::map(pisa_by_country, extract_country)
  pisa2022_all <- dplyr::bind_rows(pieces)

  saveRDS(pisa2022_all, cached_rds)
  progress("Saved %s", cached_rds)
  progress("Countries covered: %d | students: %s",
           dplyr::n_distinct(pisa2022_all[[CNT_VAR]]),
           format(nrow(pisa2022_all), big.mark = ","))
  summarise_df(pisa2022_all, "pisa2022_all")
}
