## =============================================================================
## 02_ict_coverage_audit.R  --  STEP 2: Audit ICT variable coverage by country
## =============================================================================
## Produces:
##   outputs/tables/ict_variable_dictionary.csv   (the ICT vars we audit)
##   outputs/tables/ict_missingness_by_country.csv (rows=country, cols=ICT var)
##   In-memory: ict_audit (with is_full_ict flag), ict_vars, construct_vars
## =============================================================================

if (!exists("pisa_by_country")) source("R/01_download_load.R")

## ---- 2.1 Identify candidate variables from the codebook --------------------
## Use a reference country that fielded the optional ICT questionnaire so the
## ICT items appear in its codebook. We take the UNION of matches across a few
## reference countries to be safe, then keep names common to the data.
reference_countries <- utils::head(names(pisa_by_country), 8)

get_codebook <- function(esdf) {
  cb <- tryCatch(showCodebook(esdf), error = function(e) NULL)
  if (is.null(cb)) return(NULL)
  ## Normalise column names across EdSurvey versions.
  names(cb) <- tolower(names(cb))
  varcol <- intersect(c("variablename", "variable"), names(cb))[1]
  labcol <- intersect(c("labels", "label"), names(cb))[1]
  data.frame(variable = tolower(cb[[varcol]]),
             label    = as.character(cb[[labcol]]),
             stringsAsFactors = FALSE)
}

codebooks <- lapply(pisa_by_country[reference_countries], get_codebook)
codebook  <- dplyr::distinct(dplyr::bind_rows(codebooks))

## ICT-related items: the optional ICT Familiarity questionnaire uses the "ic"
## name prefix (item blocks ic170-ic184, total-time vars, and the lower-case
## ict* WLE scale indices). We restrict to that prefix ONLY. We deliberately do
## NOT match on labels, because label keywords like "Computer Game" / "Mobile
## Phone" pull in cm*/cma* COGNITIVE-TEST process-log variables that are not
## part of the ICT questionnaire and badly distort the coverage audit.
ict_candidates <- codebook %>%
  dplyr::filter(grepl("^ic", variable)) %>%
  dplyr::arrange(variable)

## Construct variables of interest for the substantive analysis (audited too,
## but kept in a separate dictionary so the ICT missingness table stays clean).
construct_label_pattern <- paste(
  "science", "scientif",
  "expect.*occupation", "occupation.*30", "career", "aspir",
  "job.*age 30", "what.*job", "isco",
  sep = "|"
)
## Known PISA names worth forcing in if present:
##   bsmj  = expected occupational status (SEI) at age 30
##   ocod3 = ISCO-08 code of expected occupation at age 30
construct_force <- c("bsmj", "ocod3", "st004d01t", "escs")
construct_candidates <- codebook %>%
  dplyr::filter(grepl(construct_label_pattern, label, ignore.case = TRUE) |
                variable %in% construct_force) %>%
  dplyr::arrange(variable)

ict_vars       <- unique(ict_candidates$variable)
construct_vars <- unique(construct_candidates$variable)

## ---- Focal digital-tech predictors (user-selected: time-spent + frequency) --
## Time-spent leisure block (the three focal constructs):
focal_time_vars <- c(
  gaming   = "ic177q01ja",   # time spent playing video-games
  social   = "ic177q02ja",   # time browsing social networks
  internet = "ic177q03ja"    # time browsing the internet for fun
)
## Frequency block: how-often device/internet-access use (ic170 at school,
## ic171 out of school) incl. ic171q06ja = frequency of out-of-school gaming.
focal_freq_vars <- grep("^ic17[01]q[0-9]", ict_vars, value = TRUE)
focal_ict_vars  <- intersect(c(unname(focal_time_vars), focal_freq_vars), ict_vars)

## ---- Basis for the "ICT questionnaire implemented" flag ---------------------
## WLE scale indices (lower-case ict* with letters only, e.g. icthome, ictres)
## plus the ic177* time-spent block. A country that skipped the optional
## questionnaire is ~100% missing across all of these.
wle_scale_vars  <- grep("^ict[a-z]+$", ict_vars, value = TRUE)
flag_basis_vars <- intersect(c(wle_scale_vars, grep("^ic177q", ict_vars, value = TRUE)),
                             ict_vars)

progress("ICT vars (ic* only): %d | focal predictors: %d | flag-basis vars: %d | construct vars: %d.",
         length(ict_vars), length(focal_ict_vars), length(flag_basis_vars),
         length(construct_vars))

readr::write_csv(ict_candidates,
                 file.path(TAB_DIR, "ict_variable_dictionary.csv"))
readr::write_csv(construct_candidates,
                 file.path(TAB_DIR, "science_aspiration_variable_dictionary.csv"))
readr::write_csv(
  tibble::tibble(role = c(rep("focal_predictor", length(focal_ict_vars)),
                          rep("flag_basis", length(flag_basis_vars))),
                 variable = c(focal_ict_vars, flag_basis_vars)),
  file.path(TAB_DIR, "ict_focal_and_flag_variables.csv"))

## ---- 2.2 Per-country missingness on each ICT variable ----------------------
## getData with omittedLevels/defaultConditions FALSE so we measure RAW
## missingness (EdSurvey otherwise drops special/omitted codes as filtered rows).
country_ict_missing <- function(esdf) {
  present <- intersect(ict_vars, tolower(colnames(esdf)))
  miss <- setNames(rep(1, length(ict_vars)), ict_vars)  # absent var => 100% missing
  if (length(present)) {
    dat <- tryCatch(
      getData(esdf, varnames = present, dropOmittedLevels = FALSE,
              defaultConditions = FALSE, addAttributes = FALSE,
              dropUnusedLevels = FALSE),
      error = function(e) NULL)
    if (!is.null(dat) && nrow(dat)) {
      miss[present] <- vapply(dat[present],
                              function(x) mean(is.na(x)), numeric(1))
    }
  }
  miss
}

progress("Computing ICT missingness for %d countries...", length(pisa_by_country))
miss_mat <- t(vapply(pisa_by_country, country_ict_missing,
                     numeric(length(ict_vars))))
miss_mat <- as.data.frame(miss_mat)
miss_mat[] <- lapply(miss_mat, function(x) round(100 * x, 1))  # as % missing

ict_audit <- tibble::tibble(country = names(pisa_by_country)) %>%
  dplyr::bind_cols(miss_mat)

## ---- 2.3 Flag "full ICT" countries -----------------------------------------
## Share of FLAG-BASIS vars (WLE scales + ic177* time-spent) effectively NOT
## administered (missing >= threshold). Computed on the flag basis only, not the
## whole ic* set, so school-context or rarely-answered items don't muddy it.
flag_cols <- intersect(flag_basis_vars, names(miss_mat))
not_admin_share <- apply(
  miss_mat[, flag_cols, drop = FALSE], 1,
  function(row) mean(row >= 100 * ICT_NOT_ADMINISTERED_THRESHOLD, na.rm = TRUE)
)
ict_audit <- ict_audit %>%
  dplyr::mutate(
    share_ict_not_administered = round(not_admin_share, 3),
    is_full_ict = share_ict_not_administered < ICT_FULL_MAX_MISSING_SHARE,
    .after = country
  )

readr::write_csv(ict_audit,
                 file.path(TAB_DIR, "ict_missingness_by_country.csv"))

progress("Full-ICT countries: %d of %d.",
         sum(ict_audit$is_full_ict), nrow(ict_audit))
summarise_df(ict_audit, "ict_audit")
