## =============================================================================
## 00b_phase1b_helpers.R  --  Shared helpers for the Phase-1b analyses
## (STEM aspirations, technology-by-gender, gender-equality paradox)
## =============================================================================
## Sourced after 00_setup.R. Provides design-correct, gender-specific estimates
## for non-plausible-value outcomes (career WLE indices, expected-occupation
## codes, ICT time-use items) using PISA's 80 BRR replicate weights with Fay's
## adjustment (k = 0.5), the same scheme EdSurvey uses internally. (PV outcomes
## such as science/maths still go through lm.sdf in the earlier scripts.)
## =============================================================================

if (!exists("STU_WEIGHT")) source("R/00_setup.R")

## ---- weighted mean and Fay-BRR standard error -------------------------------
wmean <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (!any(keep)) return(NA_real_)
  sum(x[keep] * w[keep]) / sum(w[keep])
}

## PISA 2022 uses 80 Fay BRR replicate weights with k = 0.5.
brr_fay_se <- function(full_est, rep_ests, fay = 0.5) {
  rep_ests <- rep_ests[is.finite(rep_ests)]
  if (!length(rep_ests) || !is.finite(full_est)) return(NA_real_)
  sqrt(sum((rep_ests - full_est)^2) / (length(rep_ests) * (1 - fay)^2))
}

replicate_weight_names <- function(esdf) {
  grep("^w_fsturwt[0-9]+$", colnames(esdf), value = TRUE, ignore.case = TRUE)
}

## Normalise PISA gender (st004d01t) to "Female"/"Male" regardless of whether
## getData returns labels ("FEMALE"/"MALE") or codes (1 = Female, 2 = Male).
## NB check FEMALE first because "FEMALE" contains "MALE".
normalise_gender <- function(x) {
  s <- toupper(trimws(as.character(x)))
  out <- rep(NA_character_, length(s))
  out[grepl("FEMALE", s) | s == "1"] <- "Female"
  out[is.na(out) & (grepl("MALE", s) | s == "2")] <- "Male"
  out
}

## ---- generic gendered estimate with Fay-BRR inference -----------------------
## esdf        : one country's edsurvey.data.frame
## source_vars : variables getData must pull so `derive` can compute the outcome
## derive      : function(data.frame) -> numeric vector (0/1 for a rate, or an
##               ordinal/continuous value for a mean); NA allowed
## Returns one tibble row: female/male estimate, SE, n, and girls-minus-boys gap.
gendered_value_brrfay <- function(esdf, source_vars, derive, fay = 0.5) {
  rw   <- replicate_weight_names(esdf)
  need <- unique(c(source_vars, GENDER_VAR, STU_WEIGHT, rw))
  d <- tryCatch(
    getData(esdf, varnames = need, dropOmittedLevels = FALSE,
            defaultConditions = FALSE, addAttributes = FALSE),
    error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NULL)

  d$.y <- suppressWarnings(as.numeric(derive(d)))
  d$.g <- normalise_gender(d[[GENDER_VAR]])

  est_for <- function(wv, gsel) {
    idx <- !is.na(d$.y) & !is.na(d$.g) & d$.g == gsel
    wmean(d$.y[idx], suppressWarnings(as.numeric(d[[wv]][idx])))
  }
  res <- list()
  for (g in c("Female", "Male")) {
    full <- est_for(STU_WEIGHT, g)
    se   <- if (length(rw)) brr_fay_se(full, vapply(rw, est_for, numeric(1), gsel = g), fay) else NA_real_
    res[[g]] <- c(est = full, se = se,
                  n = sum(!is.na(d$.y) & !is.na(d$.g) & d$.g == g))
  }
  gap_full <- res[["Female"]]["est"] - res[["Male"]]["est"]
  gap_se <- if (length(rw)) {
    reps <- vapply(rw, function(wv) est_for(wv, "Female") - est_for(wv, "Male"), numeric(1))
    brr_fay_se(unname(gap_full), reps, fay)
  } else NA_real_
  tibble::tibble(
    female_est = unname(res[["Female"]]["est"]), female_se = unname(res[["Female"]]["se"]),
    female_n   = unname(res[["Female"]]["n"]),
    male_est   = unname(res[["Male"]]["est"]),   male_se   = unname(res[["Male"]]["se"]),
    male_n     = unname(res[["Male"]]["n"]),
    gap_girls_minus_boys = unname(gap_full), gap_se = unname(gap_se)
  )
}

## ---- occupation classification (matches the LSAY rule) ----------------------
## STEM sub-major groups: 21 science/engineering professionals, 25 ICT
## professionals, 31 science/engineering associate professionals, 35 ICT
## technicians. Health (22 health professionals, 32 health associate) kept
## separate, as in the Australian analysis.
##
## PISA's expected-occupation item (ocod3) may come back from EdSurvey either as
## numeric ISCO-08 codes OR as English ISCO occupation TITLES. classify_occupation()
## handles both: it uses the numeric sub-major group when a code is present, and
## falls back to English ISCO title keywords otherwise. The keyword fallback is
## approximate (a scoping measure); the numeric path is preferred and engages
## automatically when ocod3 is numeric.
STEM_TITLE_RE <- paste0(
  "engineer|scientist|physicist|chemist|biologist|geologist|astronom|",
  "mathematic|statistic|software|programmer|\\bdevelop|\\bICT\\b|",
  "information technolog|systems analyst|web (develop|techn)|network (techn|admin)|",
  "database|electronic|electrical|telecommunic|architect")
HEALTH_TITLE_RE <- paste0(
  "nurse|physician|\\bdoctor|\\bmedical|surgeon|dentist|pharmac|",
  "physiotherap|therapist|midwi|veterinar|paramedic|health profession|",
  "radiograph|optometr")

classify_occupation <- function(x) {
  s   <- trimws(as.character(x))
  num <- suppressWarnings(as.integer(substr(gsub("\\D", "", s), 1, 4)))
  s2  <- ifelse(is.na(num) | num <= 0, NA_integer_, num %/% 100L)
  res <- ifelse(!is.na(s2),
                ifelse(s2 %in% c(21L, 25L, 31L, 35L), "STEM",
                       ifelse(s2 %in% c(22L, 32L), "Health", "Other")),
                NA_character_)
  ti <- is.na(res) & nzchar(s) & !grepl("^(NA|N/?A|missing|invalid|999+|0+)$", s, ignore.case = TRUE)
  if (any(ti)) {
    res[ti] <- ifelse(grepl(STEM_TITLE_RE, s[ti], ignore.case = TRUE), "STEM",
                ifelse(grepl(HEALTH_TITLE_RE, s[ti], ignore.case = TRUE), "Health", "Other"))
  }
  res
}
derive_stem_occ   <- function(d, var = "ocod3") {
  cl <- classify_occupation(d[[var]]); ifelse(is.na(cl), NA_real_, as.numeric(cl == "STEM"))
}
derive_health_occ <- function(d, var = "ocod3") {
  cl <- classify_occupation(d[[var]]); ifelse(is.na(cl), NA_real_, as.numeric(cl == "Health"))
}

## Convert an ordinal/labelled time-use item to an integer rank (1 = lowest
## band). Used for the technology items, whose exact band midpoints vary; the
## rank captures "which gender uses more" without assuming hour values.
derive_ordinal_rank <- function(d, var) {
  x <- d[[var]]
  if (is.factor(x)) return(as.integer(x))
  suppressWarnings(as.integer(as.factor(x)))
}

progress("Phase-1b helpers loaded (gendered Fay-BRR estimates, ISCO classifier).")
