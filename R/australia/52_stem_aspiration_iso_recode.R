## ---------------------------------------------------------------------------
## 52_stem_aspiration_iso_recode.R  --  PHASE-1-MATCHED STEM aspiration outcome
##
## WHY: the project's existing aspiration flag `baseline_expected_stem_career_2015`
## is built from the ANZSCO code via the broad STEM Equity Monitor rule. It runs at
## ~36% with essentially NO gender gap (F 35.0% / M 37.7%) because it folds in
## health and other female-skewed fields. The PISA Phase-1 cross-national measure
## is the NARROW professional-STEM expected occupation (~12%, strong male skew),
## classified from the student's ISCO-08 expected-occupation code (ocod3) using
## sub-major groups 21/25/31/35, with health (22/32) kept SEPARATE.
##
## This script rebuilds the LSAY aspiration outcome on the SAME ISCO rule, so the
## Australian Phase-2 case (script 51) uses a spine directly comparable to Phase 1.
##
## SOURCE: raw LSAY core (read exactly as publication_pipeline/R/05 does):
##   raw_data/01. LSAY 2015 Cohort Version 9.0 (STATA)/2_LSAY_Y15_2024_STATA_100144_general.dta
##   ID = LSAYID ; expected occupation (ISCO-08, self) = OCOD3 (fallback ISCO08_S)
##
## OUTPUT: processed_data/lsay_y15_stem_aspiration_iso.rds
##   LSAYID, expected_isco_submajor, stem_aspiration_iso (1/0/NA),
##   health_aspiration_iso (1/0/NA), expected_isco_known (1/0)
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)
if (!requireNamespace("foreign", quietly = TRUE))
  stop("Package 'foreign' is required to read the Stata core file (same as stage 05).")

core_path <- file.path("raw_data", "01. LSAY 2015 Cohort Version 9.0 (STATA)",
                       "2_LSAY_Y15_2024_STATA_100144_general.dta")
if (!file.exists(core_path)) stop("Missing LSAY Y15 core file: ", core_path)

message("[52] Reading expected-occupation codes from ", core_path)
core <- foreign::read.dta(core_path, convert.factors = FALSE, warn.missing.labels = FALSE)

## --- pick the student's ISCO-08 expected-occupation code ---------------------
occ_col <- intersect(c("OCOD3", "ISCO08_S"), names(core))
if (!length(occ_col)) stop("[52] No ISCO-08 expected-occupation column (OCOD3 / ISCO08_S) found in core.")
occ_col <- occ_col[1]
if (!"LSAYID" %in% names(core)) stop("[52] LSAYID not found in core file.")
message("[52] Using expected-occupation column: ", occ_col)

## --- ISCO-08 sub-major from the 4-digit unit code ----------------------------
## Integer division by 100 returns the 2-digit sub-major for any 4-digit ISCO
## code, including leading-zero codes (e.g. "0110" -> 110 -> 1 = sub-major 01).
## Treat 0 and 9999 (and blanks/non-numeric) as not-codable -> NA.
raw_code <- trimws(as.character(core[[occ_col]]))
num <- suppressWarnings(as.integer(raw_code))
num[!is.finite(num) | num <= 0 | num == 9999] <- NA_integer_
submajor <- ifelse(is.na(num), NA_integer_, num %/% 100L)

STEM_SUBMAJORS   <- c(21L, 25L, 31L, 35L)   # sci/eng prof, ICT prof, sci/eng assoc, ICT tech
HEALTH_SUBMAJORS <- c(22L, 32L)             # health prof, health assoc (kept SEPARATE)

stem_aspiration_iso   <- ifelse(is.na(submajor), NA_integer_,
                                as.integer(submajor %in% STEM_SUBMAJORS))
health_aspiration_iso <- ifelse(is.na(submajor), NA_integer_,
                                as.integer(submajor %in% HEALTH_SUBMAJORS))

out <- data.frame(
  LSAYID = core$LSAYID,
  expected_isco_submajor = submajor,
  stem_aspiration_iso = stem_aspiration_iso,
  health_aspiration_iso = health_aspiration_iso,
  expected_isco_known = as.integer(!is.na(submajor))
)

dir.create("processed_data", showWarnings = FALSE, recursive = TRUE)
saveRDS(out, file.path("processed_data", "lsay_y15_stem_aspiration_iso.rds"))

## --- unweighted sanity check (weighted rate is reported by script 51) --------
known <- out[out$expected_isco_known == 1, ]
cat(sprintf("[52] ISCO expected-occupation codable: %d of %d (%.1f%%)\n",
            nrow(known), nrow(out), 100 * nrow(known) / nrow(out)))
cat(sprintf("[52] Unweighted STEM-aspiration rate (narrow ISCO 21/25/31/35): %.1f%%  | health (22/32): %.1f%%\n",
            100 * mean(known$stem_aspiration_iso), 100 * mean(known$health_aspiration_iso)))
cat("[52] Saved processed_data/lsay_y15_stem_aspiration_iso.rds\n")
cat("[52] NOTE: this is the Phase-1-matched NARROW spine; the broad ANZSCO flag\n")
cat("           baseline_expected_stem_career_2015 is retained for sensitivity.\n")
