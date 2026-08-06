## =============================================================================
## 00_setup.R  --  Packages, paths, and shared helpers
## PISA 2022 digital-technology / STEM country-selection project
## =============================================================================
## Run every script from the PISA-R/ project root (this is the working
## directory). The master script run_all.R sources the numbered scripts in
## order within a single R session so the loaded data object persists.
## =============================================================================

options(stringsAsFactors = FALSE)

## ---- 0.1 Packages -----------------------------------------------------------
required_pkgs <- c("EdSurvey", "tidyverse", "ggplot2", "ggrepel", "haven")

install_if_missing <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing, repos = "https://cloud.r-project.org")
  }
}
install_if_missing(required_pkgs)

suppressPackageStartupMessages({
  library(EdSurvey)
  library(tidyverse)   # includes ggplot2, dplyr, tidyr, readr, etc.
  library(ggrepel)
  library(haven)
})

## ---- 0.2 Paths --------------------------------------------------------------
PROJECT_ROOT  <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

## Download target: a local folder called "pisa_data" in the working directory.
## EdSurvey::downloadPISA() writes into <root>/PISA/2022, so the read path is:
PISA_DATA_DIR <- file.path(PROJECT_ROOT, "pisa_data")
PISA_READ_PATH <- file.path(PISA_DATA_DIR, "PISA", "2022")

OUT_DIR  <- file.path(PROJECT_ROOT, "outputs")
TAB_DIR  <- file.path(OUT_DIR, "tables")
FIG_DIR  <- file.path(OUT_DIR, "figures")
DATA_DIR <- file.path(PROJECT_ROOT, "data")

for (d in c(PISA_DATA_DIR, OUT_DIR, TAB_DIR, FIG_DIR, DATA_DIR)) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

## ---- 0.3 Project constants --------------------------------------------------
## EdSurvey lower-cases all PISA variable names on read.
STU_WEIGHT  <- "w_fstuwt"   # student final weight (use throughout)
GENDER_VAR  <- "st004d01t"  # 1 = Female, 2 = Male (labelled "Female"/"Male")
ESCS_VAR    <- "escs"       # index of economic, social and cultural status
STU_ID_VAR  <- "cntstuid"   # within-country student ID
CNT_VAR     <- "cnt"        # alpha-3 country/economy code (ISO-style)

## Plausible-value construct names recognised by EdSurvey for PISA:
##   "scie" (science), "math" (mathematics), "read" (reading).
## NOTE: PISA 2022 ships 10 PVs per domain (PV1..PV10) -- NOT 5. Never average
## PVs by hand. lm.sdf()/edsurveyTable() pool all PVs with Rubin's rules.
PV_SCIENCE <- "scie"
PV_MATH    <- "math"

## Focal leisure video-gaming exposure item (ICT Familiarity questionnaire):
## "How much time spent: Play video-games (smartphone, console, online/apps)".
## NOT a cm*/cma* cognitive-test log variable.
ICT_GAMING_VAR <- "ic177q01ja"

## A country is treated as having NOT administered an ICT item if its missing
## rate on that item is at/above this threshold (the optional ICT questionnaire
## leaves ~100% missing in countries that skipped it).
ICT_NOT_ADMINISTERED_THRESHOLD <- 0.95
## "Full ICT" country = fewer than this share of ICT vars not administered.
ICT_FULL_MAX_MISSING_SHARE     <- 0.25

## ---- 0.4 Helpers ------------------------------------------------------------
progress <- function(fmt, ...) {
  message(sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), sprintf(fmt, ...)))
}

## Print a compact "this step finished" summary for a data frame.
summarise_df <- function(df, label) {
  progress("%s -> %d rows x %d cols", label, nrow(df), ncol(df))
  invisible(df)
}

## Pull the per-country edsurvey.data.frame objects out of an
## edsurvey.data.frame.list (what readPISA returns for >1 country).
country_list <- function(esdf_list) {
  if (inherits(esdf_list, "edsurvey.data.frame")) {
    lst <- list(esdf_list)
  } else {
    lst <- esdf_list$datalist
  }
  names(lst) <- vapply(lst, function(x) as.character(x$country), character(1))
  lst
}

## Weighted mean + SE of a (possibly plausible-valued) variable, pooled
## correctly by EdSurvey. Returns c(est, se). Uses the intercept-only model:
## the intercept of lm.sdf(y ~ 1) is the survey-weighted mean with proper
## PV + replicate-weight standard errors.
svy_mean_se <- function(esdf, yvar, weight = STU_WEIGHT) {
  out <- tryCatch({
    m <- lm.sdf(stats::as.formula(paste(yvar, "~ 1")), data = esdf,
                weightVar = weight, verbose = FALSE)
    cm <- summary(m, verbose = FALSE)$coefmat
    c(est = unname(cm[1, "coef"]), se = unname(cm[1, "se"]))
  }, error = function(e) c(est = NA_real_, se = NA_real_))
  out
}

## Gender gap (girls minus boys) on a PV outcome, with a proper SE.
## Fits lm.sdf(y ~ gender); the gender coefficient SE is the gap SE directly.
svy_gender_gap <- function(esdf, yvar = PV_SCIENCE, weight = STU_WEIGHT) {
  tryCatch({
    m <- lm.sdf(stats::as.formula(paste(yvar, "~", GENDER_VAR)), data = esdf,
                weightVar = weight, verbose = FALSE)
    cm <- summary(m, verbose = FALSE)$coefmat
    if (nrow(cm) < 2) return(c(gap = NA_real_, se = NA_real_))
    ## Row 2 is the single gender slope. PISA gender labels are FEMALE/MALE
    ## (uppercase; reference = FEMALE), so the row is e.g. "st004d01tMALE" and
    ## the coef is MALE - FEMALE. The coefficient is for the NON-reference
    ## level; derive direction so we always return girls - boys.
    slope_name <- rownames(cm)[2]
    coef <- unname(cm[2, "coef"]); se <- unname(cm[2, "se"])
    ## NB "FEMALE" also ends in "male", so test for female explicitly.
    is_female_slope <- grepl("female", slope_name, ignore.case = TRUE)
    c(gap = if (is_female_slope) coef else -coef, se = se)
  }, error = function(e) c(gap = NA_real_, se = NA_real_))
}

progress("Setup complete. Project root: %s", PROJECT_ROOT)
