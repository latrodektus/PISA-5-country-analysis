## =============================================================================
## 01_download_load.R  --  STEP 1: Download & load PISA 2022 (all countries)
## =============================================================================

if (!exists("PROJECT_ROOT")) source("R/00_setup.R")

## ---- 1.1 Download (skipped if pisa_data/ is already populated) --------------
already_downloaded <- dir.exists(PISA_READ_PATH) &&
  length(list.files(PISA_READ_PATH, recursive = TRUE)) > 0

## EdSurvey's downloadPISA() only supports 2022 in newer builds. The CRAN
## release 4.0.7 can READ 2022 (readPISA) but CANNOT download it -- its
## downloader knows only 2000-2018. Detect this so we fail with instructions
## instead of a silent no-op.
download_supports_2022 <-
  any(grepl("2022", paste(deparse(EdSurvey::downloadPISA), collapse = "\n")))

if (already_downloaded) {
  progress("pisa_data already populated at %s -- skipping download.", PISA_READ_PATH)
} else if (download_supports_2022) {
  progress("Downloading the full PISA 2022 INTERNATIONAL database (several GB).")
  progress("This is large and can take a long time on the first run...")
  ## downloadPISA() creates <root>/PISA/2022/. database = "INT" = full intl file.
  EdSurvey::downloadPISA(root = PISA_DATA_DIR, years = 2022,
                         database = "INT", cache = FALSE)
  progress("Download complete.")
} else {
  stop(
    "EdSurvey ", as.character(packageVersion("EdSurvey")),
    " cannot download PISA 2022 (its downloadPISA() supports only 2000-2018).\n",
    "readPISA() DOES support 2022, so do ONE of:\n",
    "  1) Manually download the PISA 2022 'INT' SPSS (.sav) student/school files\n",
    "     from https://www.oecd.org/pisa/data/2022database/ and unzip them into:\n",
    "        ", PISA_READ_PATH, "\n",
    "     then re-run; the existing-data branch will read them.\n",
    "  2) Install a newer EdSurvey (GitHub dev) whose downloadPISA() supports 2022.\n",
    call. = FALSE
  )
}

## ---- 1.2 Read all available countries --------------------------------------
## countries = "*" loads every participating country/economy.
## readPISA() is LAZY: it reads metadata/codebooks, not the full microdata, so
## this is fast and memory-light. The student questionnaire is read and the
## SCHOOL questionnaire is merged automatically (by school id).
##
## NOTE on questionnaire merging:
##   * Student + School      -> merged automatically by readPISA().
##   * ICT Familiarity (opt) -> its items live in the student file; coverage is
##                              audited per-country in 02_ict_coverage_audit.R.
##   * Parent (optional)     -> NOT auto-merged by readPISA() and fielded by
##                              only a few economies in 2022. If you need parent
##                              items, read the parent file separately and merge
##                              on cntstuid; this project does not require it.
progress("Reading all PISA 2022 countries (cognitive = 'score')...")
pisa <- EdSurvey::readPISA(
  path      = PISA_READ_PATH,
  database  = "INT",
  countries = "*",
  cognitive = "score",
  verbose   = TRUE
)

## ---- 1.3 Per-country handles + confirmation --------------------------------
pisa_by_country <- country_list(pisa)         # named list of edsurvey.data.frames
country_names   <- names(pisa_by_country)

progress("Loaded %d countries/economies.", length(pisa_by_country))
progress("First few: %s", paste(utils::head(country_names, 6), collapse = ", "))

## Total unweighted student n across all countries (sanity check ~690k).
total_n <- sum(vapply(pisa_by_country, nrow, integer(1)))
progress("Total unweighted students across all countries: %s",
         format(total_n, big.mark = ","))
