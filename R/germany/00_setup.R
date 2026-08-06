## ---------------------------------------------------------------------------
## 00_setup.R  --  NEPS (Germany) Phase-2 case: paths, helpers, Stata reader
## Run all NEPS scripts FROM THE NEPS/ ROOT (the folder containing raw_data/ and R/).
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)

RAW_DIR  <- "raw_data"
PROC_DIR <- "processed_data"
OUT_DIR  <- "outputs"
TAB_DIR  <- file.path(OUT_DIR, "tables")
REP_DIR  <- file.path(OUT_DIR, "reports")
for (d in c(PROC_DIR, OUT_DIR, TAB_DIR, REP_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

if (!dir.exists(RAW_DIR))
  stop("Run from the NEPS/ root: cannot find '", RAW_DIR, "'. See NEPS/README.md.")

progress <- function(fmt, ...) message(sprintf(paste0("[NEPS] ", fmt), ...))

write_csv <- function(d, path) {
  utils::write.csv(d, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}

## Read a Stata .dta robustly: haven (handles Stata 13/14+ and keeps labels) with a
## foreign::read.dta fallback. NEPS SUF is distributed in Stata 14 -> haven is required.
read_stata_any <- function(path) {
  if (requireNamespace("haven", quietly = TRUE)) {
    df <- tryCatch(as.data.frame(haven::read_dta(path)), error = function(e) NULL)
    if (is.null(df))  # NEPS labels are Latin-1/Windows-1252 -> retry with explicit encoding
      df <- tryCatch(as.data.frame(haven::read_dta(path, encoding = "latin1")), error = function(e) NULL)
    if (!is.null(df)) return(df)
  }
  if (requireNamespace("foreign", quietly = TRUE)) {
    return(foreign::read.dta(path, convert.factors = FALSE, warn.missing.labels = FALSE))
  }
  stop("Need package 'haven' (preferred for NEPS Stata 14 files). install.packages('haven')")
}

var_label <- function(col) {
  lbl <- attr(col, "label")
  if (is.null(lbl) || !nzchar(lbl)) NA_character_ else as.character(lbl)
}

list_dta <- function() list.files(RAW_DIR, pattern = "\\.dta$", recursive = TRUE, full.names = TRUE)

progress("setup loaded; raw=%s  outputs=%s", normalizePath(RAW_DIR, mustWork = FALSE),
         normalizePath(OUT_DIR, mustWork = FALSE))
