## ---------------------------------------------------------------------------
## 00_setup.R  --  USA (HSLS:09) Phase-2 case: paths, helpers, Stata reader
## Run all USA scripts FROM THE USA/ ROOT (the folder containing raw_data/ and R/).
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)

RAW_DIR  <- "raw_data"
PROC_DIR <- "processed_data"
OUT_DIR  <- "outputs"
TAB_DIR  <- file.path(OUT_DIR, "tables")
REP_DIR  <- file.path(OUT_DIR, "reports")
for (d in c(PROC_DIR, OUT_DIR, TAB_DIR, REP_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(RAW_DIR)) stop("Run from the USA/ root: cannot find '", RAW_DIR, "'. See USA/README.md.")

progress <- function(fmt, ...) message(sprintf(paste0("[USA] ", fmt), ...))
write_csv <- function(d, path) { utils::write.csv(d, path, row.names = FALSE, na = "", fileEncoding = "UTF-8"); invisible(path) }

## HSLS:09 ships as Stata (ICPSR). haven reads it; foreign fallback for older formats.
read_stata_any <- function(path) {
  if (requireNamespace("haven", quietly = TRUE)) {
    df <- tryCatch(as.data.frame(haven::read_dta(path)), error = function(e) NULL)
    if (!is.null(df)) return(df)
  }
  if (requireNamespace("foreign", quietly = TRUE))
    return(foreign::read.dta(path, convert.factors = FALSE, warn.missing.labels = FALSE))
  stop("Need package 'haven' (preferred). install.packages('haven')")
}
var_label <- function(col) { lbl <- attr(col, "label"); if (is.null(lbl) || !nzchar(lbl)) NA_character_ else as.character(lbl) }
list_dta  <- function() list.files(RAW_DIR, pattern = "\\.dta$", recursive = TRUE, full.names = TRUE)

progress("setup loaded; raw=%s  outputs=%s", normalizePath(RAW_DIR, mustWork = FALSE),
         normalizePath(OUT_DIR, mustWork = FALSE))
