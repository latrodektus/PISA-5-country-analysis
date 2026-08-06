## ---------------------------------------------------------------------------
## 00_setup.R  --  KELS 2013 (Korea) Phase-2 case: paths, helpers, SPSS reader
## Run all KELS scripts FROM THE KELS/ ROOT (the folder containing raw/ and R/).
## Data are SPSS .sav with Korean labels. Key wave: Year 5 (2017) = Grade 9 (중3).
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)

RAW_DIR  <- "raw"                          # user dropped data in KELS/raw/
DATA_DIR <- "data"                         # occupation_stem_map.csv lives here
PROC_DIR <- "processed_data"
OUT_DIR  <- "outputs"
TAB_DIR  <- file.path(OUT_DIR, "tables")
REP_DIR  <- file.path(OUT_DIR, "reports")
for (d in c(DATA_DIR, PROC_DIR, OUT_DIR, TAB_DIR, REP_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(RAW_DIR)) stop("Run from the KELS/ root: cannot find '", RAW_DIR, "'. See KELS/README.md.")

progress  <- function(fmt, ...) message(sprintf(paste0("[KELS] ", fmt), ...))
write_csv <- function(d, path) { utils::write.csv(d, path, row.names = FALSE, na = "", fileEncoding = "UTF-8"); invisible(path) }
num       <- function(x) suppressWarnings(as.numeric(x))

## Read an SPSS .sav (KELS ships SPSS with Korean labels). haven keeps labels/encoding.
read_sav_any <- function(path) {
  if (!requireNamespace("haven", quietly = TRUE)) stop("install.packages('haven')")
  as.data.frame(haven::read_sav(path, encoding = "CP949"))
}
## Locate a .sav by a filename fragment (filenames contain mixed Korean/mojibake;
## match on the stable ASCII part, e.g. 'L2Y5S', 'L2Y5P').
find_sav <- function(frag) {
  h <- list.files(RAW_DIR, pattern = frag, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  h <- h[grepl("\\.sav$", h, ignore.case = TRUE)]
  if (!length(h)) stop("KELS file matching '", frag, "' not found under ", RAW_DIR)
  h[which.min(nchar(h))]
}

progress("setup loaded; raw=%s", normalizePath(RAW_DIR, mustWork = FALSE))
