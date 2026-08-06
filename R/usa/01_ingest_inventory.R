## ---------------------------------------------------------------------------
## 01_ingest_inventory.R  --  read every .dta in raw_data/ and inventory it
## Writes: outputs/hsls_variable_inventory.csv, outputs/hsls_keyword_shortlist.csv,
##         outputs/reports/01_ingest_inventory.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

files <- list_dta()
if (!length(files)) stop("No .dta under '", RAW_DIR, "'. Download HSLS:09 (ICPSR 36423) in Stata and ",
                         "unzip into USA/raw_data/. See USA/README.md.")
progress("found %d .dta file(s) under %s", length(files), RAW_DIR)

## The HSLS:09 student file is ~800 MB and ~6,600 columns. Reading it in full just to
## catalogue variables is wasteful, so cap rows: column names + labels are complete
## regardless; coverage counts below are from the first INV_SAMPLE rows for big files.
INV_SAMPLE <- 5000
read_inv <- function(path) {
  big <- isTRUE(file.info(path)$size > 50e6)
  if (requireNamespace("haven", quietly = TRUE)) {
    df <- tryCatch(as.data.frame(haven::read_dta(path, n_max = if (big) INV_SAMPLE else Inf)),
                   error = function(e) NULL)
    if (!is.null(df)) return(df)
  }
  read_stata_any(path)
}

inv_rows <- list()
for (path in files) {
  fname <- sub(paste0("^", RAW_DIR, "/?"), "", path)
  df <- tryCatch(read_inv(path), error = function(e) { progress("SKIP %s (%s)", fname, conditionMessage(e)); NULL })
  if (is.null(df)) next
  progress("read %s : %d rows x %d cols", fname, nrow(df), ncol(df))
  for (v in names(df)) {
    col <- df[[v]]; ex <- utils::head(unique(col[!is.na(col)]), 4)
    inv_rows[[length(inv_rows) + 1]] <- data.frame(
      file = fname, variable = v, label = var_label(col), class = paste(class(col), collapse = "/"),
      n_nonmissing = sum(!is.na(col)), n_distinct = length(unique(col[!is.na(col)])),
      example_values = paste(format(ex), collapse = " | "), stringsAsFactors = FALSE)
  }
}
inventory <- do.call(rbind, inv_rows)
write_csv(inventory, file.path(OUT_DIR, "hsls_variable_inventory.csv"))
progress("wrote inventory (%d variables across %d files)", nrow(inventory), length(files))

## ---- keyword shortlist (HSLS naming: S1... items, X1... composites) ----------
patterns <- c(
  occupation_aspiration = "occupation|career|expect.*(job|30)|job.*age 30|30occ|stem.*occ|plan.*career|aspir",
  gaming                = "video game|videogame|gaming|hours.*game|play.*game|hrgame|game.?play",
  social_online         = "online|internet|chat|surf|social|hrsocial|hronline",
  screen_time_use       = "hours.*spend|time spend|tv|television|movies|leisure|hrtv|screen",
  sex_gender            = "\\bsex\\b|gender|female|male",
  ses                   = "\\bses\\b|socioeconomic|income|poverty|parent.*educat|parent.*occup|x1ses|sesq",
  stem_science          = "\\bstem\\b|science identity|math identity|science person|math person|efficac|scienceutil",
  id_weight             = "stu_id|student id|\\bid\\b|w1student|w2student|weight|\\bbrr\\b|replicate|w1w1")
hay <- tolower(paste(inventory$variable, ifelse(is.na(inventory$label), "", inventory$label)))
short <- list()
for (topic in names(patterns)) { hit <- grepl(patterns[[topic]], hay, perl = TRUE)
  if (any(hit)) { s <- inventory[hit, ]; s$topic <- topic; short[[topic]] <- s } }
shortlist <- if (length(short)) do.call(rbind, short) else inventory[0, ]
if (nrow(shortlist)) shortlist <- shortlist[, c("topic", setdiff(names(shortlist), "topic"))]
write_csv(shortlist, file.path(OUT_DIR, "hsls_keyword_shortlist.csv"))

lines <- c("# HSLS:09 ingestion inventory", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           sprintf("Files read: %d. Variables catalogued: %d.", length(files), nrow(inventory)), "",
           "## Keyword-flagged variable counts (likely relevant)")
for (topic in names(patterns)) lines <- c(lines, sprintf("- %s: %d", topic, sum(shortlist$topic == topic)))
lines <- c(lines, "", "Full lists: outputs/hsls_variable_inventory.csv and outputs/hsls_keyword_shortlist.csv",
           "Send these back to design 02_extract_usa.R.")
writeLines(lines, file.path(REP_DIR, "01_ingest_inventory.md"), useBytes = TRUE)
progress("done. Review outputs/hsls_keyword_shortlist.csv next.")
