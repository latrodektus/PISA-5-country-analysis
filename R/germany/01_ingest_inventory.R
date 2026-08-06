## ---------------------------------------------------------------------------
## 01_ingest_inventory.R  --  read every .dta in raw_data/ and inventory it
##
## NEPS SC4 spreads constructs across many files, so this catalogues all of them
## BEFORE designing the extraction. Writes:
##   outputs/neps_variable_inventory.csv   (one row per variable, all files)
##   outputs/neps_keyword_shortlist.csv    (variables matching EN/DE topic keywords)
##   outputs/reports/01_ingest_inventory.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

files <- list_dta()
if (!length(files)) stop(
  "No .dta files found under '", RAW_DIR, "'. Download the NEPS SC4 (Grade 9) SUF in Stata format ",
  "(after your Data Use Agreement) and unzip it into NEPS/raw_data/. See NEPS/README.md.")

progress("found %d .dta file(s) under %s", length(files), RAW_DIR)

inv_rows <- list()
for (path in files) {
  fname <- sub(paste0("^", RAW_DIR, "/?"), "", path)
  df <- tryCatch(read_stata_any(path), error = function(e) { progress("SKIP %s (%s)", fname, conditionMessage(e)); NULL })
  if (is.null(df)) next
  progress("read %s : %d rows x %d cols", fname, nrow(df), ncol(df))
  for (v in names(df)) {
    col <- df[[v]]
    ex <- utils::head(unique(col[!is.na(col)]), 4)
    inv_rows[[length(inv_rows) + 1]] <- data.frame(
      file = fname, variable = v, label = var_label(col),
      class = paste(class(col), collapse = "/"),
      n_nonmissing = sum(!is.na(col)), n_distinct = length(unique(col[!is.na(col)])),
      example_values = paste(format(ex), collapse = " | "),
      stringsAsFactors = FALSE)
  }
}
inventory <- do.call(rbind, inv_rows)
write_csv(inventory, file.path(OUT_DIR, "neps_variable_inventory.csv"))
progress("wrote %s (%d variables across %d files)",
         file.path(OUT_DIR, "neps_variable_inventory.csv"), nrow(inventory), length(files))

## ---- bilingual (EN/DE) keyword shortlist ------------------------------------
patterns <- c(
  occupation_aspiration = "occupation|aspir|career|isco|kldb|beruf|berufswunsch|wunschberuf|t\\w*occ",
  gaming                = "game|gaming|gamer|computerspiel|spielkonsole|video.?game|zocken",
  social_media_internet = "social.?media|social.?network|facebook|chat|messeng|internet|online|soziale netzwerke|smartphone|handy",
  media_time_use        = "media|medien|screen|bildschirm|fernsehen|tv|freizeit|leisure|hours|stunden|dauer",
  sex_gender            = "\\bsex\\b|gender|geschlecht|female|male|weiblich|männlich",
  ses_parent            = "isei|escs|class|schicht|income|einkommen|parent|eltern|education|bildung|qualif|abschluss",
  competence_track      = "ict|scientif|literacy|kompetenz|competenc|wle|schulform|track|gymnasium|realschul|noten|grade",
  id_weight             = "id_t|\\bid\\b|wave|welle|weight|gewicht|design|psu|stratum")
hay <- tolower(paste(inventory$variable, ifelse(is.na(inventory$label), "", inventory$label)))
short <- list()
for (topic in names(patterns)) {
  hit <- grepl(patterns[[topic]], hay, perl = TRUE)
  if (any(hit)) { s <- inventory[hit, ]; s$topic <- topic; short[[topic]] <- s }
}
shortlist <- if (length(short)) do.call(rbind, short) else inventory[0, ]
if (nrow(shortlist)) shortlist <- shortlist[, c("topic", setdiff(names(shortlist), "topic"))]
write_csv(shortlist, file.path(OUT_DIR, "neps_keyword_shortlist.csv"))

## ---- markdown summary -------------------------------------------------------
lines <- c("# NEPS SC4 ingestion inventory", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           sprintf("Files read: %d. Variables catalogued: %d.", length(files), nrow(inventory)), "",
           "## Files", paste0("- ", unique(inventory$file)), "",
           "## Keyword-flagged variable counts (likely relevant)")
for (topic in names(patterns)) lines <- c(lines, sprintf("- %s: %d", topic, sum(shortlist$topic == topic)))
lines <- c(lines, "", "Full lists: outputs/neps_variable_inventory.csv and outputs/neps_keyword_shortlist.csv",
           "Send these back to design the harmonised extraction (02_extract_neps.R).")
writeLines(lines, file.path(REP_DIR, "01_ingest_inventory.md"), useBytes = TRUE)
progress("done. Review outputs/neps_keyword_shortlist.csv next.")
