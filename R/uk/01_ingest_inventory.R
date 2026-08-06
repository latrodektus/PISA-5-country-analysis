## ---------------------------------------------------------------------------
## 01_ingest_inventory.R  --  read every .dta in raw_data/ and inventory it
##
## Purpose: BEFORE designing the extraction, dump what is actually in the MCS
## download so the harmonised mapping is built against real variables. Writes:
##   outputs/mcs_variable_inventory.csv   (one row per variable, all files)
##   outputs/mcs_keyword_shortlist.csv    (variables matching topic keywords)
##   outputs/reports/01_ingest_inventory.md
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

files <- list_dta()
if (!length(files)) stop(
  "No .dta files found under '", RAW_DIR, "'. Download MCS SN 8156 (Stata) from the UK Data Service ",
  "and unzip it into MCS/raw_data/. See MCS/README.md.")

progress("found %d .dta file(s) under %s", length(files), RAW_DIR)

inv_rows <- list()
for (path in files) {
  fname <- sub(paste0("^", RAW_DIR, "/?"), "", path)
  df <- tryCatch(read_stata_any(path), error = function(e) { progress("SKIP %s (%s)", fname, conditionMessage(e)); NULL })
  if (is.null(df)) next
  progress("read %s : %d rows x %d cols", fname, nrow(df), ncol(df))
  for (v in names(df)) {
    col <- df[[v]]
    nonmiss <- sum(!is.na(col))
    ex <- unique(col[!is.na(col)]); ex <- utils::head(ex, 4)
    inv_rows[[length(inv_rows) + 1]] <- data.frame(
      file = fname, variable = v, label = var_label(col),
      class = paste(class(col), collapse = "/"),
      n_nonmissing = nonmiss, n_distinct = length(unique(col[!is.na(col)])),
      example_values = paste(format(ex), collapse = " | "),
      stringsAsFactors = FALSE)
  }
}
inventory <- do.call(rbind, inv_rows)
write_csv(inventory, file.path(OUT_DIR, "mcs_variable_inventory.csv"))
progress("wrote %s (%d variables across %d files)",
         file.path(OUT_DIR, "mcs_variable_inventory.csv"), nrow(inventory), length(files))

## ---- keyword shortlist: flag likely-relevant variables ----------------------
patterns <- c(
  occupation_aspiration = "job|occupation|aspir|career|when.*grow|like to do|expect.*work|soc2010|soc 2010|isco",
  gaming                = "game|gaming|gamer|console|playstation|xbox|video.?game",
  social_media_internet = "social.?media|social.?network|facebook|instagram|snapchat|messag|chat|internet|online|screen",
  time_use_diary        = "diary|time.?use|episode|activity.*slot|minutes",
  sex_gender            = "\\bsex\\b|gender|female|male|girl|boy",
  ses_parent            = "nssec|ns-sec|social.?class|income|parent.*occup|educ|qualif|imd|deprivation",
  attainment            = "ks2|ks3|key stage|attain|grade|cognit|vocab|score|test",
  id_weight             = "mcsid|\\bid\\b|pnum|cnum|weight|wt|stratum|psu|sptn00")
hay <- tolower(paste(inventory$variable, ifelse(is.na(inventory$label), "", inventory$label)))
short <- list()
for (topic in names(patterns)) {
  hit <- grepl(patterns[[topic]], hay, perl = TRUE)
  if (any(hit)) { s <- inventory[hit, ]; s$topic <- topic; short[[topic]] <- s }
}
shortlist <- if (length(short)) do.call(rbind, short) else inventory[0, ]
if (nrow(shortlist)) shortlist <- shortlist[, c("topic", setdiff(names(shortlist), "topic"))]
write_csv(shortlist, file.path(OUT_DIR, "mcs_keyword_shortlist.csv"))

## ---- markdown summary -------------------------------------------------------
lines <- c("# MCS ingestion inventory", paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           sprintf("Files read: %d. Variables catalogued: %d.", length(files), nrow(inventory)), "",
           "## Files", paste0("- ", unique(inventory$file)), "",
           "## Keyword-flagged variable counts (likely relevant)")
for (topic in names(patterns)) {
  n <- sum(shortlist$topic == topic)
  lines <- c(lines, sprintf("- %s: %d", topic, n))
}
lines <- c(lines, "", "Full lists: outputs/mcs_variable_inventory.csv and outputs/mcs_keyword_shortlist.csv",
           "Send these back to design the harmonised extraction (02_extract_mcs.R).")
writeLines(lines, file.path(REP_DIR, "01_ingest_inventory.md"), useBytes = TRUE)
progress("done. Review outputs/mcs_keyword_shortlist.csv next.")
