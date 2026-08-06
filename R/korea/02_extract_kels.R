## ---------------------------------------------------------------------------
## 02_extract_kels.R  --  build the harmonised KELS (Korea) analysis frame
##
## One row per student at Year 5 (2017) = Grade 9, mirroring the other cases:
##   - SPINE: narrow STEM aspiration. The desired-occupation item (L2Y5S42) is
##     FREE KOREAN TEXT, so STEM/health/non-STEM is assigned via a transparent
##     lookup table (data/occupation_stem_map.csv) built and validated separately.
##     STEM = 과학/공학/IT/건축 등; HEALTH kept SEPARATE (의사·간호사·약사 등).
##   - GAMING: L2Y5S3604 (game/entertainment media-use time) -> z.
##   - SOCIAL/ONLINE: L2Y5S3603 (chat/messenger) + L2Y5S3605 (online communities) -> z.
##   - TOTAL screen (null control): L2Y5S3601..3605 -> z.
##   - gender (L2GENDER: 1=M,2=F), SES (household income L2Y5P07, parent file),
##     and the school cluster (L2Y5_SCHID) for design-based inference.
##
## Output: processed_data/kels_analysis.rds  (+ console STEM-rate-by-sex check)
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

neg_na <- function(x) { x <- num(x); x[x < 0] <- NA_real_; x }        # KELS negatives = missing
zsc    <- function(x) { x <- num(x); s <- stats::sd(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - mean(x, na.rm = TRUE)) / s else rep(NA_real_, length(x)) }

## ---- Year-5 student file ---------------------------------------------------
S <- read_sav_any(find_sav("L2Y5S"))
med <- c("L2Y5S3601","L2Y5S3602","L2Y5S3603","L2Y5S3604","L2Y5S3605")
keepS <- c("L2SID","L2GENDER","L2Y5_SCHID","L2Y5S42", med)
S <- S[, intersect(keepS, names(S)), drop = FALSE]

## SPINE: join the free-text occupation to the STEM/health lookup table
map_path <- file.path(DATA_DIR, "occupation_stem_map.csv")
if (!file.exists(map_path)) stop("missing ", map_path, " (the occupation->STEM lookup).")
occ_map <- utils::read.csv(map_path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
if (!"L2Y5S42" %in% names(occ_map)) names(occ_map)[1] <- "L2Y5S42"
occ_map$key <- trimws(as.character(occ_map$L2Y5S42))
S$key <- trimws(as.character(S$L2Y5S42))
S$category <- occ_map$category[match(S$key, occ_map$key)]     # stem / health / nonstem ; NA = undecided/missing
S$stem_aspiration   <- ifelse(is.na(S$category), NA_integer_, as.integer(S$category == "stem"))
S$health_aspiration <- ifelse(is.na(S$category), NA_integer_, as.integer(S$category == "health"))

## TECH
S$gaming_z <- zsc(neg_na(S$L2Y5S3604))
S$social_z <- zsc(rowMeans(sapply(c("L2Y5S3603","L2Y5S3605"), function(v) neg_na(S[[v]])), na.rm = TRUE))
tot <- rowSums(sapply(med, function(v) { x <- neg_na(S[[v]]); x[is.na(x)] <- 0; x }))
S$total_screen_z <- zsc(tot)

## gender (Female reference so the model term is Male)
S$gender <- stats::relevel(factor(ifelse(num(S$L2GENDER) == 1, "Male",
                          ifelse(num(S$L2GENDER) == 2, "Female", NA))), ref = "Female")

## ---- Year-5 parent file: household income -> SES ---------------------------
P <- read_sav_any(find_sav("L2Y5P"))
inc_col <- intersect(c("L2Y5P07"), names(P))
P <- P[, c("L2SID", inc_col), drop = FALSE]
if (length(inc_col)) P$income <- neg_na(P[[inc_col]]) else P$income <- NA_real_

d <- merge(S, P[, c("L2SID","income")], by = "L2SID", all.x = TRUE, sort = FALSE)
d$escs_z <- zsc(d$income)                                    # household income as SES proxy (z)
d$school <- d$L2Y5_SCHID                                     # sampling cluster (PSU)

saveRDS(d, file.path(PROC_DIR, "kels_analysis.rds"))
write_csv(d[1:min(50, nrow(d)), setdiff(names(d), "key")], file.path(OUT_DIR, "kels_analysis_preview.csv"))

## ---- validation: STEM/health aspiration rate by sex (unweighted) -----------
for (g in c("Female","Male")) {
  idx <- !is.na(d$gender) & d$gender == g & !is.na(d$stem_aspiration)
  progress("%s: STEM %.1f%% | health %.1f%% (n=%d)", g,
           100*mean(d$stem_aspiration[idx]), 100*mean(d$health_aspiration[idx]), sum(idx))
}
progress("compare Phase-1 PISA Korea: F 7.7%% / M 16.4%% (high-gap East-Asian case)")
progress("NOTE: STEM aspiration is coded from free-text occupation via data/occupation_stem_map.csv;")
progress("      no sampling weight located -> models use school-clustered design (svydesign ids=~school).")
progress("saved processed_data/kels_analysis.rds (n=%d)", nrow(d))
