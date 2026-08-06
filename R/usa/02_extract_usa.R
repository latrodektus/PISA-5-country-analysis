## ---------------------------------------------------------------------------
## 02_extract_usa.R  --  build the harmonised USA (HSLS:09) analysis frame
##
## One row per base-year student, mirroring the LSAY/MCS/NEPS constructs:
##   - SPINE: narrow STEM aspiration from the student's expected occupation at age 30,
##     using NCES's STEM sub-domain flag X1STU30OCC_STEM1:
##        1 = Life/Physical Science, Engineering, Math, IT  -> STEM (core)
##        3 = Architecture, 6 = Unspecified STEM sub-domain  -> STEM
##        4 = Health  -> kept SEPARATE (not STEM)
##        0 = Non-STEM, 2 = Social Science, 5 = split        -> non-STEM
##        negatives / 9 (uncodeable)                          -> missing
##   - GAMING: S1HRVIDEO (hours playing video games, 6-band) -> z.
##   - SOCIAL/ONLINE: S1HRONLINE (hours chatting/surfing online) -> z.
##   - TOTAL screen (null control): video + online + TV -> z.
##   - gender (X1SEX), SES (X1SES composite), no-STEM-family (parent occ STEM flags),
##     and the BRR design (W1STUDENT + W1STUDENT001..200).
##
## Output: processed_data/usa_analysis.rds  (+ console STEM-rate-by-sex check)
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("haven", quietly = TRUE)) stop("install.packages('haven')")

student_dta <- {
  h <- list.files(RAW_DIR, pattern = "0002-Data\\.dta$", recursive = TRUE, full.names = TRUE)
  if (!length(h)) h <- list.files(RAW_DIR, pattern = "\\.dta$", recursive = TRUE, full.names = TRUE)
  h[which.max(file.info(h)$size)]                     # the big student-level file
}
REPS <- paste0("W1STUDENT", sprintf("%03d", 1:200))
keep <- c("STU_ID", "X1SEX", "X1SES", "S1HRVIDEO", "S1HRONLINE", "S1HRTV",
          "X1STU30OCC_STEM1", "X1MOMOCC_STEM1", "X1DADOCC_STEM1", "W1STUDENT", REPS)
d <- tryCatch(as.data.frame(haven::read_dta(student_dta, col_select = tidyselect::any_of(keep))),
              error = function(e) { df <- read_stata_any(student_dta); df[, intersect(keep, names(df))] })
progress("read %s : %d rows x %d cols", basename(student_dta), nrow(d), ncol(d))

num     <- function(x) suppressWarnings(as.numeric(x))
neg_na  <- function(x) { x <- num(x); x[x < 0] <- NA_real_; x }        # ordinal items: negatives = missing
ses_na  <- function(x) { x <- num(x); x[x <= -7] <- NA_real_; x }      # continuous composite: reserved codes only
zsc     <- function(x) { x <- num(x); s <- stats::sd(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - mean(x, na.rm = TRUE)) / s else rep(NA_real_, length(x)) }

## ---- spine: narrow STEM (health separate) ----------------------------------
STEM_CODES <- c(1, 3, 6); HEALTH_CODE <- 4; BAD <- c(-9, -8, -7, -6, -5, -4, 9)
occ <- num(d$X1STU30OCC_STEM1); occ[occ %in% BAD] <- NA_real_
d$stem_aspiration   <- ifelse(is.na(occ), NA_integer_, as.integer(occ %in% STEM_CODES))
d$health_aspiration <- ifelse(is.na(occ), NA_integer_, as.integer(occ == HEALTH_CODE))

## ---- tech + SES + gender ---------------------------------------------------
d$gaming_z  <- zsc(neg_na(d$S1HRVIDEO))
d$social_z  <- zsc(neg_na(d$S1HRONLINE))
tot <- rowSums(sapply(c("S1HRVIDEO","S1HRONLINE","S1HRTV"),
                      function(v) { x <- neg_na(d[[v]]); x[is.na(x)] <- 0; x }))
d$total_screen_z <- zsc(tot)
d$escs_z <- zsc(ses_na(d$X1SES))
d$gender <- stats::relevel(factor(ifelse(num(d$X1SEX) == 1, "Male",
                            ifelse(num(d$X1SEX) == 2, "Female", NA))), ref = "Female")

## ---- no-STEM-family (either parent's occupation in core STEM) --------------
mom <- num(d$X1MOMOCC_STEM1); dad <- num(d$X1DADOCC_STEM1)
par_stem <- (mom %in% STEM_CODES) | (dad %in% STEM_CODES)
par_known <- (mom %in% c(0, STEM_CODES, HEALTH_CODE, 2, 5)) | (dad %in% c(0, STEM_CODES, HEALTH_CODE, 2, 5))
d$no_stem_family <- ifelse(!par_known, NA_integer_, as.integer(!par_stem))

## ---- design weights --------------------------------------------------------
d$weight_us <- num(d$W1STUDENT)
for (r in REPS) if (r %in% names(d)) d[[r]] <- num(d[[r]])

saveRDS(d, file.path(PROC_DIR, "usa_analysis.rds"))
write_csv(d[1:min(50, nrow(d)), setdiff(names(d), REPS)], file.path(OUT_DIR, "usa_analysis_preview.csv"))

## ---- validation: weighted STEM/health rate by sex --------------------------
wrate <- function(idx, y) { w <- d$weight_us[idx]; yy <- d[[y]][idx]
  ok <- !is.na(yy) & !is.na(w) & w > 0; if (!sum(ok)) return(NA); sum(w[ok]*yy[ok]) / sum(w[ok]) }
for (g in c("Female", "Male")) {
  idx <- !is.na(d$gender) & d$gender == g
  progress("%s: STEM %.1f%% | health %.1f%% (n=%d)", g, 100*wrate(idx,"stem_aspiration"),
           100*wrate(idx,"health_aspiration"), sum(idx & !is.na(d$stem_aspiration)))
}
progress("compare Phase-1 PISA USA: F 6.7%% / M 15.7%%")
progress("saved processed_data/usa_analysis.rds (n=%d students; %d BRR replicate weights)",
         nrow(d), sum(REPS %in% names(d)))
