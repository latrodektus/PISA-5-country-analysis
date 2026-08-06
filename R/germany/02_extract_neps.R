## ---------------------------------------------------------------------------
## 02_extract_neps.R  --  build the harmonised NEPS (Germany) analysis frame
##
## One row per Starting-Cohort-4 student at WAVE 1 (Grade 9, 2010), mirroring the
## LSAY / MCS Phase-2 constructs:
##   - SPINE: narrow STEM aspiration from the student's first occupational
##     aspiration coded in ISCO-08 (tf00070_g4) -> sub-major 21/25/31/35, health
##     22/32 SEPARATE (the SAME rule as PISA/LSAY; ISCO is native here, no crosswalk).
##   - GAMING: PC-game frequency by type (t10117a/b/c) -> mean z.
##   - "SOCIAL/ONLINE": internet leisure use (t10116d) + ICT social-contact motive
##     (t10107a-c).  NB 2010 wave has no Facebook-style item -> this is a PROXY.
##   - gender (tx80501), parental HISEI (ISEI-08, max of parent+partner), and the
##     no-STEM-family flag (parent ISCO-08), plus the survey design (w_t1, ID_i, stratum).
##
## Output: processed_data/neps_analysis.rds (+ console STEM-rate-by-sex check)
## Run from the NEPS/ root, after 00_setup.R.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("haven", quietly = TRUE)) stop("install.packages('haven')")

f_dta  <- function(name) { h <- list.files(RAW_DIR, pattern = paste0("^", name, ".*\\.dta$"),
                          recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
                          if (!length(h)) stop("missing NEPS file: ", name); h[1] }
read_cols <- function(name, cols) {
  p <- f_dta(name)
  df <- tryCatch(as.data.frame(haven::read_dta(p, col_select = tidyselect::any_of(cols))),
                 error = function(e) NULL)
  if (is.null(df)) { df <- read_stata_any(p); df <- df[, intersect(cols, names(df)), drop = FALSE] }
  df
}
nn  <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x < 0] <- NA_real_; x }  # NEPS neg = missing
zsc <- function(x) { x <- suppressWarnings(as.numeric(x)); s <- stats::sd(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - mean(x, na.rm = TRUE)) / s else rep(NA_real_, length(x)) }
agg_by <- function(d, id, v, fun) { x <- nn(d[[v]]); a <- tapply(x, d[[id]], function(z)
  if (all(is.na(z))) NA_real_ else fun(z, na.rm = TRUE)); data.frame(ID_t = as.numeric(names(a)), val = as.numeric(a)) }

## ---- target survey, WAVE 1 (aspiration + gaming + internet) -----------------
GAME <- c("t10117a", "t10117b", "t10117c")           # online-RPG / skill-strategy / other PC games
SOC  <- c("t10116d", "t10107a", "t10107b", "t10107c") # internet leisure + ICT social-contact motive (proxy)
pt <- read_cols("SC4_pTarget_D", c("ID_t", "wave", "tf00070_g4", GAME, SOC))
pt <- pt[!is.na(pt$wave) & pt$wave == 1, , drop = FALSE]

## SPINE: ISCO-08 -> narrow STEM (sub-major 21/25/31/35), health 22/32 separate
isco <- suppressWarnings(as.numeric(pt$tf00070_g4)); isco[isco < 100] <- NA_real_
submajor <- ifelse(is.na(isco), NA_real_, isco %/% 100)
STEM_SUB <- c(21, 25, 31, 35); HEALTH_SUB <- c(22, 32)
pt$stem_aspiration   <- ifelse(is.na(submajor), NA_integer_, as.integer(submajor %in% STEM_SUB))
pt$health_aspiration <- ifelse(is.na(submajor), NA_integer_, as.integer(submajor %in% HEALTH_SUB))
pt$gaming_z <- zsc(rowMeans(sapply(GAME, function(v) nn(pt[[v]])), na.rm = TRUE))
pt$social_z <- zsc(rowMeans(sapply(SOC,  function(v) nn(pt[[v]])), na.rm = TRUE))   # PROXY (see header)
pt <- pt[, c("ID_t", "stem_aspiration", "health_aspiration", "gaming_z", "social_z")]

## ---- gender (CohortProfile; 1=male, 2=female) ------------------------------
cp <- read_cols("SC4_CohortProfile_D", c("ID_t", "tx80501"))
cp$g <- nn(cp$tx80501)
gender <- aggregate(g ~ ID_t, data = cp, FUN = function(z) z[which(!is.na(z))[1]])
gender$gender <- factor(ifelse(gender$g == 1, "Male", ifelse(gender$g == 2, "Female", NA)),
                        levels = c("Female", "Male"))

## ---- parental SES: HISEI (ISEI-08) + no-STEM-family (parent ISCO-08) --------
pp <- read_cols("SC4_pParent_D", c("ID_t", "p731904_g14", "p731954_g14", "p731904_g4", "p731954_g4"))
hisei <- merge(agg_by(pp, "ID_t", "p731904_g14", max), agg_by(pp, "ID_t", "p731954_g14", max),
               by = "ID_t", all = TRUE, suffixes = c("_r", "_p"))
hisei$hisei <- pmax(hisei$val_r, hisei$val_p, na.rm = TRUE)
## parent in a STEM occupation? (either parent ISCO-08 sub-major in STEM set)
psub <- function(v) { x <- nn(pp[[v]]); ifelse(is.na(x), NA_real_, x %/% 100) }
pp$par_stem <- as.integer((psub("p731904_g4") %in% STEM_SUB) | (psub("p731954_g4") %in% STEM_SUB))
nostem <- aggregate(par_stem ~ ID_t, data = pp, FUN = function(z) as.integer(!any(z == 1, na.rm = TRUE)))
names(nostem)[2] <- "no_stem_family"

## ---- design: wave-1 weight, PSU (institution), stratum ---------------------
wt <- read_cols("SC4_Weights_D", c("ID_t", "ID_i", "stratum_exp", "w_t1"))

## ---- merge to one row per student ------------------------------------------
d <- merge(pt, gender[, c("ID_t", "gender")], by = "ID_t", all.x = TRUE, sort = FALSE)
d <- merge(d, hisei[, c("ID_t", "hisei")], by = "ID_t", all.x = TRUE, sort = FALSE)
d <- merge(d, nostem, by = "ID_t", all.x = TRUE, sort = FALSE)
d <- merge(d, wt, by = "ID_t", all.x = TRUE, sort = FALSE)
d$hisei_z   <- zsc(d$hisei)
d$weight_de <- suppressWarnings(as.numeric(d$w_t1))

saveRDS(d, file.path(PROC_DIR, "neps_analysis.rds"))
write_csv(d[1:min(50, nrow(d)), ], file.path(OUT_DIR, "neps_analysis_preview.csv"))

## ---- validation: weighted STEM/health aspiration rate by sex ---------------
wrate <- function(idx, y) { w <- d$weight_de[idx]; yy <- d[[y]][idx]
  ok <- !is.na(yy) & !is.na(w); if (!sum(ok)) return(NA); sum(w[ok] * yy[ok]) / sum(w[ok]) }
for (g in c("Female", "Male")) {
  idx <- !is.na(d$gender) & d$gender == g
  progress("%s: STEM %.1f%% | health %.1f%% (n=%d)", g, 100 * wrate(idx, "stem_aspiration"),
           100 * wrate(idx, "health_aspiration"), sum(idx & !is.na(d$stem_aspiration)))
}
progress("compare Phase-1 PISA Germany: F 5.5%% / M 9.5%%  (small gap, near-parity end)")
progress("NOTE: social_z is a 2010-era internet/ICT proxy, not Facebook-style social media.")
progress("saved processed_data/neps_analysis.rds (n=%d wave-1 students)", nrow(d))
