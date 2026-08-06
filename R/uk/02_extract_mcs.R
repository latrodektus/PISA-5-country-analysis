## ---------------------------------------------------------------------------
## 02_extract_mcs.R  --  build the harmonised MCS (UK) analysis frame
##
## One row per cohort member, mirroring the LSAY Phase-2 constructs:
##   - SPINE outcome: narrow STEM aspiration from SOC2010 (3-digit), health SEPARATE
##     (the UK analogue of LSAY's ISCO rule). SOC211_AS_STEM toggles the one
##     ambiguous group (211 = natural AND social science) for a sensitivity check.
##   - TECH (primary = time-use diary, minutes/day): gaming, social media, total
##     digital; (robustness = self-report bands): gaming, social, TV.
##   - Gender, SES (income quintile, parental NS-SEC + education), and the survey
##     DESIGN variables (stratum, PSU, weight) for design-correct svyglm later.
##
## Output: processed_data/mcs_analysis.rds  (+ console STEM-rate-by-sex check)
## Run from the MCS/ root, after 00_setup.R.
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))
if (!requireNamespace("haven", quietly = TRUE)) stop("install.packages('haven')")

## ---- locate files (recursive; case-insensitive) ----------------------------
find_dta <- function(pat) {
  hits <- list.files(RAW_DIR, pattern = pat, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (!length(hits)) stop("Could not find a file matching '", pat, "' under ", RAW_DIR)
  hits[which.min(nchar(hits))]
}
read_up <- function(path, vars = NULL) {            # read, upcase names for consistent merging
  d <- as.data.frame(haven::read_dta(path))
  names(d) <- toupper(names(d))
  if (!is.null(vars)) d <- d[, intersect(toupper(vars), names(d)), drop = FALSE]
  d
}
num <- function(x) suppressWarnings(as.numeric(x))
z_imp <- function(x) { x <- num(x); s <- stats::sd(x, na.rm = TRUE); m <- mean(x, na.rm = TRUE)
  z <- if (is.finite(s) && s > 0) (x - m) / s else rep(NA_real_, length(x)); z[is.na(z)] <- 0; z }
z_noimp <- function(x) { x <- num(x); s <- stats::sd(x, na.rm = TRUE); m <- mean(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - m) / s else rep(NA_real_, length(x)) }   # NA preserved
neg_na <- function(x) { x <- num(x); x[x < 0] <- NA_real_; x }   # MCS negatives = missing/refused

## ---- base: cohort-member interview -----------------------------------------
cm <- read_up(find_dta("mcs6_cm_interview\\.dta$"),
  c("MCSID","FCNUM00","FCCSEX00","FCCARR01_TR3","FCCOMH00","FCSOME00","FCTVHO00","FCINTH00"))

## ---- SPINE outcome: SOC2010 (3-digit) -> narrow STEM, health separate -------
## 211 = "natural AND social science professionals" is the one ambiguous 3-digit
## group. Build BOTH definitions in one pass so the sensitivity needs no re-toggle:
##   stem_aspiration_soc          = PRIMARY  (includes 211)
##   stem_aspiration_soc_excl211  = SENSITIVITY (excludes 211, conservative)
STEM_CORE   <- c(212, 213, 311, 312, 313)               # engineering, IT, sci/eng/IT technicians
HEALTH_SOC3 <- c(221, 222, 223, 321, 323)               # health professionals + associates (separate)

soc <- num(cm$FCCARR01_TR3); soc[soc < 100] <- NA_real_ # drop -1/-2 and any non-3-digit
cm$stem_aspiration_soc         <- ifelse(is.na(soc), NA_integer_, as.integer(soc %in% c(211, STEM_CORE)))
cm$stem_aspiration_soc_excl211 <- ifelse(is.na(soc), NA_integer_, as.integer(soc %in% STEM_CORE))
cm$health_aspiration_soc       <- ifelse(is.na(soc), NA_integer_, as.integer(soc %in% HEALTH_SOC3))
cm$expected_soc_known          <- as.integer(!is.na(soc))

## ---- gender (Female ref, so the model term is 'Male') ----------------------
cm$gender <- factor(ifelse(num(cm$FCCSEX00) == 1, "Male",
                    ifelse(num(cm$FCCSEX00) == 2, "Female", NA)), levels = c("Female","Male"))

## ---- self-report tech (ordinal bands -> z) : robustness --------------------
cm$gaming_sr_z <- z_imp(neg_na(cm$FCCOMH00))
cm$social_sr_z <- z_imp(neg_na(cm$FCSOME00))
cm$tv_sr_z     <- z_imp(neg_na(cm$FCTVHO00))

## ---- time-use diary tech (minutes/day) : PRIMARY ---------------------------
tud <- read_up(find_dta("mcs6_cm_tud_harmonised_derived\\.dta$"),
  c("MCSID","FCNUM00","FTUD_ACTIVITY_33","FTUD_ACTIVITY_34","FTUD_ACTIVITY_35",
    "FTUD_ACTIVITY_37","FTUD_ACTIVITY_38"))
tud$gaming_diary_min <- neg_na(tud$FTUD_ACTIVITY_37)                       # electronic games & apps
tud$social_diary_min <- neg_na(tud$FTUD_ACTIVITY_34)                       # social networking
tud$total_digital_min <- rowSums(sapply(c("FTUD_ACTIVITY_33","FTUD_ACTIVITY_34","FTUD_ACTIVITY_35",
                                          "FTUD_ACTIVITY_37","FTUD_ACTIVITY_38"),
                                        function(v) { x <- neg_na(tud[[v]]); x[is.na(x)] <- 0; x }))
## diary is one row PER DAY (mostly 2 days/child) -> average to one row per child
dv <- c("gaming_diary_min","social_diary_min","total_digital_min")
tud <- aggregate(tud[dv], by = list(MCSID = tud$MCSID, FCNUM00 = tud$FCNUM00),
                 FUN = function(z) if (all(is.na(z))) NA_real_ else mean(z, na.rm = TRUE))

## ---- SES: family income quintile + parental NS-SEC/education ----------------
fam <- read_up(find_dta("mcs6_family_derived\\.dta$"), c("MCSID","FOECDUK0","FOEDE000"))
par <- read_up(find_dta("mcs6_parent_derived\\.dta$"), c("MCSID","FD17S00","FDNVQ00"))
## best (lowest NS-SEC number = highest class) and highest education per family
agg_min <- function(d, v) { x <- neg_na(d[[v]]); a <- tapply(x, d$MCSID, function(z) if (all(is.na(z))) NA else min(z, na.rm = TRUE)); data.frame(MCSID = names(a), val = as.numeric(a)) }
agg_max <- function(d, v) { x <- neg_na(d[[v]]); a <- tapply(x, d$MCSID, function(z) if (all(is.na(z))) NA else max(z, na.rm = TRUE)); data.frame(MCSID = names(a), val = as.numeric(a)) }
nssec <- agg_min(par, "FD17S00"); names(nssec)[2] <- "parent_nssec_best"
pedu  <- agg_max(par, "FDNVQ00"); names(pedu)[2]  <- "parent_nvq_highest"

## ---- DESIGN variables (stratum, PSU, weight) from longitudinal CM file ------
des <- read_up(find_dta("mcs_longitudinal_cm_file\\.dta$"),
  c("MCSID","CNUM","COUNTRY","PTTYPE2","SPTN00","FOVWT1","FOVWT2"))
names(des)[names(des) == "CNUM"] <- "FCNUM00"           # CM number key matches FCNUM00

## ---- merge everything by MCSID (+ FCNUM00 where CM-level) -------------------
d <- merge(cm, tud, by = c("MCSID","FCNUM00"), all.x = TRUE, sort = FALSE)
d <- merge(d, des, by = c("MCSID","FCNUM00"), all.x = TRUE, sort = FALSE)
d <- merge(d, fam, by = "MCSID", all.x = TRUE, sort = FALSE)
d <- merge(d, nssec, by = "MCSID", all.x = TRUE, sort = FALSE)
d <- merge(d, pedu, by = "MCSID", all.x = TRUE, sort = FALSE)

## standardised predictors. Diary z keeps NA (subsample ~4,829 with a diary, so
## models restrict to diary participants); self-report z is mean-imputed (full coverage).
d$gaming_diary_z  <- z_noimp(d$gaming_diary_min)
d$social_diary_z  <- z_noimp(d$social_diary_min)
d$total_digital_z <- z_noimp(d$total_digital_min)
d$escs_z          <- z_imp(d$FOECDUK0)                  # income quintile as SES proxy (z)
d$parent_nssec_z  <- z_imp(d$parent_nssec_best)
d$weight_uk       <- num(d$FOVWT2)                      # whole-UK overall weight (incl. NR)

saveRDS(d, file.path(PROC_DIR, "mcs_analysis.rds"))
write_csv(d[1:min(50, nrow(d)), ], file.path(OUT_DIR, "mcs_analysis_preview.csv"))

## ---- immediate validation: weighted STEM-aspiration rate by sex ------------
wrate <- function(idx) { w <- d$weight_uk[idx]; y <- d$stem_aspiration_soc[idx]
  ok <- !is.na(y) & !is.na(w); if (!sum(ok)) return(NA); sum(w[ok]*y[ok]) / sum(w[ok]) }
overall <- wrate(rep(TRUE, nrow(d)))
fem <- wrate(d$gender == "Female" & !is.na(d$gender))
mal <- wrate(d$gender == "Male"   & !is.na(d$gender))
progress("n=%d ; expected-SOC known=%d", nrow(d), sum(d$expected_soc_known == 1, na.rm = TRUE))
progress("Weighted STEM-aspiration rate (PRIMARY, incl SOC 211): overall %.1f%% | Female %.1f%% | Male %.1f%%",
         100*overall, 100*fem, 100*mal)
progress("both spines built: stem_aspiration_soc [incl 211] and stem_aspiration_soc_excl211; health tracked separately")
progress("saved processed_data/mcs_analysis.rds")
