## ---------------------------------------------------------------------------
## 20_pool.R  --  combine countries: two-stage meta (primary) + IPD (secondary)
##
## Reads every data/harmonised_*.rds and the per-country coef tables. Pools on the
## LOW-SES subgroup with a full gaming x gender interaction.
##   PRIMARY  : two-stage inverse-variance meta of each design-correct coefficient.
##   SECONDARY: design-light IPD svyglm on stacked data (country fixed effect;
##              country as stratum, weights only -> approximate SEs).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

## ---- (A) TWO-STAGE META (primary; respects each country's design) ----------
coef_files <- list.files(TAB_DIR, pattern = "_lowses_coefs\\.csv$", full.names = TRUE)
if (!length(coef_files)) stop("No per-country *_lowses_coefs.csv found -- run 10 and 11 first.")
percountry <- do.call(rbind, lapply(coef_files, function(f) {
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  d$country <- sub("_lowses_coefs.csv$", "", basename(f)); d }))
write_csv(percountry, file.path(TAB_DIR, "pooled_percountry_coefs.csv"))

TERMS <- c("gaming_z", "genderMale", "gaming_z:genderMale", "social_z")
meta <- do.call(rbind, lapply(TERMS, function(tm) {
  sub <- percountry[percountry$term == tm, ]
  m <- meta_combine(sub$estimate, sub$std_error)
  data.frame(term = tm, k_countries = unname(m["k"]),
             estimate = unname(m["estimate"]), std_error = unname(m["std_error"]),
             odds_ratio = exp(unname(m["estimate"])),
             or_conf_low = exp(unname(m["estimate"]) - 1.96 * unname(m["std_error"])),
             or_conf_high = exp(unname(m["estimate"]) + 1.96 * unname(m["std_error"])),
             p_value = unname(m["p_value"]), stringsAsFactors = FALSE) }))
write_csv(meta, file.path(TAB_DIR, "pooled_twostage_meta.csv"))

## ---- (A2) MAIN-EFFECTS-ONLY two-stage meta (interaction dropped) ------------
main_files <- list.files(TAB_DIR, pattern = "_lowses_main_coefs\\.csv$", full.names = TRUE)
meta_main <- NULL
if (length(main_files)) {
  pcm <- do.call(rbind, lapply(main_files, function(f) {
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    d$country <- sub("_lowses_main_coefs.csv$", "", basename(f)); d }))
  write_csv(pcm, file.path(TAB_DIR, "pooled_percountry_main_coefs.csv"))
  meta_main <- do.call(rbind, lapply(c("gaming_z", "social_z", "genderMale"), function(tm) {
    sub <- pcm[pcm$term == tm, ]; m <- meta_combine(sub$estimate, sub$std_error)
    data.frame(term = tm, k_countries = unname(m["k"]), estimate = unname(m["estimate"]),
               std_error = unname(m["std_error"]), odds_ratio = exp(unname(m["estimate"])),
               or_conf_low = exp(unname(m["estimate"]) - 1.96 * unname(m["std_error"])),
               or_conf_high = exp(unname(m["estimate"]) + 1.96 * unname(m["std_error"])),
               p_value = unname(m["p_value"]), stringsAsFactors = FALSE) }))
  write_csv(meta_main, file.path(TAB_DIR, "pooled_twostage_meta_main.csv"))
}

## ---- (B) DESIGN-LIGHT IPD (secondary; single stacked model) ----------------
ipd_files <- list.files(DATA_DIR, pattern = "^harmonised_.*\\.rds$", full.names = TRUE)
pooled <- do.call(rbind, lapply(ipd_files, readRDS))
pooled <- pooled[pooled$low_ses == 1 & !is.na(pooled$stem_aspiration) & !is.na(pooled$gaming_z) & !is.na(pooled$w) & !is.na(pooled$country), ]
pooled$gender  <- stats::relevel(factor(pooled$gender), ref = "Female")
pooled$country <- factor(pooled$country)
## normalise weights within country so no country dominates the pooled fit
pooled$w_norm <- ave(pooled$w, pooled$country, FUN = function(x) x / mean(x, na.rm = TRUE))
pooled <- pooled[is.finite(pooled$w_norm), ]
ipd_des <- svydesign(ids = ~1, strata = ~country, weights = ~w_norm, data = pooled)
ipd <- tryCatch(svyglm(stem_aspiration ~ gaming_z * gender + social_z + country,
                       design = ipd_des, family = quasibinomial()), error = function(e) NULL)
if (!is.null(ipd)) write_csv(tidy_svy(ipd), file.path(TAB_DIR, "pooled_ipd_coefs.csv"))
ipd_main <- tryCatch(svyglm(stem_aspiration ~ gaming_z + gender + social_z + country,
                            design = ipd_des, family = quasibinomial()), error = function(e) NULL)
if (!is.null(ipd_main)) write_csv(tidy_svy(ipd_main), file.path(TAB_DIR, "pooled_ipd_main_coefs.csv"))

## ---- report -----------------------------------------------------------------
orc <- function(t, term) { r <- t[t$term == term, ]; if (!nrow(r)) return("—")
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio[1], r$or_conf_low[1], r$or_conf_high[1], r$p_value[1]) }
lines <- c(paste0("# Pooled STEM levers — low-SES subgroup (", paste(levels(pooled$country), collapse = " + "), ")"),
  paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
  sprintf("Countries pooled: %s. Low-SES pooled n = %d.",
          paste(levels(pooled$country), collapse = ", "), nrow(pooled)), "",
  "## Two-stage meta (PRIMARY; design-correct per country, then combined)",
  paste0("- Gaming (z): ", orc(meta, "gaming_z")),
  paste0("- Gaming x Male (interaction): ", orc(meta, "gaming_z:genderMale")),
  paste0("- Male: ", orc(meta, "genderMale")),
  paste0("- Social media (z): ", orc(meta, "social_z")), "",
  "## Two-stage meta — MAIN-EFFECTS ONLY (interaction dropped; more power for the lever)",
  if (!is.null(meta_main)) paste0("- Gaming (z): ", orc(meta_main, "gaming_z")) else "- (run 10/11 to write *_lowses_main_coefs.csv)",
  if (!is.null(meta_main)) paste0("- Social media (z): ", orc(meta_main, "social_z")) else "",
  if (!is.null(meta_main)) paste0("- Male: ", orc(meta_main, "genderMale")) else "",
  "",
  "## Design-light IPD (SECONDARY; stacked, country fixed effect)")
if (!is.null(ipd)) { it <- tidy_svy(ipd)
  lines <- c(lines,
    paste0("- Gaming (z): ", orc(it, "gaming_z")),
    paste0("- Gaming x Male: ", orc(it, "gaming_z:genderMale")),
    paste0("- Social media (z): ", orc(it, "social_z"))) }
if (!is.null(ipd_main)) lines <- c(lines,
  paste0("- Gaming (z), main-effects model: ", orc(tidy_svy(ipd_main), "gaming_z")))
lines <- c(lines, "",
  "Per-country (design-correct) tables: au_lowses_coefs.csv, uk_lowses_coefs.csv,",
  "and the AUS-only no-STEM-family refinement: au_lowses_nostemfam_coefs.csv.",
  "", "NOTE: exploratory, low power; the gaming x gender interaction is included by request and",
  "can be dropped (drop the '* gender' term) for a main-effects-only lever model.")
writeLines(lines, file.path(REP_DIR, "20_pool.md"), useBytes = TRUE)
progress("pooling complete: see outputs/reports/20_pool.md and outputs/tables/pooled_*.csv")
