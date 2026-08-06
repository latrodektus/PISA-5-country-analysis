## =============================================================================
## 12_moderation_development_region.R  --  STEP 12: does development / region
## moderate the gender patterns?
## =============================================================================
## Tests whether the pooled Phase-1 relationships are uniform or moderated:
##   * the gender-equality paradox (relative-strength gap & aspiration gap vs GGGI)
##   * the tech-gap <-> aspiration-gap link (gaming and social media)
## stratified by national development (World Bank income band, from GDP per
## capita) and by macro-region, with formal country-level interaction models.
##
## Pure post-processing on the step 3/7/8/10 tables + inputs/ -- no EdSurvey.
## NOTE: with ~52-74 countries, within-cell correlations are exploratory and
## noisy; the interaction term in the pooled model is the better-powered test of
## "does development moderate this". Lead with the interaction, read cells as texture.
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")

rd <- function(f) readr::read_csv(file.path(TAB_DIR, f), show_col_types = FALSE)

## ---- 12.1 assemble the country-level analysis table -------------------------
cs   <- rd("country_summary_with_residuals.csv") %>%
  dplyr::select(country, iso, gender_gap_sci, mean_escs, ict_questionnaire)
asp  <- rd("stem_aspirations_by_gender.csv") %>%
  dplyr::filter(measure == "stem_occupation_rate") %>%
  dplyr::transmute(country, aspiration_gap = gap_girls_minus_boys)
rel  <- rd("stem_relative_strength_by_gender.csv") %>%
  dplyr::transmute(country, relstrength_gap = relstrength_gap_girls_minus_boys)
tech <- rd("technology_use_by_gender.csv")
gam  <- tech %>% dplyr::filter(item == "ic177q01ja") %>% dplyr::transmute(country, gaming_gap = gap_girls_minus_boys)
soc  <- tech %>% dplyr::filter(item == "ic177q02ja") %>% dplyr::transmute(country, social_gap = gap_girls_minus_boys)
idx  <- readr::read_csv(file.path(PROJECT_ROOT, "inputs", "country_gender_equality.csv"),
                        show_col_types = FALSE) %>% dplyr::select(country, gggi, gdp_pc_usd)

dat <- cs %>%
  dplyr::left_join(asp, by = "country") %>%
  dplyr::left_join(rel, by = "country") %>%
  dplyr::left_join(gam, by = "country") %>%
  dplyr::left_join(soc, by = "country") %>%
  dplyr::left_join(idx, by = "country")

## ---- 12.2 development band (World Bank income, 2024 thresholds, USD) ---------
dat <- dat %>% dplyr::mutate(income_band = dplyr::case_when(
  !is.finite(gdp_pc_usd)        ~ NA_character_,
  gdp_pc_usd <  4516            ~ "Lower-middle",
  gdp_pc_usd <  14005           ~ "Upper-middle",
  TRUE                          ~ "High"))
dat$income_band <- factor(dat$income_band, levels = c("Lower-middle", "Upper-middle", "High"))

## ---- 12.3 macro-region (keyed on the country label) -------------------------
region_of <- c(
  ## East & Southeast Asia
  `SINGAPORE`="E/SE Asia",`JAPAN`="E/SE Asia",`MACAO (CHINA)`="E/SE Asia",`CHINESE TAIPEI`="E/SE Asia",
  `KOREA`="E/SE Asia",`HONG KONG (CHINA)`="E/SE Asia",`VIET NAM`="E/SE Asia",`BRUNEI DARUSSALAM`="E/SE Asia",
  `MALAYSIA`="E/SE Asia",`MONGOLIA`="E/SE Asia",`THAILAND`="E/SE Asia",`INDONESIA`="E/SE Asia",
  `PHILIPPINES`="E/SE Asia",`CAMBODIA`="E/SE Asia",
  ## Europe
  `ESTONIA`="Europe",`FINLAND`="Europe",`IRELAND`="Europe",`SWITZERLAND`="Europe",`SLOVENIA`="Europe",
  `UNITED KINGDOM`="Europe",`POLAND`="Europe",`CZECH REPUBLIC`="Europe",`LATVIA`="Europe",`DENMARK`="Europe",
  `SWEDEN`="Europe",`GERMANY`="Europe",`AUSTRIA`="Europe",`BELGIUM`="Europe",`NETHERLANDS`="Europe",
  `FRANCE`="Europe",`HUNGARY`="Europe",`SPAIN`="Europe",`LITHUANIA`="Europe",`PORTUGAL`="Europe",
  `CROATIA`="Europe",`NORWAY`="Europe",`ITALY`="Europe",`MALTA`="Europe",`SLOVAK REPUBLIC`="Europe",
  `SERBIA`="Europe",`ICELAND`="Europe",`GREECE`="Europe",`ROMANIA`="Europe",`BULGARIA`="Europe",
  `REPUBLIC OF MOLDOVA`="Europe",`MONTENEGRO`="Europe",`NORTH MACEDONIA`="Europe",`ALBANIA`="Europe",
  `UKRAINIAN REGIONS (18 OF 27)`="Europe",`KOSOVO`="Europe",
  ## Anglo settler / North America / Oceania
  `AUSTRALIA`="Anglo/Oceania/N.Am",`NEW ZEALAND`="Anglo/Oceania/N.Am",`CANADA`="Anglo/Oceania/N.Am",
  `UNITED STATES`="Anglo/Oceania/N.Am",
  ## Latin America & Caribbean
  `URUGUAY`="Latin America",`CHILE`="Latin America",`COLOMBIA`="Latin America",`COSTA RICA`="Latin America",
  `MEXICO`="Latin America",`PERU`="Latin America",`ARGENTINA`="Latin America",`BRAZIL`="Latin America",
  `JAMAICA`="Latin America",`PANAMA`="Latin America",`EL SALVADOR`="Latin America",`GUATEMALA`="Latin America",
  `PARAGUAY`="Latin America",`DOMINICAN REPUBLIC`="Latin America",
  ## Middle East & North Africa
  `TÜRKIYE`="MENA",`ISRAEL`="MENA",`QATAR`="MENA",`UNITED ARAB EMIRATES`="MENA",`SAUDI ARABIA`="MENA",
  `JORDAN`="MENA",`PALESTINIAN AUTHORITY`="MENA",`MOROCCO`="MENA",
  ## Central Asia & Caucasus
  `KAZAKHSTAN`="C.Asia/Caucasus",`GEORGIA`="C.Asia/Caucasus",`BAKU (AZERBAIJAN)`="C.Asia/Caucasus",
  `UZBEKISTAN`="C.Asia/Caucasus")
dat$region <- unname(ifelse(dat$country %in% names(region_of), region_of[dat$country], "Other"))

readr::write_csv(dat, file.path(TAB_DIR, "moderation_country_table.csv"))

## ---- 12.4 stratified correlations -------------------------------------------
cor_one <- function(d, x, y) {
  ok <- is.finite(d[[x]]) & is.finite(d[[y]]); n <- sum(ok)
  if (n < 5) return(tibble::tibble(n = n, r = NA_real_, p = NA_real_))
  ct <- stats::cor.test(d[[x]][ok], d[[y]][ok])
  tibble::tibble(n = n, r = unname(ct$estimate), p = ct$p.value)
}
grouped_cor <- function(d, x, y, grp) {
  if (is.null(grp)) return(dplyr::bind_cols(tibble::tibble(grouping = "All", group = "Overall"), cor_one(d, x, y)))
  d %>% dplyr::filter(!is.na(.data[[grp]])) %>%
    dplyr::group_by(group = .data[[grp]]) %>%
    dplyr::group_modify(~ cor_one(.x, x, y)) %>% dplyr::ungroup() %>%
    dplyr::mutate(grouping = grp, .before = 1)
}

relationships <- tibble::tribble(
  ~label,                              ~x,               ~y,
  "Gaming gap ~ aspiration gap",       "gaming_gap",     "aspiration_gap",
  "Social-media gap ~ aspiration gap", "social_gap",     "aspiration_gap",
  "Relative-strength gap ~ GGGI",      "gggi",           "relstrength_gap",
  "Aspiration gap ~ GGGI",             "gggi",           "aspiration_gap")

strat <- purrr::pmap_dfr(relationships, function(label, x, y) {
  dplyr::bind_rows(grouped_cor(dat, x, y, NULL),
                   grouped_cor(dat, x, y, "income_band"),
                   grouped_cor(dat, x, y, "region")) %>%
    dplyr::mutate(relationship = label, .before = 1)
}) %>% dplyr::mutate(r = round(r, 3), p = round(p, 4))
readr::write_csv(strat, file.path(TAB_DIR, "moderation_correlations_by_group.csv"))

## ---- 12.5 the gaps themselves by group --------------------------------------
gap_means <- dat %>%
  dplyr::group_by(income_band) %>%
  dplyr::summarise(n = dplyr::n(),
                   mean_aspiration_gap = round(mean(aspiration_gap, na.rm = TRUE), 4),
                   mean_relstrength_gap = round(mean(relstrength_gap, na.rm = TRUE), 4),
                   mean_gaming_gap = round(mean(gaming_gap, na.rm = TRUE), 3), .groups = "drop")
readr::write_csv(gap_means, file.path(TAB_DIR, "moderation_gaps_by_income.csv"))

## ---- 12.6 formal interaction models -----------------------------------------
safe_lm <- function(form, d, label) {
  m <- tryCatch(stats::lm(form, data = d), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  s <- summary(m)$coefficients
  tibble::tibble(model = label, term = rownames(s),
                 estimate = round(s[, 1], 4), se = round(s[, 2], 4),
                 t = round(s[, 3], 2), p = round(s[, 4], 4))
}
interactions <- dplyr::bind_rows(
  safe_lm(aspiration_gap ~ gaming_gap * income_band, dat, "aspiration_gap ~ gaming_gap * income_band"),
  safe_lm(aspiration_gap ~ social_gap * income_band, dat, "aspiration_gap ~ social_gap * income_band"),
  safe_lm(relstrength_gap ~ gggi * income_band,      dat, "relstrength_gap ~ gggi * income_band"))
readr::write_csv(interactions, file.path(TAB_DIR, "moderation_interaction_models.csv"))

## ---- 12.7 faceted plots -----------------------------------------------------
gp <- dplyr::filter(dat, is.finite(gaming_gap), is.finite(aspiration_gap), !is.na(income_band))
if (nrow(gp) >= 8) {
  p1 <- ggplot2::ggplot(gp, ggplot2::aes(gaming_gap, aspiration_gap)) +
    ggplot2::geom_smooth(method = "lm", se = FALSE, colour = "grey40") +
    ggplot2::geom_point(ggplot2::aes(colour = region)) +
    ggplot2::facet_wrap(~ income_band) +
    ggplot2::labs(title = "Gaming gap vs STEM-aspiration gap, by income band",
                  subtitle = "Each point a country; both axes girls minus boys",
                  x = "Gaming gender gap (girls - boys)", y = "STEM-aspiration gap (girls - boys)") +
    ggplot2::theme_minimal(base_size = 11)
  ggplot2::ggsave(file.path(FIG_DIR, "h_gaming_aspiration_by_income.png"), p1,
                  width = 11, height = 4.5, dpi = 300, bg = "white")
  progress("Wrote outputs/figures/h_gaming_aspiration_by_income.png")
}
rp <- dplyr::filter(dat, is.finite(gggi), is.finite(relstrength_gap), !is.na(income_band))
if (nrow(rp) >= 8) {
  p2 <- ggplot2::ggplot(rp, ggplot2::aes(gggi, relstrength_gap, colour = income_band)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
    ggplot2::geom_smooth(method = "lm", se = FALSE) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Relative-strength paradox, by income band",
                  subtitle = "Negative slope within a band = paradox in that group",
                  x = "Global Gender Gap Index", y = "Relative-strength gap (girls - boys)",
                  colour = "Income band") +
    ggplot2::theme_minimal(base_size = 11)
  ggplot2::ggsave(file.path(FIG_DIR, "i_paradox_by_income.png"), p2,
                  width = 9, height = 6.5, dpi = 300, bg = "white")
  progress("Wrote outputs/figures/i_paradox_by_income.png")
}

## console preview of the headline moderation cells
hl <- dplyr::filter(strat, grouping == "income_band",
                    relationship %in% c("Gaming gap ~ aspiration gap", "Relative-strength gap ~ GGGI"))
for (i in seq_len(nrow(hl)))
  progress("%s | %s: r=%.2f p=%.3g n=%d", hl$relationship[i], hl$group[i], hl$r[i], hl$p[i], hl$n[i])
summarise_df(strat, "moderation_correlations_by_group")
