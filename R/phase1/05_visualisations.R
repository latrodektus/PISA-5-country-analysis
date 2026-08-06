## =============================================================================
## 05_visualisations.R  --  STEP 5: Country-selection plots (ggplot2 -> PNG)
## =============================================================================
## (a) mean science by country, coloured by ICT implementation, +/-1 SE
## (b) science gender gap by country, sorted, girls>boys highlighted
## (c) science vs ESCS scatter with regression line (find over/under-performers)
## (d) ICT countries only: mean gaming hours vs mean science, coloured by region
## =============================================================================

if (!exists("country_summary")) source("R/03_country_summary_table.R")

theme_set(theme_minimal(base_size = 11))
ict_cols <- c(yes = "#1b7837", no = "#999999")

## ---- (a) Mean science score by country -------------------------------------
pa <- country_summary %>%
  dplyr::mutate(country = forcats::fct_reorder(country, mean_science))
plot_a <- ggplot(pa, aes(mean_science, country, colour = ict_questionnaire)) +
  geom_errorbarh(aes(xmin = mean_science - se_science,
                     xmax = mean_science + se_science), height = 0) +
  geom_point(size = 2) +
  scale_colour_manual(values = ict_cols, name = "ICT questionnaire") +
  labs(title = "PISA 2022: mean science score by country",
       subtitle = "Points +/-1 SE; colour = optional ICT questionnaire implemented",
       x = "Mean science plausible-value score", y = NULL)
ggsave(file.path(FIG_DIR, "a_science_by_country.png"), plot_a,
       width = 8, height = 12, dpi = 150)
progress("Saved a_science_by_country.png")

## ---- (b) Gender gap in science by country ----------------------------------
## Drop rows with a missing gap first, then order explicitly (fct_reorder throws
## "idx must contain one integer for each level" when the ordering var has NA).
pb <- country_summary %>%
  dplyr::filter(!is.na(gender_gap_sci)) %>%
  dplyr::mutate(country = factor(country, levels = country[order(gender_gap_sci)]),
                girls_ahead = gender_gap_sci > 0)
plot_b <- ggplot(pb, aes(gender_gap_sci, country)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = gender_gap_sci - se_gender_gap,
                     xmax = gender_gap_sci + se_gender_gap), height = 0,
                 colour = "grey70") +
  geom_point(aes(colour = ict_questionnaire, shape = girls_ahead), size = 2) +
  scale_colour_manual(values = ict_cols, name = "ICT questionnaire") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17),
                     name = "Girls outscore boys") +
  labs(title = "PISA 2022: science gender gap by country (girls minus boys)",
       subtitle = "Right of dashed line = girls ahead",
       x = "Science score gap (girls - boys)", y = NULL)
ggsave(file.path(FIG_DIR, "b_gender_gap_by_country.png"), plot_b,
       width = 8, height = 12, dpi = 150)
progress("Saved b_gender_gap_by_country.png")

## ---- (c) Science vs ESCS, with regression line -----------------------------
## Residuals from this line identify over/under-performers (reused in step 6).
fit_c <- lm(mean_science ~ mean_escs, data = country_summary, na.action = na.exclude)
## na.exclude keeps residuals aligned to the original rows (NA where dropped).
country_summary$resid_science_escs <- as.numeric(residuals(fit_c))
plot_c <- ggplot(country_summary, aes(mean_escs, mean_science)) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey40", linewidth = 0.6) +
  geom_point(aes(colour = ict_questionnaire), size = 2) +
  ggrepel::geom_text_repel(aes(label = iso), size = 2.6, max.overlaps = 30) +
  scale_colour_manual(values = ict_cols, name = "ICT questionnaire") +
  labs(title = "PISA 2022: science score vs socioeconomic status (ESCS)",
       subtitle = "Above the line = over-performs its ESCS; below = under-performs",
       x = "Mean ESCS", y = "Mean science score")
ggsave(file.path(FIG_DIR, "c_science_vs_escs.png"), plot_c,
       width = 9, height = 7, dpi = 150)
progress("Saved c_science_vs_escs.png")

## ---- (d) ICT countries: gaming hours vs science, by region -----------------
## Region lookup keyed on CNT (alpha-3). EDIT/extend as needed -- unmatched
## codes fall back to "Other".
region_lookup <- c(
  ALB="Europe", AUT="Europe", BEL="Europe", BGR="Europe", BIH="Europe",
  CHE="Europe", CZE="Europe", DEU="Europe", DNK="Europe", ESP="Europe",
  EST="Europe", FIN="Europe", FRA="Europe", GBR="Europe", GRC="Europe",
  HRV="Europe", HUN="Europe", IRL="Europe", ISL="Europe", ITA="Europe",
  LTU="Europe", LVA="Europe", MDA="Europe", MKD="Europe", MLT="Europe",
  MNE="Europe", NLD="Europe", NOR="Europe", POL="Europe", PRT="Europe",
  ROU="Europe", SRB="Europe", SVK="Europe", SVN="Europe", SWE="Europe",
  UKR="Europe", MNG="Asia",
  CAN="North America", USA="North America", MEX="North America",
  ARG="South America", BRA="South America", CHL="South America",
  COL="South America", PER="South America", PRY="South America",
  URY="South America",
  CRI="Central America/Caribbean", DOM="Central America/Caribbean",
  GTM="Central America/Caribbean", PAN="Central America/Caribbean",
  SLV="Central America/Caribbean", JAM="Central America/Caribbean",
  HKG="Asia", JPN="Asia", KOR="Asia", MAC="Asia", SGP="Asia", TAP="Asia",
  THA="Asia", VNM="Asia", IDN="Asia", MYS="Asia", PHL="Asia", KHM="Asia",
  BRN="Asia", QAZ="Asia", KAZ="Asia", UZB="Asia", IND="Asia",
  ARE="Middle East", SAU="Middle East", QAT="Middle East", JOR="Middle East",
  ISR="Middle East", TUR="Middle East", PSE="Middle East", LBN="Middle East",
  AUS="Oceania", NZL="Oceania",
  MAR="Africa", ZAF="Africa", BWA="Africa"
)
cnt_to_region <- function(iso) unname(ifelse(iso %in% names(region_lookup),
                                             region_lookup[iso], "Other"))

## Focal leisure video-gaming exposure item (ICT Familiarity questionnaire);
## set in 00_setup.R. This is the time-spent-playing-video-games item, treated
## as ordinal/continuous -- NOT a cm*/cma* cognitive-test process-log variable.
gaming_var <- ICT_GAMING_VAR

if (!gaming_var %in% tolower(colnames(pisa_by_country[[1]]))) {
  progress("Gaming variable '%s' not found; skipping plot (d).", gaming_var)
} else {
  progress("Plot (d) gaming variable = '%s' (time spent playing video-games)",
           gaming_var)
  ict_countries <- country_summary$country[country_summary$ict_questionnaire == "yes"]

  gaming_mean <- function(name) {
    esdf <- pisa_by_country[[name]]
    if (!gaming_var %in% tolower(colnames(esdf)))
      return(tibble::tibble(country = name, mean_gaming = NA_real_))
    m <- svy_mean_se(esdf, gaming_var)
    tibble::tibble(country = name, mean_gaming = m["est"])
  }
  gaming_tbl <- purrr::map_dfr(ict_countries, gaming_mean)

  pd <- country_summary %>%
    dplyr::filter(ict_questionnaire == "yes") %>%
    dplyr::left_join(gaming_tbl, by = "country") %>%
    dplyr::mutate(region = cnt_to_region(iso)) %>%
    dplyr::filter(!is.na(mean_gaming))

  plot_d <- ggplot(pd, aes(mean_gaming, mean_science, colour = region)) +
    geom_point(size = 2.5) +
    ggrepel::geom_text_repel(aes(label = iso), size = 2.6, max.overlaps = 30) +
    labs(title = "ICT countries: gaming exposure vs science score",
         subtitle = sprintf("Gaming proxy variable: %s", gaming_var),
         x = sprintf("Mean of %s (inspect coding)", gaming_var),
         y = "Mean science score", colour = "Region")
  ggsave(file.path(FIG_DIR, "d_gaming_vs_science_ict.png"), plot_d,
         width = 9, height = 7, dpi = 150)
  progress("Saved d_gaming_vs_science_ict.png")
}

## Persist the augmented summary (with residuals) for step 6.
readr::write_csv(country_summary,
                 file.path(TAB_DIR, "country_summary_with_residuals.csv"))
progress("Visualisation step complete.")
