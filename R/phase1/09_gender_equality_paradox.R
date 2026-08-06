## =============================================================================
## 09_gender_equality_paradox.R  --  STEP 9: the gender-equality paradox
## =============================================================================
## The paradox (Stoet & Geary, 2018, Psychological Science): women's propensity
## toward STEM tends to be *lower* in more gender-equal, wealthier countries.
## Here we relate each country's gendered STEM aspiration (from step 7) and
## science gender gap (from step 3) to a national gender-equality index and GDP,
## and -- the project's novel layer -- to gendered technology use (from step 8).
##
## EXTERNAL INPUT REQUIRED: national gender-equality and income figures are not
## in PISA. On first run this script writes a TEMPLATE at
## `inputs/country_gender_equality.csv` (one row per country, empty `gggi` and
## `gdp_pc_usd`). Fill it from the WEF Global Gender Gap Report (Global Gender
## Gap Index, 0-1, higher = more equal) and World Bank GDP per capita, then re-run.
## Rows left blank are simply omitted from the correlations/plot.
## =============================================================================

if (!exists("gendered_value_brrfay")) source("R/00b_phase1b_helpers.R")
if (!exists("country_summary"))
  stop("country_summary not found -- run steps 1-3 (run_all.R) first.")

INPUT_DIR <- file.path(PROJECT_ROOT, "inputs")
dir.create(INPUT_DIR, showWarnings = FALSE, recursive = TRUE)
index_path <- file.path(INPUT_DIR, "country_gender_equality.csv")

## ---- 9.1 template for the external index (write once if missing) ------------
if (!file.exists(index_path)) {
  template <- country_summary %>%
    dplyr::transmute(country, iso, gggi = NA_real_, gdp_pc_usd = NA_real_)
  readr::write_csv(template, index_path)
  progress("Wrote TEMPLATE %s -- fill gggi + gdp_pc_usd and re-run step 9.", index_path)
}
index <- readr::read_csv(index_path, show_col_types = FALSE)

## ---- 9.2 assemble the country-level paradox table ---------------------------
asp_path <- file.path(TAB_DIR, "stem_aspirations_by_gender.csv")
asp <- if (file.exists(asp_path)) readr::read_csv(asp_path, show_col_types = FALSE) else NULL

## Female STEM-aspiration level + gap from step 7. Prefer the occupation-based
## STEM-aspiration rate (broad country coverage, ~80 economies); fall back to the
## maths-career WLE (design-clean but only administered in ~14 economies).
asp_wide <- NULL
if (!is.null(asp)) {
  n_occ <- sum(asp$measure == "stem_occupation_rate" & is.finite(asp$female_est))
  pick_measure <- if (n_occ >= 30) "stem_occupation_rate" else "maths_career_wle"
  asp_wide <- asp %>%
    dplyr::filter(measure == pick_measure) %>%
    dplyr::transmute(country,
                     female_stem_aspiration = female_est,
                     male_stem_aspiration   = male_est,
                     stem_aspiration_gap    = gap_girls_minus_boys,
                     aspiration_measure     = pick_measure)
}

paradox <- country_summary %>%
  dplyr::select(country, iso, mean_science, gender_gap_sci, mean_escs, ict_questionnaire) %>%
  { if (!is.null(asp_wide)) dplyr::left_join(., asp_wide, by = "country") else . } %>%
  dplyr::left_join(dplyr::select(index, country, gggi, gdp_pc_usd), by = "country")

readr::write_csv(paradox, file.path(TAB_DIR, "gender_equality_paradox_table.csv"))

## ---- 9.3 correlations + plot (only where the index is filled) ---------------
have_index <- sum(is.finite(paradox$gggi)) >= 5
if (have_index) {
  cor_rows <- list()
  add_cor <- function(x, y, xn, yn) {
    ok <- is.finite(paradox[[x]]) & is.finite(paradox[[y]])
    if (sum(ok) >= 5) {
      ct <- stats::cor.test(paradox[[x]][ok], paradox[[y]][ok])
      cor_rows[[length(cor_rows) + 1]] <<- tibble::tibble(
        x = xn, y = yn, n = sum(ok), r = unname(ct$estimate), p = ct$p.value)
    }
  }
  add_cor("gggi", "gender_gap_sci", "Gender Gap Index", "Science gap (girls-boys)")
  if (!is.null(asp_wide)) {
    add_cor("gggi", "female_stem_aspiration", "Gender Gap Index", "Female STEM aspiration")
    add_cor("gggi", "stem_aspiration_gap",    "Gender Gap Index", "STEM aspiration gap (girls-boys)")
    add_cor("gdp_pc_usd", "female_stem_aspiration", "GDP per capita", "Female STEM aspiration")
  }
  if (length(cor_rows)) {
    cors <- dplyr::bind_rows(cor_rows)
    readr::write_csv(cors, file.path(TAB_DIR, "gender_equality_paradox_correlations.csv"))
    progress("Paradox correlations written (%d).", nrow(cors))
  }

  ## Headline scatter: female STEM aspiration vs gender equality (the paradox is
  ## a NEGATIVE slope -- more equal countries, lower female STEM propensity).
  yvar <- if (!is.null(asp_wide)) "female_stem_aspiration" else "gender_gap_sci"
  p <- ggplot2::ggplot(dplyr::filter(paradox, is.finite(gggi), is.finite(.data[[yvar]])),
                       ggplot2::aes(x = gggi, y = .data[[yvar]], label = iso)) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, colour = "grey40") +
    ggplot2::geom_point(ggplot2::aes(colour = ict_questionnaire)) +
    ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
    ggplot2::labs(
      title = "Gender-equality paradox in STEM (PISA 2022)",
      subtitle = "Female STEM aspiration vs national gender equality; a negative slope = the paradox",
      x = "Global Gender Gap Index (higher = more gender-equal)",
      y = if (yvar == "female_stem_aspiration") "Female STEM aspiration" else "Science gap (girls-boys)",
      colour = "Full ICT") +
    ggplot2::theme_minimal(base_size = 12)
  ggplot2::ggsave(file.path(FIG_DIR, "e_gender_equality_paradox.png"), p,
                  width = 9, height = 6.5, dpi = 300, bg = "white")
  progress("Wrote outputs/figures/e_gender_equality_paradox.png")
} else {
  progress("Index not yet filled (need >=5 countries with gggi). Fill %s and re-run step 9.", index_path)
}

summarise_df(paradox, "gender_equality_paradox_table")
