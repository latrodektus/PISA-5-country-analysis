## =============================================================================
## 11_tech_aspiration_link.R  --  STEP 11: do tech-use gaps track aspiration gaps?
## =============================================================================
## The project's core novel question, at the country level: in countries where
## boys out-game (or out-social-media) girls by more, do boys also out-aspire to
## STEM by more? Pure post-processing on the step-7 and step-8 outputs (no
## EdSurvey): for each full-ICT country we take the gender gap (girls-boys) in
## each technology item and correlate it, across countries, with the gender gap
## in STEM-occupation aspiration. A POSITIVE correlation for gaming would mean a
## larger male gaming-skew goes with a larger male STEM-aspiration-skew.
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")

asp_path  <- file.path(TAB_DIR, "stem_aspirations_by_gender.csv")
tech_path <- file.path(TAB_DIR, "technology_use_by_gender.csv")
if (!file.exists(asp_path) || !file.exists(tech_path))
  stop("Need step-7 and step-8 outputs first (stem_aspirations_by_gender.csv, technology_use_by_gender.csv).")

asp  <- readr::read_csv(asp_path,  show_col_types = FALSE)
tech <- readr::read_csv(tech_path, show_col_types = FALSE)

## Country-level STEM-aspiration gender gap (occupation-based; broad coverage).
asp_gap <- asp %>%
  dplyr::filter(measure == "stem_occupation_rate") %>%
  dplyr::transmute(country, stem_aspiration_gap = gap_girls_minus_boys)

## Country-level tech-use gender gap, one column per item, labelled.
tech_gap <- tech %>%
  dplyr::transmute(country, item, item_label, tech_gap = gap_girls_minus_boys)

linked <- tech_gap %>% dplyr::inner_join(asp_gap, by = "country")

## Correlate, across countries, each tech item's gender gap with the aspiration gap.
cors <- linked %>%
  dplyr::group_by(item, item_label) %>%
  dplyr::summarise(
    n = sum(is.finite(tech_gap) & is.finite(stem_aspiration_gap)),
    r = if (n >= 5) stats::cor(tech_gap, stem_aspiration_gap, use = "complete.obs") else NA_real_,
    p = if (n >= 5) stats::cor.test(tech_gap, stem_aspiration_gap)$p.value else NA_real_,
    .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(abs(r)))

readr::write_csv(linked, file.path(TAB_DIR, "tech_aspiration_gap_linked.csv"))
readr::write_csv(cors,   file.path(TAB_DIR, "tech_aspiration_gap_correlations.csv"))

for (i in seq_len(nrow(cors)))
  progress("tech gap [%s] vs STEM-aspiration gap: r = %.3f, p = %.3g, n = %d",
           substr(cors$item_label[i], 1, 28), cors$r[i], cors$p[i], cors$n[i])

## Scatter for the focal gaming item.
gam <- dplyr::filter(linked, item == ICT_GAMING_VAR)
if (nrow(gam) >= 5) {
  p <- ggplot2::ggplot(gam, ggplot2::aes(x = tech_gap, y = stem_aspiration_gap)) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, colour = "grey40") +
    ggplot2::geom_point(colour = "#238b45") +
    ggplot2::labs(
      title = "Do gaming gaps track STEM-aspiration gaps? (PISA 2022, full-ICT countries)",
      subtitle = "Each point a country; both axes girls minus boys (negative = boys higher)",
      x = "Gaming gender gap (girls - boys)",
      y = "STEM-aspiration gender gap (girls - boys)") +
    ggplot2::theme_minimal(base_size = 12)
  ggplot2::ggsave(file.path(FIG_DIR, "g_gaming_gap_vs_aspiration_gap.png"), p,
                  width = 8.5, height = 6.5, dpi = 300, bg = "white")
  progress("Wrote outputs/figures/g_gaming_gap_vs_aspiration_gap.png")
}
summarise_df(cors, "tech_aspiration_gap_correlations")
