## =============================================================================
## 10_relative_science_strength.R  --  STEP 10: the Stoet & Geary paradox metric
## =============================================================================
## The gender-equality paradox (Stoet & Geary, 2018) is sharpest not in absolute
## scores or raw aspirations but in *intra-individual relative strength*: whether
## STEM is a student's personal comparative advantage relative to their own
## reading. We compute, for each student, a STEM relative-strength score and then
## the country-level sex difference, and correlate that against national gender
## equality. The paradox prediction: the sex difference is LARGER (boys more
## STEM-relative) in more gender-equal countries -> a negative slope.
##
## Per-student score (within-country standardised PV means):
##   stem_relstrength = mean(z_science, z_maths) - z_reading
## PVs are pooled by averaging the 10 plausible values per domain before
## standardising; the country-level sex difference then carries Fay-BRR
## replicate-weight standard errors (same scheme as the other Phase-1b steps).
## =============================================================================

if (!exists("gendered_value_brrfay")) source("R/00b_phase1b_helpers.R")
if (!exists("pisa_by_country"))
  stop("pisa_by_country not found -- run the earlier steps (run_all.R) first.")

sci_pv <- paste0("pv", 1:10, "scie")
mat_pv <- paste0("pv", 1:10, "math")
rea_pv <- paste0("pv", 1:10, "read")

## Within-country STEM relative-strength score from the getData frame.
derive_stem_relstrength <- function(d) {
  have <- function(v) v[v %in% names(d)]
  sc <- have(sci_pv); ma <- have(mat_pv); re <- have(rea_pv)
  if (!length(sc) || !length(ma) || !length(re)) return(rep(NA_real_, nrow(d)))
  rm_num <- function(cols) rowMeans(vapply(d[cols], function(x) suppressWarnings(as.numeric(x)),
                                           numeric(nrow(d))), na.rm = TRUE)
  sci <- rm_num(sc); mat <- rm_num(ma); rea <- rm_num(re)
  w <- suppressWarnings(as.numeric(d[[STU_WEIGHT]]))
  zw <- function(x) {                      # weighted within-country standardisation
    m <- wmean(x, w); v <- wmean((x - m)^2, w)
    if (!is.finite(v) || v <= 0) return(rep(NA_real_, length(x)))
    (x - m) / sqrt(v)
  }
  (zw(sci) + zw(mat)) / 2 - zw(rea)
}

source_vars <- c(sci_pv, mat_pv, rea_pv)

build_relstrength_row <- function(esdf, name) {
  est <- gendered_value_brrfay(esdf, source_vars, derive_stem_relstrength)
  if (is.null(est)) return(NULL)
  dplyr::mutate(est, country = name, .before = 1)
}

progress("Computing STEM relative-strength sex differences for %d countries...",
         length(pisa_by_country))
relstrength <- purrr::imap_dfr(pisa_by_country, build_relstrength_row) %>%
  dplyr::rename(female_relstrength = female_est, male_relstrength = male_est,
                relstrength_gap_girls_minus_boys = gap_girls_minus_boys) %>%
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 4)))
readr::write_csv(relstrength, file.path(TAB_DIR, "stem_relative_strength_by_gender.csv"))

## ---- paradox test on the relative-strength gap ------------------------------
index_path <- file.path(PROJECT_ROOT, "inputs", "country_gender_equality.csv")
if (file.exists(index_path)) {
  index <- readr::read_csv(index_path, show_col_types = FALSE)
  rs <- relstrength %>%
    dplyr::left_join(dplyr::select(index, country, iso, gggi, gdp_pc_usd), by = "country")
  readr::write_csv(rs, file.path(TAB_DIR, "stem_relative_strength_paradox_table.csv"))

  ok <- is.finite(rs$gggi) & is.finite(rs$relstrength_gap_girls_minus_boys)
  if (sum(ok) >= 5) {
    ct <- stats::cor.test(rs$gggi[ok], rs$relstrength_gap_girls_minus_boys[ok])
    progress("Paradox (relative strength): r(gap, GGGI) = %.3f, p = %.3g, n = %d",
             unname(ct$estimate), ct$p.value, sum(ok))
    readr::write_csv(
      tibble::tibble(x = "Gender Gap Index", y = "STEM relative-strength gap (girls-boys)",
                     n = sum(ok), r = unname(ct$estimate), p = ct$p.value),
      file.path(TAB_DIR, "stem_relative_strength_paradox_correlation.csv"))

    p <- ggplot2::ggplot(rs[ok, ],
            ggplot2::aes(x = gggi, y = relstrength_gap_girls_minus_boys, label = iso)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
      ggplot2::geom_smooth(method = "lm", se = TRUE, colour = "grey40") +
      ggplot2::geom_point(colour = "#2c7fb8") +
      ggrepel::geom_text_repel(size = 3, max.overlaps = 20) +
      ggplot2::labs(
        title = "Gender-equality paradox in STEM relative strength (PISA 2022)",
        subtitle = "Within-student STEM-vs-reading advantage, girls minus boys; a negative slope = the paradox",
        x = "Global Gender Gap Index (higher = more gender-equal)",
        y = "STEM relative-strength gap (girls - boys)") +
      ggplot2::theme_minimal(base_size = 12)
    ggplot2::ggsave(file.path(FIG_DIR, "f_relative_strength_paradox.png"), p,
                    width = 9, height = 6.5, dpi = 300, bg = "white")
    progress("Wrote outputs/figures/f_relative_strength_paradox.png")
  }
}
summarise_df(relstrength, "stem_relative_strength_by_gender")
