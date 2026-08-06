## =============================================================================
## 17_ind52_figures.R  --  FIGURES FOR THE 51-ECONOMY COMMON-INSTRUMENT ANALYSIS
## =============================================================================
## Builds four figures FROM THE AGGREGATE OUTPUT TABLES ONLY (outputs/tables/
## ind52_*.csv), so this runs anywhere the repository exists, microdata or not.
##
##   Fig A  Two associations, 51 economies: caterpillar of the per-economy
##          gaming and social-media estimates, sorted, with the pooled REML
##          estimate, its Hartung-Knapp interval, and the PREDICTION interval.
##          The visual point: social media is negative almost everywhere and its
##          prediction interval excludes 1; gaming is small and its does not.
##
##   Fig B  The theory figure: each economy's gaming slope against how prevalent
##          gaming is there, with the inverse-variance-weighted meta-regression
##          line. A downward slope is the direct evidence that gaming carries
##          information about STEM orientation only where playing is socially
##          distinctive. Panel 2 repeats it against the sex division of gaming.
##
##   Fig C  How much of the sex gap unequal digital use accounts for, per
##          economy: observed gap and the portion that closes when girls are
##          given boys' distributions, ordered by gap size.
##
##   Fig D  Achievement sensitivity: unadjusted vs achievement-adjusted pooled
##          estimates for the focal terms, so the reader can see at a glance
##          that gaming survives, social media attenuates but holds, and the
##          sex moderation does not survive.
##
## COLOUR-BLIND SAFETY: every contrast is carried by BOTH colour and shape (or
## by position), following the convention used in the manuscript's other
## figures. Okabe-Ito palette throughout.
##
## Outputs: outputs/figures/ind52/figA..figD.(png|pdf), 300 dpi.
## Run from PISA-R/ (or with PISA_REPO_ROOT set) AFTER scripts 14 and 16.
## =============================================================================

suppressPackageStartupMessages(library(ggplot2))
if (!exists("TAB_DIR")) source("R/00_setup.R")

FIG_DIR <- file.path(OUT_DIR, "figures", "ind52")
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)

tbl <- function(name) {
  p <- file.path(TAB_DIR, name)
  if (!file.exists(p)) stop("[17] Missing ", p, " -- run scripts 14 and 16 first.")
  utils::read.csv(p, check.names = FALSE, stringsAsFactors = FALSE)
}
save_fig <- function(pl, name, w, h) {
  ggsave(file.path(FIG_DIR, paste0(name, ".png")), pl, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(FIG_DIR, paste0(name, ".pdf")), pl, width = w, height = h, bg = "white")
  progress("[17] wrote %s", name)
}
okabe <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9")
theme_ms <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold", size = 12))

coefs <- tbl("ind52_country_coefs.csv")
meta  <- tbl("ind52_meta.csv")
dec   <- tbl("ind52_decomposition.csv")
mr    <- tbl("ind52_metaregression.csv")

## ===========================================================================
## Fig A -- caterpillar of per-economy estimates, with pooled + prediction
## ===========================================================================
main <- coefs[coefs$model == "main" & coefs$term %in% c("gaming_z", "social_z"), ]
main$panel <- ifelse(main$term == "gaming_z", "Gaming", "Social media")
## order economies by their gaming estimate so both panels share one ordering
ord <- main$country[main$term == "gaming_z"][order(main$odds_ratio[main$term == "gaming_z"])]
main$country <- factor(main$country, levels = ord)

pooled <- meta[meta$model == "main" & meta$term %in% c("gaming_z", "social_z"), ]
pooled$panel <- ifelse(pooled$term == "gaming_z", "Gaming", "Social media")

figA <- ggplot(main, aes(x = odds_ratio, y = country, colour = panel, shape = panel)) +
  ## prediction interval as a pale band, HK interval as a darker band
  geom_rect(data = pooled, inherit.aes = FALSE,
            aes(xmin = pred_lo, xmax = pred_hi, ymin = -Inf, ymax = Inf),
            fill = "grey85", alpha = 0.5) +
  geom_rect(data = pooled, inherit.aes = FALSE,
            aes(xmin = ci_HK_lo, xmax = ci_HK_hi, ymin = -Inf, ymax = Inf),
            fill = "grey65", alpha = 0.5) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey40", linewidth = 0.3) +
  geom_vline(data = pooled, aes(xintercept = or), colour = "black", linewidth = 0.4) +
  geom_pointrange(aes(xmin = or_conf_low, xmax = or_conf_high), size = 0.22, stroke = 0.5) +
  facet_wrap(~panel, scales = "free_x") +
  scale_colour_manual(values = okabe[c(1, 2)], guide = "none") +
  scale_shape_manual(values = c(Gaming = 16, `Social media` = 17), guide = "none") +
  scale_x_log10() +
  labs(x = "Odds ratio per +1 SD (log scale, 95% CI, design-based)", y = NULL,
       title = "One instrument, 51 economies",
       caption = paste0("Dark band: pooled REML estimate with Hartung-Knapp interval. Pale band: prediction interval for a new economy.\n",
                        "Social media is negative in 50 of 51 economies and its prediction interval excludes 1; gaming's does not.")) +
  theme_ms + theme(axis.text.y = element_text(size = 6))
save_fig(figA, "figA_caterpillar_51_economies", 9, 8)

## ===========================================================================
## Fig B -- THE THEORY FIGURE: gaming slope vs gaming culture
## ===========================================================================
g <- coefs[coefs$model == "main" & coefs$term == "gaming_z",
           c("country", "estimate", "std_error", "odds_ratio")]
b <- merge(g, dec[, c("country", "gaming_prevalence", "gaming_sd_diff")], by = "country")
b$w <- 1 / (b$std_error^2)

mk_panel <- function(xvar, xlab, ttl) {
  d <- b; d$x <- d[[xvar]]
  fit <- stats::lm(estimate ~ x, data = d, weights = d$w)
  s <- summary(fit)$coefficients
  lab <- sprintf("slope %+.3f (SE %.3f), p = %.3g", s[2, 1], s[2, 2], s[2, 4])
  ggplot(d, aes(x = x, y = odds_ratio)) +
    geom_hline(yintercept = 1, linetype = 2, colour = "grey55", linewidth = 0.3) +
    geom_smooth(aes(weight = w), method = "lm", formula = y ~ x, se = TRUE,
                colour = okabe[1], fill = okabe[1], alpha = 0.15, linewidth = 0.6) +
    geom_point(aes(size = w), colour = okabe[1], alpha = 0.65) +
    scale_size_continuous(range = c(1, 4.5), guide = "none") +
    scale_y_log10() +
    labs(x = xlab, y = "Gaming association (OR per +1 SD, log scale)",
         title = ttl, subtitle = lab) +
    theme_ms
}
p1 <- mk_panel("gaming_prevalence", "How much adolescents game in that economy (mean time-band rank)",
               "Where gaming is common, it stops marking STEM orientation")
p2 <- mk_panel("gaming_sd_diff", "How sex-divided gaming is (male - female, SD units)",
               "Where gaming is more sex-divided, the marker is stronger")
figB <- if (requireNamespace("patchwork", quietly = TRUE)) {
  patchwork::wrap_plots(p1, p2, ncol = 2)
} else p1     # patchwork optional; falls back to the primary panel
save_fig(figB, "figB_metaregression_gaming_culture", 11, 5)
if (!requireNamespace("patchwork", quietly = TRUE)) {
  save_fig(p2, "figB2_metaregression_sex_division", 6, 5)
  progress("[17] patchwork not installed: wrote the two meta-regression panels separately.")
}

## ===========================================================================
## Fig C -- how much of the gap unequal digital use accounts for
## ===========================================================================
d3 <- dec[is.finite(dec$gap_pp), ]
d3 <- d3[order(d3$gap_pp), ]
d3$country <- factor(d3$country, levels = d3$country)
figC <- ggplot(d3, aes(y = country)) +
  geom_segment(aes(x = 0, xend = gap_pp, yend = country), colour = "grey75", linewidth = 1.6) +
  geom_segment(aes(x = 0, xend = explained_pp, yend = country), colour = okabe[2], linewidth = 1.6) +
  geom_point(aes(x = gap_pp), colour = "grey35", size = 1.5, shape = 16) +
  geom_point(aes(x = explained_pp), colour = okabe[2], size = 1.5, shape = 17) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  labs(x = "Percentage points", y = NULL,
       title = "The sex gap in STEM aspiration, and the sliver of it digital use accounts for",
       caption = paste0("Grey circle: observed sex gap. Orange triangle: the portion that closes when girls are given boys'\n",
                        "gaming and social-media distributions (g-computation, all else fixed). Median share across economies: 1.6%.")) +
  theme_ms + theme(axis.text.y = element_text(size = 6))
save_fig(figC, "figC_gap_decomposition_51", 8, 8)

## ===========================================================================
## Fig D -- achievement sensitivity, unadjusted vs adjusted
## ===========================================================================
cmp_path <- file.path(TAB_DIR, "ind52_achievement_comparison.csv")
if (file.exists(cmp_path)) {
  cmp <- utils::read.csv(cmp_path, stringsAsFactors = FALSE)
  keep <- cmp$domain == "science" &
          cmp$term %in% c("gaming_z", "social_z", "gaming_z:sexMale", "sexMale")
  cmp <- cmp[keep & is.finite(cmp$or_unadjusted), ]
  lab <- c(gaming_z = "Gaming", social_z = "Social media",
           `gaming_z:sexMale` = "Gaming x male", sexMale = "Male")
  long <- rbind(
    data.frame(model = cmp$model, term = lab[cmp$term], adj = "Sex + SES",
               or = cmp$or_unadjusted, lo = cmp$lo_unadjusted, hi = cmp$hi_unadjusted),
    data.frame(model = cmp$model, term = lab[cmp$term], adj = "+ achievement",
               or = cmp$or, lo = cmp$ci_HK_lo, hi = cmp$ci_HK_hi))
  long$adj <- factor(long$adj, levels = c("Sex + SES", "+ achievement"))
  long <- long[long$model == "main" | long$term == "Gaming x male", ]
  figD <- ggplot(long, aes(x = or, y = term, colour = adj, shape = adj)) +
    geom_vline(xintercept = 1, linetype = 2, colour = "grey55", linewidth = 0.3) +
    geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = 0.5),
                    size = 0.5, stroke = 0.7) +
    scale_colour_manual(values = okabe[c(1, 5)]) +
    scale_shape_manual(values = c(`Sex + SES` = 16, `+ achievement` = 17)) +
    scale_x_log10() +
    labs(x = "Pooled odds ratio (log scale, Hartung-Knapp interval)", y = NULL,
         colour = NULL, shape = NULL,
         title = "Achievement is not the explanation",
         caption = paste0("Gaming survives adjustment for science achievement (it strengthens slightly); social media attenuates\n",
                          "by about a third but remains clearly negative; the sex moderation does not survive.")) +
    theme_ms
  save_fig(figD, "figD_achievement_sensitivity", 8, 4.6)
} else progress("[17] achievement comparison not found -- skipping Fig D (run script 16).")

progress("[17] All figures written to %s", FIG_DIR)
