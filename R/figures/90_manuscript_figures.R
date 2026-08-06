## ---------------------------------------------------------------------------
## 90_manuscript_figures.R -- the four manuscript figures
##
## Builds all figures FROM THE COLLECTED AGGREGATE OUTPUTS ONLY (outputs/...),
## so it runs anywhere the repository exists, data access or not. ggplot2 only.
##   Fig 1  Population signal: digital gender segregation vs the aspiration gap
##          (52 economies; social-media and gaming panels)
##   Fig 2  Five societies, one spine: aspiration rates by sex + PISA reference
##          (the universal male skew, Korea's extremity, and spine validation)
##   Fig 3  The gradient: per-country harmonised gaming / social-media estimates
##   Fig 4  The synthesis: country estimates + RE diamonds + I2 per pooled term
##          (the universal / graded / local taxonomy in one image)
## Outputs: outputs/figures/manuscript/fig{1..4}.(png|pdf), 300 dpi.
## Run from the repo root (or with PISA_REPO_ROOT set), AFTER run_all.R.
## ---------------------------------------------------------------------------
suppressPackageStartupMessages(library(ggplot2))
repo <- Sys.getenv("PISA_REPO_ROOT", unset = ".")
fig_dir <- file.path(repo, "outputs", "figures", "manuscript")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
tbl <- function(comp, name) {
  p <- file.path(repo, "outputs", comp, "tables", name)
  if (!file.exists(p)) stop("[90] Missing: ", p, " -- run run_all.R first.")
  utils::read.csv(p, check.names = FALSE)
}
save_fig <- function(pl, name, w, h) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), pl, width = w, height = h, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), pl, width = w, height = h, bg = "white")
  message("[90] wrote ", name)
}
okabe <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00")
theme_ms <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold"))

## ---- Fig 1: population scatter ----------------------------------------------
lk <- tbl("phase1", "tech_aspiration_gap_linked.csv")
pick_item <- function(pat, lab) { s <- lk[grepl(pat, lk$item_label, ignore.case = TRUE), ]; s$panel <- lab; s }
d1 <- rbind(pick_item("Communicate", "Social media gap (girls - boys)"),
            pick_item("video-?ga",   "Gaming gap (girls - boys)"))
fig1 <- ggplot(d1, aes(x = tech_gap, y = 100 * stem_aspiration_gap)) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey40", linewidth = 0.5) +
  geom_point(colour = okabe[1], alpha = 0.75) +
  facet_wrap(~panel, scales = "free_x") +
  labs(x = "Technology-use gender gap (girls - boys, response-band units)",
       y = "STEM-aspiration gap (girls - boys, percentage points)",
       caption = "Each point one economy (PISA 2022, 52 full-ICT economies). Negative y = boys aspire more.") +
  theme_ms
save_fig(fig1, "fig1_population_signal", 8.5, 4.4)

## ---- Fig 2: five societies, one spine (locked memo values + PISA references) --
## Values are the locked Case 1-5 spine tables; PISA references from Phase 1.
d2 <- data.frame(
  panel = rep(c("Australia\n(LSAY 2015)", "UK\n(MCS 2015)", "Germany\n(NEPS 2010)",
                "USA\n(HSLS 2009)", "Korea\n(KELS 2017)"), each = 2),
  sex = rep(c("Girls", "Boys"), 5),
  panel_rate = c(9.7, 25.7, 5.6, 21.8, 7.9, 14.8, 7.4, 11.8, 3.1, 16.6),
  pisa_ref  = c(8.1, 16.8, 5.4, 15.1, 5.5, 9.5, 6.7, 15.7, 7.7, 16.4))
d2$panel <- factor(d2$panel, levels = unique(d2$panel))
## Colour-blind safety: sex is double-coded (Okabe-Ito colour AND symbol family:
## girls = circles, boys = triangles), and the data source is coded by FILL
## (coloured fill = panel estimate; white/open = PISA 2022 reference), so every
## contrast survives greyscale. The dodged y positions are computed manually so
## each grey connector joins its own pair of points EXACTLY (position_dodge2
## offsets segments and points differently, which left the connectors adrift).
d2$y <- as.numeric(d2$panel) + ifelse(d2$sex == "Girls", 0.16, -0.16)
fig2 <- ggplot(d2, aes(y = y, colour = sex, shape = sex)) +
  geom_segment(aes(x = pisa_ref, xend = panel_rate, yend = y),
               colour = "grey70", linewidth = 0.4) +
  geom_point(aes(x = pisa_ref), fill = "white", size = 2.6, stroke = 0.7) +
  geom_point(aes(x = panel_rate, fill = sex), size = 3, stroke = 0.7) +
  scale_colour_manual(values = c(Boys = okabe[4], Girls = okabe[1])) +
  scale_fill_manual(values = c(Boys = okabe[4], Girls = okabe[1]), guide = "none") +
  scale_shape_manual(values = c(Girls = 21, Boys = 24)) +
  scale_y_continuous(breaks = seq_along(levels(d2$panel)), labels = levels(d2$panel)) +
  guides(colour = guide_legend(override.aes = list(fill = c(okabe[4], okabe[1])))) +
  labs(x = "STEM-aspiration rate (%)", y = NULL, colour = NULL, shape = NULL,
       caption = "Filled = panel estimate (harmonised narrow-STEM spine); open = PISA 2022 reference for that economy.\nGirls = circles, boys = triangles; each grey line joins one sex's reference to its panel estimate.\nThe Korean male rate lands on its PISA reference (16.6 vs 16.4), externally validating the free-text classifier.") +
  theme_ms
save_fig(fig2, "fig2_five_societies_one_spine", 7.5, 4.6)

## ---- Fig 3 + 4 inputs: per-country harmonised estimates + metas ---------------
countries <- c(au = "Australia", uk = "UK", germany = "Germany", usa = "USA", korea = "Korea")
pc <- do.call(rbind, lapply(names(countries), function(cc) {
  x <- tbl("pooled", paste0(cc, "_fullsample_main_coefs.csv")); x$country <- countries[[cc]]; x }))
pc$country <- factor(pc$country, levels = rev(c("Australia", "UK", "USA", "Germany", "Korea")))

## ---- Fig 3: the gradient ------------------------------------------------------
d3 <- pc[pc$term %in% c("gaming_z", "social_z"), ]
d3$term_lab <- ifelse(d3$term == "gaming_z", "Gaming", "Social media")
## Colour-blind safety: term is double-coded (colour AND shape:
## gaming = circles, social media = triangles).
fig3 <- ggplot(d3, aes(x = odds_ratio, y = country, colour = term_lab, shape = term_lab)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey55", linewidth = 0.3) +
  geom_pointrange(aes(xmin = or_conf_low, xmax = or_conf_high),
                  position = position_dodge(width = 0.5), size = 0.5) +
  scale_x_log10(breaks = c(0.6, 0.7, 0.85, 1, 1.2, 1.5, 1.8)) +
  scale_colour_manual(values = okabe[c(1, 2)]) +
  scale_shape_manual(values = c("Gaming" = 16, "Social media" = 17)) +
  labs(x = "Odds ratio per +1 SD (log scale, 95% CI, design-based)", y = NULL, colour = NULL, shape = NULL,
       caption = "Harmonised full-sample models. Gaming: clear in the Anglosphere, weak in Germany, absent in Korea;\nsocial media: Korea anchors the negative end.") +
  theme_ms
save_fig(fig3, "fig3_gradient", 7.5, 4.4)

## ---- Fig 4: the synthesis ------------------------------------------------------
mm <- tbl("pooled", "meta_fullsample_main_fe_re.csv")
mi <- tbl("pooled", "meta_fullsample_interactions_fe_re.csv")
ml <- tbl("pooled", "meta_lowses_main_fe_re.csv")
pci <- do.call(rbind, lapply(names(countries), function(cc) {
  x <- tbl("pooled", paste0(cc, "_fullsample_coefs.csv")); x$country <- countries[[cc]]; x }))
pcl <- do.call(rbind, lapply(names(countries), function(cc) {
  f <- file.path(repo, "outputs", "pooled", "tables", paste0(cc, "_lowses_main_coefs.csv"))
  if (!file.exists(f)) return(NULL)
  x <- utils::read.csv(f, check.names = FALSE); x$country <- countries[[cc]]; x }))

grab <- function(points, meta, term, lab) {
  p <- points[points$term == term, c("odds_ratio", "or_conf_low", "or_conf_high", "country")]
  m <- meta[meta$term == term, ]
  if (!nrow(m)) return(NULL)
  list(points = cbind(p, row = lab),
       diamond = data.frame(row = lab, or = m$or_RE, lo = m$or_RE_lo, hi = m$or_RE_hi,
                            i2 = sprintf("I² = %.0f%%", 100 * m$I2)))
}
rows <- list(
  grab(pc,  mm, "gaming_z",            "Gaming (main effect)"),
  grab(pc,  mm, "social_z",            "Social media (main effect)"),
  grab(pci, mi, "gaming_z:genderMale", "Gaming × male (moderation test)"),
  grab(pci, mi, "gaming_z",            "Gaming, female slope"),
  grab(pcl, ml, "gaming_z",            "Low-SES: gaming"))
pts <- do.call(rbind, lapply(rows, `[[`, "points"))
dia <- do.call(rbind, lapply(rows, `[[`, "diamond"))
ord <- rev(c("Gaming (main effect)", "Social media (main effect)",
             "Gaming × male (moderation test)", "Gaming, female slope", "Low-SES: gaming"))
pts$row <- factor(pts$row, levels = ord); dia$row <- factor(dia$row, levels = ord)
## Colour-blind safety: country is double-coded (colour AND shape), and the
## pooled estimate is a large black diamond, so rows read fully in greyscale.
fig4 <- ggplot() +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey55", linewidth = 0.3) +
  geom_point(data = pts, aes(x = odds_ratio, y = row, colour = country, shape = country),
             position = position_jitter(height = 0.12, width = 0), size = 2.3, alpha = 0.85) +
  geom_errorbarh(data = dia, aes(xmin = lo, xmax = hi, y = row), height = 0.18, linewidth = 0.9) +
  geom_point(data = dia, aes(x = or, y = row), shape = 18, size = 4.2) +
  geom_text(data = dia, aes(x = or, y = row, label = i2), vjust = -1.5, size = 3.1) +
  scale_x_log10(breaks = c(0.7, 0.8, 0.9, 1, 1.1, 1.25, 1.5)) +
  scale_colour_manual(values = okabe) +
  scale_shape_manual(values = c(Australia = 16, UK = 17, USA = 15, Germany = 3, Korea = 8)) +
  labs(x = "Odds ratio (log scale)", y = NULL, colour = NULL, shape = NULL,
       caption = "Coloured points (one shape per country): the five country estimates. Black diamond: random-effects pooled estimate (95% CI), I² above.\nHomogeneous rows (I² = 0%): the null gender moderation and the small female gaming slope. Graded/local rows: large I².") +
  theme_ms
save_fig(fig4, "fig4_synthesis_taxonomy", 8.2, 5.4)
message("[90] All figures written to ", fig_dir)
