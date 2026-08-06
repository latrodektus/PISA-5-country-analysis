## ---------------------------------------------------------------------------
## 53_phase2_fdr.R  --  Benjamini-Hochberg FDR over the Phase-2 exposure family
##
## The Phase-2 Australian models (script 51) test several digital-technology
## exposures at once. This applies BH-FDR WITHIN defined families so the headline
## claims carry corrected q-values (mirrors the spirit of 31_multiplicity_fdr.R
## for the original pipeline). Reads the saved p2_* tables; writes q-values.
##
## Families:
##   (1) tech exposures, full model:  one-player, collaborative-online,
##       online-social gaming, social-media, total digital time   (the Phase-1 channels)
##   (2) tech x gender interactions:  the 5 corresponding interaction terms
##   (3) within-sex tech exposures:   the 5 tech terms, separately for Female / Male
## ---------------------------------------------------------------------------

source(file.path("publication_addendum_claude_opus48", "R", "00_addendum_helpers.R"))

TECH <- c("game_one_player_freq_z_imp", "game_collab_online_freq_z_imp",
          "game_online_social_freq_z_imp", "social_comm_z", "total_digital_z")
IXN  <- paste0("genderMale:", TECH)
read_t <- function(f) { p <- file.path(addendum_tables_dir, f)
  if (file.exists(p)) utils::read.csv(p, stringsAsFactors = FALSE) else NULL }

bh <- function(df, terms, family) {
  d <- df[df$term %in% terms, c("term", "term_label", "odds_ratio", "p_value"), drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$family <- family
  d$q_value_BH <- stats::p.adjust(d$p_value, method = "BH")
  d$survives_FDR05 <- d$q_value_BH < 0.05
  d[order(d$p_value), ]
}

out <- list()
full <- read_t("p2_aspiration_full_model_brr_fay.csv")
if (!is.null(full)) out[["tech_full"]] <- bh(full, TECH, "tech exposures (full model)")

ixn <- read_t("p2_techtype_gender_interactions_brr_fay.csv")
if (!is.null(ixn)) out[["tech_ixn"]] <- bh(ixn, IXN, "tech x gender interactions")

strat <- read_t("p2_aspiration_sex_stratified_brr_fay.csv")
if (!is.null(strat) && "stratum" %in% names(strat)) {
  for (g in unique(strat$stratum)) {
    sub <- strat[strat$stratum == g, , drop = FALSE]
    out[[paste0("tech_", g)]] <- bh(sub, TECH, paste0("tech exposures within ", g))
  }
}

res <- do.call(rbind, out)
res <- res[, c("family", "term", "term_label", "odds_ratio", "p_value", "q_value_BH", "survives_FDR05")]
write_csv(res, file.path(addendum_tables_dir, "p2_fdr_adjusted.csv"))

## --- markdown ---
lines <- c("# Phase-2 Case 1 (Australia) -- BH-FDR adjusted exposure family",
           paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
           "q = Benjamini-Hochberg FDR within each family. Survives = q < 0.05.", "")
for (fam in unique(res$family)) {
  lines <- c(lines, paste0("## ", fam))
  s <- res[res$family == fam, ]
  for (i in seq_len(nrow(s)))
    lines <- c(lines, sprintf("- %s: OR %.2f, p=%.3g, q=%.3g  %s",
               s$term[i], s$odds_ratio[i], s$p_value[i], s$q_value_BH[i],
               ifelse(s$survives_FDR05[i], "[survives]", "[ns under FDR]")))
  lines <- c(lines, "")
}
writeLines(lines, file.path(addendum_reports_dir, "53_phase2_fdr.md"), useBytes = TRUE)
message("[53] Wrote p2_fdr_adjusted.csv and 53_phase2_fdr.md")
