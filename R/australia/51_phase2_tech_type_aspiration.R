## ---------------------------------------------------------------------------
## 51_phase2_tech_type_aspiration.R  --  PHASE 2, CASE 1 (AUSTRALIA / LSAY)
##
## Completes the Australian case for the cross-national Phase-2 program by
## re-running the STEM-aspiration models so they MIRROR the harmonised Phase-2
## specification (see PISA-R/PHASE2_ANALYSIS_PLAN.md). The Phase-1 cross-national
## results reframed the question around the *gendered type* of digital use, so
## three things the original LSAY models did not foreground are added here, plus
## one optional construct:
##
##   FLAG 1 (NEEDED)      add a SOCIAL-MEDIA / online-communication predictor
##                        alongside the three gaming items. Phase 1: female-skewed
##                        social use tracks the aspiration gap as strongly as
##                        male-skewed gaming.
##   FLAG 2 (NEEDED)      add TOTAL digital leisure time as an explicit NULL
##                        control. Phase 1: it is the gendered *type*, not the
##                        *total*, that matters.
##   FLAG 3 (RECOMMENDED) confirm the aspiration outcome's STEM definition and
##                        report its weighted rate by gender, so it can be checked
##                        against the Phase-1 (ISCO) Australia row.
##   FLAG 4 (OPTIONAL)    add the within-student RELATIVE SCIENCE STRENGTH
##                        (Stoet & Geary) score as a predictor + gender interaction.
##
## Outcome spine (all Phase-2 countries): baseline_expected_stem_career_2015
##   = self-reported expectation of a STEM occupation at ~age 30 (LSAY/PISA 2015).
## Inference: weighted quasibinomial GLM + 80 BRR-Fay replicate weights (k=0.5),
## identical machinery to every other addendum script (00_addendum_helpers.R).
##
## Predictors that feed the social-media and total-time terms come from
## processed_data/lsay_y15_other_digital_leisure_dataset.rds (already extracted):
##   other_digital_social_communication_index_z_imp  (IC008 social network/chat/email)
##   other_digital_overall_index_z_imp / entuse       (total leisure ICT use)
## ---------------------------------------------------------------------------

source(file.path("publication_addendum_claude_opus48", "R", "00_addendum_helpers.R"))

analysis_data <- prepare_analysis_data()
replicate_weight_vars <- get_replicate_weight_vars(analysis_data)

## ---- spine outcome: prefer the Phase-1-matched NARROW ISCO measure ----------
## Built by 52_stem_aspiration_iso_recode.R (ISCO sub-major 21/25/31/35, health
## 22/32 separate) -> directly comparable to PISA Phase 1. Falls back to the broad
## ANZSCO flag only if the recode hasn't been run.
ASPIRATION <- "baseline_expected_stem_career_2015"
ASP_LABEL  <- "STEM career aspiration (broad ANZSCO)"
iso_path <- file.path("processed_data", "lsay_y15_stem_aspiration_iso.rds")
if (file.exists(iso_path)) {
  iso <- readRDS(iso_path)
  add <- setdiff(c("stem_aspiration_iso", "health_aspiration_iso", "expected_isco_known"), names(analysis_data))
  analysis_data <- merge(analysis_data, iso[, c("LSAYID", add)], by = "LSAYID", all.x = TRUE, sort = FALSE)
  ASPIRATION <- "stem_aspiration_iso"
  ASP_LABEL  <- "STEM career aspiration (narrow ISCO 21/25/31/35; Phase-1 matched)"
  message("[51] Spine outcome = narrow ISCO stem_aspiration_iso (Phase-1 matched).")
} else {
  message("[51] WARNING: lsay_y15_stem_aspiration_iso.rds not found -- run 52 first. ",
          "Falling back to BROAD baseline_expected_stem_career_2015 (not Phase-1 comparable).")
}

## ---- merge the digital-leisure indices (social media + total time) ---------
pick <- function(cands, d) { h <- cands[cands %in% names(d)]; if (length(h)) h[1] else NA_character_ }
z_imp <- function(x) { z <- standardize(x); z[is.na(z)] <- 0; z }

social_cands <- c("other_digital_social_communication_index_z_imp", "digital_social_network_freq", "IC008Q05TA")
total_cands  <- c("other_digital_overall_index_z_imp", "entuse", "other_digital_internet_duration_index_z_imp")

odl_path <- file.path("processed_data", "lsay_y15_other_digital_leisure_dataset.rds")
if (file.exists(odl_path)) {
  odl <- readRDS(odl_path)
  want <- intersect(unique(c(social_cands, total_cands)), names(odl))
  want <- setdiff(want, setdiff(names(analysis_data), "LSAYID"))
  if (length(want)) analysis_data <- merge(analysis_data, odl[, c("LSAYID", want)],
                                           by = "LSAYID", all.x = TRUE, sort = FALSE)
}

scol <- pick(social_cands, analysis_data)
tcol <- pick(total_cands,  analysis_data)
if (is.na(scol)) stop("[51] FLAG 1 blocked: no social-media/communication variable found. ",
                      "Expected other_digital_social_communication_index_z_imp in the other-digital-leisure dataset.")
if (is.na(tcol)) stop("[51] FLAG 2 blocked: no total digital-time variable found (expected ",
                      "other_digital_overall_index_z_imp or entuse).")

## standardise+impute if a raw (non-z) column was picked; pass through if already z_imp
analysis_data$social_comm_z  <- if (grepl("_z_imp$", scol)) to_number(analysis_data[[scol]]) else z_imp(analysis_data[[scol]])
analysis_data$total_digital_z <- if (grepl("_z_imp$", tcol)) to_number(analysis_data[[tcol]]) else z_imp(analysis_data[[tcol]])
message("[51] social-media term <- ", scol, " ; total-time term <- ", tcol)

## ---- FLAG 4: within-student relative science strength (Stoet & Geary) -------
## (z_science + z_maths)/2 - z_reading, from the sample-standardised PV means the
## helper already builds (pisa_*_z). Re-standardised for comparable OR scaling.
rs_raw <- (analysis_data$pisa_science_z + analysis_data$pisa_math_z) / 2 - analysis_data$pisa_read_z
analysis_data$stem_relstrength_z <- z_imp(rs_raw)

## ---------------------------------------------------------------------------
## Predictor sets
## ---------------------------------------------------------------------------
## model_c_predictors already contains gender, ESCS, school, parents, the three
## gaming items, science/reading enrichment, comparator hobbies and coverage.
gaming_vars <- c("game_one_player_freq_z_imp", "game_collab_online_freq_z_imp", "game_online_social_freq_z_imp")
p2_predictors      <- c(model_c_predictors, "social_comm_z", "total_digital_z")          # FLAGS 1+2
p2_predictors_rs   <- c(p2_predictors, "stem_relstrength_z")                              # + FLAG 4

local_labels <- c(
  social_comm_z = "social media / online communication use",
  total_digital_z = "total digital leisure time (null control)",
  stem_relstrength_z = "relative science strength (Stoet-Geary)")

## ===========================================================================
## (1) Full harmonised Phase-2 aspiration model  (FLAGS 1 + 2 in adjusted model)
## ===========================================================================
full_model <- coef_with_brr(
  analysis_data, outcome = ASPIRATION, predictors = p2_predictors,
  weight_var = "analysis_weight_scaled", replicate_weight_vars = replicate_weight_vars,
  model_id = "P2_FULL", model_label = "Phase-2 harmonised: Model C + social media + total digital time",
  outcome_label = ASP_LABEL, outcome_role = "pipeline_stage")
write_csv(full_model, file.path(addendum_tables_dir, "p2_aspiration_full_model_brr_fay.csv"))

## ===========================================================================
## (2) Tech-TYPE x gender interactions (gaming x gender, social x gender,
##     total-time x gender). The harmonised headline test.
## ===========================================================================
ix_terms <- paste0("gender:", c(gaming_vars, "social_comm_z", "total_digital_z"))
ix_model <- coef_with_brr(
  analysis_data, outcome = ASPIRATION, predictors = c(p2_predictors, ix_terms),
  weight_var = "analysis_weight_scaled", replicate_weight_vars = replicate_weight_vars,
  model_id = "P2_IXN", model_label = "Phase-2 harmonised: tech-type x gender interactions",
  outcome_label = ASP_LABEL, outcome_role = "pipeline_stage")
write_csv(ix_model[grepl(":", ix_model$term), , drop = FALSE],
          file.path(addendum_tables_dir, "p2_techtype_gender_interactions_brr_fay.csv"))

## ===========================================================================
## (3) Sex-stratified full models (mirrors 11_gender_stratified_focal_models)
## ===========================================================================
strat_rows <- list()
for (g in levels(analysis_data$gender)) {
  idx <- !is.na(analysis_data$gender) & analysis_data$gender == g
  cf <- tryCatch(coef_with_brr(
    analysis_data, outcome = ASPIRATION, predictors = setdiff(p2_predictors, "gender"),
    weight_var = "analysis_weight_scaled", replicate_weight_vars = replicate_weight_vars,
    model_id = paste0("P2_", g), model_label = paste0("Phase-2 harmonised within ", g),
    outcome_label = ASP_LABEL, outcome_role = "pipeline_stage", subset_index = idx),
    error = function(e) NULL)
  if (!is.null(cf)) { cf$stratum <- g; strat_rows[[g]] <- cf }
}
if (length(strat_rows))
  write_csv(do.call(rbind, strat_rows), file.path(addendum_tables_dir, "p2_aspiration_sex_stratified_brr_fay.csv"))

## ===========================================================================
## (4) FLAG 4: relative science strength main effect + gender interaction
## ===========================================================================
rs_main <- coef_with_brr(
  analysis_data, outcome = ASPIRATION, predictors = p2_predictors_rs,
  weight_var = "analysis_weight_scaled", replicate_weight_vars = replicate_weight_vars,
  model_id = "P2_RS", model_label = "Phase-2: + relative science strength",
  outcome_label = ASP_LABEL, outcome_role = "pipeline_stage")
rs_ix <- coef_with_brr(
  analysis_data, outcome = ASPIRATION, predictors = c(p2_predictors_rs, "gender:stem_relstrength_z"),
  weight_var = "analysis_weight_scaled", replicate_weight_vars = replicate_weight_vars,
  model_id = "P2_RS_IXN", model_label = "Phase-2: relative science strength x gender",
  outcome_label = ASP_LABEL, outcome_role = "pipeline_stage")
rs_out <- rbind(rs_main[rs_main$term == "stem_relstrength_z", , drop = FALSE],
                rs_ix[grepl("stem_relstrength_z", rs_ix$term), , drop = FALSE])
write_csv(rs_out, file.path(addendum_tables_dir, "p2_relative_strength_brr_fay.csv"))

## ===========================================================================
## (3b / FLAG 3) Aspiration STEM-rate by gender (BRR-Fay), for coding check
## ===========================================================================
rate_rows <- list(
  brr_rate(analysis_data, "asp_overall", ASP_LABEL, ASPIRATION, "Overall", "Overall",
           NULL, "analysis_weight_scaled", replicate_weight_vars))
for (g in levels(analysis_data$gender)) {
  idx <- !is.na(analysis_data$gender) & analysis_data$gender == g
  rate_rows[[length(rate_rows) + 1]] <- brr_rate(
    analysis_data, paste0("asp_", g), ASP_LABEL, ASPIRATION, "Gender", g, idx,
    "analysis_weight_scaled", replicate_weight_vars)
}
## sensitivity: broad ANZSCO flag rate, by gender, for contrast with the narrow spine
if ("baseline_expected_stem_career_2015" %in% names(analysis_data) &&
    ASPIRATION != "baseline_expected_stem_career_2015") {
  rate_rows[[length(rate_rows) + 1]] <- brr_rate(
    analysis_data, "asp_broad_overall", "STEM aspiration (broad ANZSCO, sensitivity)",
    "baseline_expected_stem_career_2015", "Overall (broad sensitivity)", "Overall",
    NULL, "analysis_weight_scaled", replicate_weight_vars)
  for (g in levels(analysis_data$gender)) {
    idx <- !is.na(analysis_data$gender) & analysis_data$gender == g
    rate_rows[[length(rate_rows) + 1]] <- brr_rate(
      analysis_data, paste0("asp_broad_", g), "STEM aspiration (broad ANZSCO, sensitivity)",
      "baseline_expected_stem_career_2015", "Gender (broad sensitivity)", g, idx,
      "analysis_weight_scaled", replicate_weight_vars)
  }
}
asp_rates <- do.call(rbind, rate_rows)
write_csv(asp_rates, file.path(addendum_tables_dir, "p2_aspiration_rate_by_gender_brr_fay.csv"))

## ===========================================================================
## Markdown summary
## ===========================================================================
lab <- function(t) { if (t %in% names(local_labels)) local_labels[[t]]
                     else if (t %in% names(term_labels)) unname(term_labels[t]) else t }
g_row <- function(tab, term) { r <- tab[tab$term == term, ]; if (!nrow(r)) return(NA)
  sprintf("OR %.2f [%.2f, %.2f], p=%.3g", r$odds_ratio[1], r$or_conf_low[1], r$or_conf_high[1], to_number(r$p_value)[1]) }

lines <- c(
  "# Phase 2 - Case 1: Australia (LSAY), harmonised STEM-aspiration models",
  paste0("Generated: ", format(Sys.Date(), "%Y-%m-%d")), "",
  paste0("Outcome (spine): ", ASP_LABEL, " [", ASPIRATION, "]"),
  paste0("Social-media term: ", scol, "  |  Total-time term: ", tcol),
  "",
  "## FLAG 3 - aspiration STEM rate by gender (compare to Phase-1 ISCO Australia: F 8.1% / M 16.8%)")
for (i in seq_len(nrow(asp_rates)))
  lines <- c(lines, sprintf("- %s: %s (n=%d)", asp_rates$group[i], asp_rates$weighted_percent[i], asp_rates$denominator_n[i]))
lines <- c(lines, "",
  "NOTE: LSAY aspiration uses the ANZSCO STEM-Equity-Monitor rule; Phase-1 uses ISCO sub-major 21/25/31/35",
  "(health 22/32 separate). Both target professional STEM occupations; confirm the crosswalk in the codebook.",
  "Rates differ from Phase-1 partly because LSAY is the PISA-2015 cohort, not PISA-2022.",
  "",
  "## FLAGS 1 + 2 - adjusted associations (full harmonised model)",
  paste0("- Social media / communication use: ", g_row(full_model, "social_comm_z")),
  paste0("- Total digital leisure time (NULL control): ", g_row(full_model, "total_digital_z")),
  paste0("- One-player games: ", g_row(full_model, "game_one_player_freq_z_imp")),
  paste0("- Collaborative online games: ", g_row(full_model, "game_collab_online_freq_z_imp")),
  paste0("- Online games/social networks: ", g_row(full_model, "game_online_social_freq_z_imp")),
  paste0("- Science enrichment: ", g_row(full_model, "hobby_activity_science_enrichment_score_z_imp")),
  paste0("- Male: ", g_row(full_model, "genderMale")),
  "",
  "Interpretation target: gaming and social-media terms hold with total time in the model, while total",
  "time alone is ~null -> replicates the Phase-1 'type not total' result at the individual level.",
  "",
  "## FLAG 4 - relative science strength (Stoet-Geary)",
  paste0("- Main effect: ", g_row(rs_out, "stem_relstrength_z")),
  paste0("- x Male interaction: ", g_row(rs_out, "genderMale:stem_relstrength_z")),
  "",
  "## Tables written",
  "- p2_aspiration_full_model_brr_fay.csv",
  "- p2_techtype_gender_interactions_brr_fay.csv",
  "- p2_aspiration_sex_stratified_brr_fay.csv",
  "- p2_relative_strength_brr_fay.csv",
  "- p2_aspiration_rate_by_gender_brr_fay.csv")
writeLines(lines, file.path(addendum_reports_dir, "51_phase2_tech_type_aspiration.md"), useBytes = TRUE)
message("[51] Phase-2 Australia (LSAY) harmonised aspiration models complete.")
