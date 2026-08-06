## ---------------------------------------------------------------------------
## 00_addendum_helpers.R
##
## Shared plumbing for the analysis addendum. This is a faithful port of the
## machinery in publication_pipeline/R/15_build_design_ready_inference.R, with a
## few functions generalized (outcome label, optional subset, generic scenario/
## contrast frames) so the new analyses can reuse identical weighting, BRR-Fay
## inference, plausible-value pooling, and predicted-probability logic.
##
## Nothing here writes to the existing pipeline. Source this from each addendum
## script. Run all addendum scripts FROM THE PROJECT ROOT (the directory that
## contains both publication_pipeline/ and processed_data/).
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)

## ---- paths ---------------------------------------------------------------

addendum_dir <- "publication_addendum_claude_opus48"
if (!dir.exists(addendum_dir)) {
  stop("Run addendum scripts from the project root (cannot find '", addendum_dir, "').")
}

addendum_tables_dir <- file.path(addendum_dir, "outputs", "tables")
addendum_reports_dir <- file.path(addendum_dir, "outputs", "reports")
dir.create(addendum_tables_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(addendum_reports_dir, showWarnings = FALSE, recursive = TRUE)

focused_path <- file.path("processed_data", "lsay_y15_focused_equity_story_dataset.rds")
design_path <- file.path("processed_data", "lsay_y15_pisa_design_variables.rds")
videogame_mechanism_path <- file.path("processed_data", "lsay_y15_videogame_mechanism_dataset.rds")
hobby_scores_path <- file.path("processed_data", "lsay_y15_hobby_activity_scores.rds")
raw_core_path <- file.path("raw_data", "01. LSAY 2015 Cohort Version 9.0 (STATA)",
                           "2_LSAY_Y15_2024_STATA_100144_general.dta")

## ---- science-enrichment composite version --------------------------------
## PRIMARY science enrichment now includes all nine PISA ST146 science-activity
## items, i.e. the original eight (Q01-Q08) plus Q09 (following science news via
## blogs/microblogging), which is a science item by content. The original 8-item
## composite is retained as `..._8_...` for the reconciliation gate (which checks
## the published 8-item spec) and as a reported sensitivity. Set the flag FALSE to
## revert the primary composite to 8 items.
SCIENCE_ENRICHMENT_INCLUDE_Q09 <- TRUE
science_enrichment_items9 <- c(
  "ha_ST146Q01TA", "ha_ST146Q02TA", "ha_ST146Q03TA", "ha_ST146Q04TA",
  "ha_ST146Q05TA", "ha_ST146Q06NA", "ha_ST146Q07NA", "ha_ST146Q08NA",
  "ha_ST146Q09NA"
)

if (!file.exists(focused_path)) {
  stop("Missing focused analysis dataset: ", focused_path)
}
if (!file.exists(design_path)) {
  stop("Missing PISA design variable extract: ", design_path,
       ". Run publication_pipeline stage 05 first.")
}

## ---- small helpers (identical to stage 15) -------------------------------

write_csv <- function(d, path) {
  utils::write.csv(d, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}

to_number <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

as_binary <- function(x) {
  y <- to_number(x)
  y[!(y %in% c(0, 1))] <- NA_real_
  y
}

clean_weight <- function(w) {
  w <- to_number(w)
  w[is.na(w) | w <= 0] <- NA_real_
  w
}

weighted_total <- function(w) {
  sum(w[!is.na(w)], na.rm = TRUE)
}

standardize <- function(x) {
  x <- to_number(x)
  sx <- stats::sd(x, na.rm = TRUE)
  mx <- mean(x, na.rm = TRUE)
  if (!is.finite(sx) || sx == 0) {
    return(rep(NA_real_, length(x)))
  }
  (x - mx) / sx
}

read_dta_any <- function(path) {
  if (requireNamespace("haven", quietly = TRUE)) return(as.data.frame(haven::read_dta(path)))
  if (requireNamespace("foreign", quietly = TRUE)) return(foreign::read.dta(path, convert.factors = FALSE))
  stop("Need the 'haven' or 'foreign' package to read the raw LSAY .dta file.")
}

get_st146_hobby_scores <- function(vars = science_enrichment_items9) {
  if (!file.exists(hobby_scores_path)) {
    stop("Missing hobby/activity score file: ", hobby_scores_path)
  }
  hs <- readRDS(hobby_scores_path)
  keep <- intersect(c("LSAYID", vars), names(hs))
  out <- hs[, keep, drop = FALSE]
  missing_vars <- setdiff(vars, names(out))
  if (length(missing_vars) == 0) return(out)

  if (!file.exists(raw_core_path)) {
    warning("[helpers] Raw LSAY core not found; cannot rebuild missing ST146 items: ",
            paste(missing_vars, collapse = ", "))
    return(out)
  }

  core <- read_dta_any(raw_core_path)
  id_col <- c("LSAYID", "lsayid", "STIDSTD")
  id_col <- id_col[id_col %in% names(core)][1]
  if (is.na(id_col)) {
    warning("[helpers] Raw LSAY core has no LSAYID/STIDSTD; cannot rebuild missing ST146 items.")
    return(out)
  }

  rebuilt <- data.frame(LSAYID = core[[id_col]])
  raw_vars <- sub("^ha_", "", missing_vars)
  for (i in seq_along(missing_vars)) {
    raw_name <- raw_vars[[i]]
    if (!raw_name %in% names(core)) next
    y <- to_number(core[[raw_name]])
    y[!(y %in% 1:4)] <- NA_real_
    rebuilt[[missing_vars[[i]]]] <- 5 - y
  }

  add <- intersect(missing_vars, names(rebuilt))
  if (length(add) == 0) {
    warning("[helpers] Raw LSAY core did not contain requested ST146 items: ",
            paste(missing_vars, collapse = ", "))
    return(out)
  }
  merge(out, rebuilt[, c("LSAYID", add), drop = FALSE], by = "LSAYID", all.x = TRUE, sort = FALSE)
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "NA", formatC(x, digits = digits, format = "f"))
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "NA", paste0(formatC(100 * x, digits = digits, format = "f"), "%"))
}

fmt_pp <- function(x, digits = 1) {
  ifelse(is.na(x), "NA", paste0(formatC(100 * x, digits = digits, format = "f"), " percentage points"))
}

make_formula <- function(outcome, predictors) {
  stats::as.formula(paste(outcome, "~", paste(predictors, collapse = " + ")))
}

complete_model_data <- function(data, formula, extra_vars = character()) {
  vars <- unique(c(all.vars(formula), extra_vars))
  vars <- intersect(vars, names(data))
  data[stats::complete.cases(data[, vars, drop = FALSE]), , drop = FALSE]
}

term_labels <- c(
  genderMale = "male respondent",
  escs_z = "socioeconomic status (ESCS)",
  school_geolocationProvincial = "school geolocation: provincial",
  school_geolocationRemote = "school geolocation: remote",
  `parent_stem_statusParent STEM occupation` = "parent STEM occupation",
  `parent_stem_statusParent occupation missing` = "parent occupation missing",
  `parent_health_statusParent health occupation` = "parent health occupation",
  `parent_health_statusParent occupation missing` = "parent health occupation missing",
  `school_sector_modelCatholic` = "school sector: Catholic",
  `school_sector_modelIndependent/private` = "school sector: independent/private",
  hobby_activity_science_enrichment_score_z_imp = "science enrichment",
  hobby_activity_reading_study_enrichment_score_z_imp = "reading/study/news enrichment",
  hobby_activity_cluster01_score_z_imp = "extra instruction/offline commitments",
  game_one_player_freq_z_imp = "one-player games",
  game_collab_online_freq_z_imp = "collaborative online games",
  game_online_social_freq_z_imp = "online games/social networks",
  sport_physical_activity_z_imp = "sport/physical activity",
  arts_music_instruction_z_imp = "arts/music instruction",
  tv_video_activity_z_imp = "TV/video screen media",
  hobby_activity_observed_prop_z = "activity score coverage",
  game_observed_count_z = "videogame item coverage",
  pisa_math_z = "PISA mathematics achievement",
  pisa_read_z = "PISA reading achievement",
  pisa_science_z = "PISA science achievement",
  pisa_math_pv_z = "PISA mathematics achievement",
  pisa_read_pv_z = "PISA reading achievement",
  pisa_science_pv_z = "PISA science achievement",
  `immigrant_statusSecond-generation` = "second-generation immigrant background",
  `immigrant_statusFirst-generation` = "first-generation immigrant background",
  `lboteOther language at home` = "other language at home",
  `indigenous_statusIndigenous` = "Indigenous"
)

label_term <- function(term) {
  out <- character(length(term))
  for (i in seq_along(term)) {
    t <- term[[i]]
    if (t == "(Intercept)") {
      out[[i]] <- "intercept"
    } else if (t %in% names(term_labels)) {
      out[[i]] <- unname(term_labels[t])
    } else if (grepl(":", t, fixed = TRUE)) {
      ## interaction term: label each side then join with " x "
      parts <- strsplit(t, ":", fixed = TRUE)[[1]]
      labelled <- vapply(parts, function(p) {
        if (p %in% names(term_labels)) unname(term_labels[p]) else p
      }, character(1))
      out[[i]] <- paste(labelled, collapse = " x ")
    } else {
      out[[i]] <- t
    }
  }
  out
}

## ---- analysis data prep (identical decisions to stage 15) ----------------

prepare_analysis_data <- function() {
  focused <- readRDS(focused_path)
  design <- readRDS(design_path)
  design_keep <- setdiff(names(design), intersect(names(design), setdiff(names(focused), "LSAYID")))
  d <- merge(focused, design[design_keep], by = "LSAYID", all.x = TRUE, sort = FALSE)
  if ("sample_group" %in% names(d)) {
    d <- d[!is.na(d$sample_group) & d$sample_group == "PISA", , drop = FALSE]
  } else if ("SAMPLE" %in% names(d)) {
    d <- d[!is.na(d$SAMPLE) & d$SAMPLE == 1, , drop = FALSE]
  }

  d$analysis_weight_scaled <- clean_weight(d$W_FSTUWT_scaled)
  d$gender <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
  d$school_geolocation <- stats::relevel(factor(as.character(d$school_geolocation)), ref = "Metropolitan")
  d$school_sector_model <- factor(
    as.character(d$school_sector),
    levels = c("Government", "Catholic", "Independent"),
    labels = c("Public/government", "Catholic", "Independent/private")
  )
  d$school_sector_model <- stats::relevel(d$school_sector_model, ref = "Public/government")

  d$parent_stem_status <- ifelse(
    is.na(d$parent_any_stem_isco),
    "Parent occupation missing",
    ifelse(d$parent_any_stem_isco == 1, "Parent STEM occupation", "No parent STEM occupation")
  )
  d$parent_stem_status <- factor(
    d$parent_stem_status,
    levels = c("No parent STEM occupation", "Parent STEM occupation", "Parent occupation missing")
  )
  d$parent_health_status <- ifelse(
    is.na(d$parent_any_health_isco),
    "Parent occupation missing",
    ifelse(d$parent_any_health_isco == 1, "Parent health occupation", "No parent health occupation")
  )
  d$parent_health_status <- factor(
    d$parent_health_status,
    levels = c("No parent health occupation", "Parent health occupation", "Parent occupation missing")
  )

  d$pisa_math_z <- standardize(d$pisa_math_pv_mean)
  d$pisa_read_z <- standardize(d$pisa_read_pv_mean)
  d$pisa_science_z <- standardize(d$pisa_science_pv_mean)

  d$stem_aspiration_to_sie_pathway_pub <- ifelse(
    d$baseline_expected_stem_career_2015 == 1,
    d$any_admin_sie_pathway,
    NA_real_
  )
  d$nonstem_aspiration_to_sie_pathway_pub <- ifelse(
    d$baseline_expected_stem_career_2015 == 0,
    d$any_admin_sie_pathway,
    NA_real_
  )
  d$sie_to_stem_job_pub <- ifelse(
    d$any_admin_sie_pathway == 1,
    d$any_observed_stem_main_job_2016_2024,
    NA_real_
  )

  ## --- PRIMARY science enrichment = 9-item composite (ST146 Q01-Q09) -------
  ## Keep the published 8-item composite as `..._8_...` (used by the reconciliation
  ## gate), then OVERWRITE the standard predictor column with the 9-item composite
  ## so every downstream model uses the 9-item version without further edits.
  if (isTRUE(SCIENCE_ENRICHMENT_INCLUDE_Q09) && file.exists(hobby_scores_path) &&
      "hobby_activity_science_enrichment_score_z_imp" %in% names(d)) {
    d$hobby_activity_science_enrichment8_score_z_imp <- d$hobby_activity_science_enrichment_score_z_imp
    hs <- get_st146_hobby_scores(science_enrichment_items9)
    items9 <- science_enrichment_items9[science_enrichment_items9 %in% names(hs)]
    if (length(items9) >= 8) {
      add <- setdiff(items9, names(d))
      if (length(add) > 0) d <- merge(d, hs[, c("LSAYID", add)], by = "LSAYID", all.x = TRUE, sort = FALSE)
      m9 <- rowMeans(d[, items9, drop = FALSE], na.rm = TRUE)   # mean of available recoded items
      z9 <- standardize(m9); z9[is.na(z9)] <- 0                  # standardize + mean-impute (matches z_imp)
      d$hobby_activity_science_enrichment_score_z_imp <- z9      # OVERWRITE -> 9-item is primary
      message(sprintf("[helpers] science enrichment = %d-item ST146 composite (incl. Q09) is PRIMARY; 8-item retained as ..._8_... .", length(items9)))
    } else {
      warning("[helpers] Fewer than 8 ST146 items found in hobby scores; keeping original 8-item science enrichment.")
    }
  } else if (isTRUE(SCIENCE_ENRICHMENT_INCLUDE_Q09)) {
    warning("[helpers] SCIENCE_ENRICHMENT_INCLUDE_Q09 is TRUE but hobby scores not available; primary composite remains 8-item.")
  }
  d
}

## ---- predictor sets (identical to stage 15) ------------------------------

core_predictors <- c(
  "gender",
  "escs_z",
  "school_geolocation",
  "parent_stem_status",
  "parent_health_status"
)
school_predictors <- c(core_predictors, "school_sector_model")
activity_predictors <- c(
  "hobby_activity_science_enrichment_score_z_imp",
  "hobby_activity_reading_study_enrichment_score_z_imp",
  "hobby_activity_cluster01_score_z_imp",
  "game_one_player_freq_z_imp",
  "game_collab_online_freq_z_imp",
  "game_online_social_freq_z_imp",
  "sport_physical_activity_z_imp",
  "arts_music_instruction_z_imp",
  "tv_video_activity_z_imp",
  "hobby_activity_observed_prop_z",
  "game_observed_count_z"
)
model_c_predictors <- c(school_predictors, activity_predictors)

get_replicate_weight_vars <- function(data, n = 80, require_all = TRUE) {
  rep_vars <- paste0("W_FSTURWT", 1:n, "_scaled")
  rep_vars <- rep_vars[rep_vars %in% names(data)]
  if (require_all && length(rep_vars) != n) {
    stop("Expected ", n, " scaled BRR-Fay replicate weights, found ", length(rep_vars),
         ". Confirm stage 05 produced W_FSTURWT1_scaled .. W_FSTURWT", n, "_scaled.")
  }
  rep_vars
}

## ---- weighted GLM + BRR-Fay (generalized from stage 15) ------------------

fit_weighted_glm <- function(formula, data, weight_var) {
  data$model_weight <- clean_weight(data[[weight_var]])
  stats::glm(formula, data = data, family = stats::quasibinomial(), weights = model_weight)
}

## BRR-Fay coefficient table for an arbitrary weighted logistic model.
## Generalized so it accepts an outcome_label and an optional subset_index.
coef_with_brr <- function(data, outcome, predictors, weight_var, replicate_weight_vars,
                          model_id, model_label, outcome_label = "Non-STEM aspiration to linked SIE pathway",
                          outcome_role = "transition", subset_index = NULL, fay = 0.5) {
  if (!is.null(subset_index)) {
    data <- data[subset_index, , drop = FALSE]
  }
  formula <- make_formula(outcome, predictors)
  d <- complete_model_data(data, formula, extra_vars = c(weight_var, replicate_weight_vars))
  d[[outcome]] <- as_binary(d[[outcome]])
  d <- d[!is.na(d[[outcome]]), , drop = FALSE]

  full_fit <- fit_weighted_glm(formula, d, weight_var)
  full_coef <- stats::coef(full_fit)
  rep_matrix <- matrix(NA_real_, nrow = length(full_coef), ncol = length(replicate_weight_vars),
                       dimnames = list(names(full_coef), replicate_weight_vars))
  for (i in seq_along(replicate_weight_vars)) {
    rep_fit <- tryCatch(fit_weighted_glm(formula, d, replicate_weight_vars[[i]]), error = function(e) NULL)
    if (is.null(rep_fit)) next
    rep_coef <- stats::coef(rep_fit)
    common <- intersect(names(full_coef), names(rep_coef))
    rep_matrix[common, i] <- rep_coef[common]
  }

  valid_counts <- rowSums(!is.na(rep_matrix))
  sampling_var <- rowSums((rep_matrix - full_coef)^2, na.rm = TRUE) / (valid_counts * (1 - fay)^2)
  sampling_var[valid_counts == 0] <- NA_real_
  se <- sqrt(sampling_var)
  z <- full_coef / se
  p_value <- 2 * stats::pnorm(-abs(z))
  out <- data.frame(
    model_step = model_id,
    model_label = model_label,
    outcome = outcome,
    outcome_label = outcome_label,
    outcome_role = outcome_role,
    inference = "BRR-Fay replicate weights",
    weight = weight_var,
    fay = fay,
    replicate_weights = valid_counts,
    term = names(full_coef),
    term_label = label_term(names(full_coef)),
    estimate = as.numeric(full_coef),
    std_error = as.numeric(se),
    statistic = as.numeric(z),
    p_value = as.numeric(p_value),
    n_model = nrow(d),
    events = sum(d[[outcome]] == 1, na.rm = TRUE),
    non_events = sum(d[[outcome]] == 0, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
  out$conf_low <- out$estimate - 1.96 * out$std_error
  out$conf_high <- out$estimate + 1.96 * out$std_error
  out$odds_ratio <- exp(out$estimate)
  out$or_conf_low <- exp(out$conf_low)
  out$or_conf_high <- exp(out$conf_high)
  out$effect_ci <- paste0(fmt_num(out$odds_ratio), " [", fmt_num(out$or_conf_low), ", ", fmt_num(out$or_conf_high), "]")
  rownames(out) <- NULL
  out
}

## ---- generic predicted-probability contrasts with BRR-Fay ----------------
## scenarios_df: predictor_id, predictor_label, variable, scenario, value, value_type
## contrasts_df: predictor_id, contrast_label, reference_scenario, comparison_scenario

set_scenario_value <- function(data, variable, value) {
  scenario <- data
  if (is.factor(scenario[[variable]])) {
    scenario[[variable]] <- factor(value, levels = levels(scenario[[variable]]))
  } else {
    scenario[[variable]] <- as.numeric(value)
  }
  scenario
}

scenario_probability <- function(fit, data, scenario, weight_var) {
  scenario_value <- if (scenario$value_type == "numeric") as.numeric(scenario$value) else scenario$value
  scenario_data <- set_scenario_value(data, scenario$variable, scenario_value)
  predicted <- stats::predict(fit, newdata = scenario_data, type = "response")
  stats::weighted.mean(predicted, clean_weight(scenario_data[[weight_var]]), na.rm = TRUE)
}

probability_contrasts_with_brr <- function(data, outcome, predictors, weight_var, replicate_weight_vars,
                                           scenarios_df, contrasts_df, model_id, model_label,
                                           outcome_label = "Non-STEM aspiration to linked SIE pathway",
                                           subset_index = NULL, fay = 0.5) {
  if (!is.null(subset_index)) {
    data <- data[subset_index, , drop = FALSE]
  }
  formula <- make_formula(outcome, predictors)
  d <- complete_model_data(data, formula, extra_vars = c(weight_var, replicate_weight_vars))
  d[[outcome]] <- as_binary(d[[outcome]])
  d <- d[!is.na(d[[outcome]]), , drop = FALSE]
  full_fit <- fit_weighted_glm(formula, d, weight_var)

  scenario_probs <- function(fit, wv) {
    probs <- data.frame()
    for (i in seq_len(nrow(scenarios_df))) {
      s <- scenarios_df[i, , drop = FALSE]
      probs <- rbind(probs, data.frame(
        predictor_id = s$predictor_id,
        predictor_label = s$predictor_label,
        scenario = s$scenario,
        probability = scenario_probability(fit, d, s, wv),
        stringsAsFactors = FALSE
      ))
    }
    probs
  }

  full_probs <- scenario_probs(full_fit, weight_var)
  full_contrasts <- data.frame()
  for (i in seq_len(nrow(contrasts_df))) {
    def <- contrasts_df[i, , drop = FALSE]
    ref <- full_probs[full_probs$predictor_id == def$predictor_id & full_probs$scenario == def$reference_scenario, , drop = FALSE]
    cmp <- full_probs[full_probs$predictor_id == def$predictor_id & full_probs$scenario == def$comparison_scenario, , drop = FALSE]
    full_contrasts <- rbind(full_contrasts, data.frame(
      predictor_id = def$predictor_id,
      predictor_label = cmp$predictor_label,
      contrast_label = def$contrast_label,
      reference_scenario = def$reference_scenario,
      reference_probability = ref$probability,
      comparison_scenario = def$comparison_scenario,
      comparison_probability = cmp$probability,
      difference_probability = cmp$probability - ref$probability,
      stringsAsFactors = FALSE
    ))
  }

  rep_diffs <- matrix(NA_real_, nrow = nrow(full_contrasts), ncol = length(replicate_weight_vars))
  for (j in seq_along(replicate_weight_vars)) {
    rep_fit <- tryCatch(fit_weighted_glm(formula, d, replicate_weight_vars[[j]]), error = function(e) NULL)
    if (is.null(rep_fit)) next
    rep_probs <- scenario_probs(rep_fit, replicate_weight_vars[[j]])
    for (i in seq_len(nrow(contrasts_df))) {
      def <- contrasts_df[i, , drop = FALSE]
      ref <- rep_probs[rep_probs$predictor_id == def$predictor_id & rep_probs$scenario == def$reference_scenario, "probability"]
      cmp <- rep_probs[rep_probs$predictor_id == def$predictor_id & rep_probs$scenario == def$comparison_scenario, "probability"]
      rep_diffs[i, j] <- cmp - ref
    }
  }

  valid_counts <- rowSums(!is.na(rep_diffs))
  sampling_var <- rowSums((rep_diffs - full_contrasts$difference_probability)^2, na.rm = TRUE) / (valid_counts * (1 - fay)^2)
  sampling_var[valid_counts == 0] <- NA_real_
  full_contrasts$model_step <- model_id
  full_contrasts$model_label <- model_label
  full_contrasts$outcome <- outcome
  full_contrasts$outcome_label <- outcome_label
  full_contrasts$inference <- "BRR-Fay replicate weights"
  full_contrasts$replicate_weights <- valid_counts
  full_contrasts$std_error <- sqrt(sampling_var)
  full_contrasts$conf_low <- full_contrasts$difference_probability - 1.96 * full_contrasts$std_error
  full_contrasts$conf_high <- full_contrasts$difference_probability + 1.96 * full_contrasts$std_error
  full_contrasts$reference_percent <- fmt_pct(full_contrasts$reference_probability)
  full_contrasts$comparison_percent <- fmt_pct(full_contrasts$comparison_probability)
  full_contrasts$difference_pp <- fmt_pp(full_contrasts$difference_probability)
  full_contrasts$difference_ci_pp <- paste0(fmt_pp(full_contrasts$conf_low), " to ", fmt_pp(full_contrasts$conf_high))
  full_contrasts$n_model <- nrow(d)
  full_contrasts$events <- sum(d[[outcome]] == 1, na.rm = TRUE)
  full_contrasts$non_events <- sum(d[[outcome]] == 0, na.rm = TRUE)
  rownames(full_contrasts) <- NULL
  full_contrasts
}

## ---- plausible-value pooling (Rubin's rules; identical to stage 15) -------

combine_pv_coefficients <- function(pv_tables, model_step = "D_PV_BRR",
                                    model_label = "Model D: Model C plus plausible-value PISA achievement with BRR-Fay inference") {
  all_pv <- do.call(rbind, pv_tables)
  rows <- list()
  for (term in unique(all_pv$term)) {
    term_rows <- all_pv[all_pv$term == term, , drop = FALSE]
    m <- nrow(term_rows)
    estimate <- mean(term_rows$estimate, na.rm = TRUE)
    within_var <- mean(term_rows$std_error^2, na.rm = TRUE)
    between_var <- if (m > 1) stats::var(term_rows$estimate, na.rm = TRUE) else 0
    total_var <- within_var + (1 + 1 / m) * between_var
    se <- sqrt(total_var)
    statistic <- estimate / se
    p_value <- 2 * stats::pnorm(-abs(statistic))
    rows[[length(rows) + 1]] <- data.frame(
      model_step = model_step,
      model_label = model_label,
      outcome = term_rows$outcome[[1]],
      outcome_label = term_rows$outcome_label[[1]],
      outcome_role = term_rows$outcome_role[[1]],
      inference = "Plausible values combined with BRR-Fay replicate weights",
      plausible_values = m,
      term = term,
      term_label = term_rows$term_label[[1]],
      estimate = estimate,
      within_variance = within_var,
      between_variance = between_var,
      std_error = se,
      statistic = statistic,
      p_value = p_value,
      n_model_min = min(term_rows$n_model, na.rm = TRUE),
      n_model_max = max(term_rows$n_model, na.rm = TRUE),
      events_min = min(term_rows$events, na.rm = TRUE),
      events_max = max(term_rows$events, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, rows)
  out$conf_low <- out$estimate - 1.96 * out$std_error
  out$conf_high <- out$estimate + 1.96 * out$std_error
  out$odds_ratio <- exp(out$estimate)
  out$or_conf_low <- exp(out$conf_low)
  out$or_conf_high <- exp(out$conf_high)
  out$effect_ci <- paste0(fmt_num(out$odds_ratio), " [", fmt_num(out$or_conf_low), ", ", fmt_num(out$or_conf_high), "]")
  rownames(out) <- NULL
  out
}

## ---- weighted rate with BRR-Fay (for descriptive support tables) ---------

brr_rate <- function(data, measure_id, measure_label, outcome, group_label = "Overall",
                     group_value = "Overall", group_index = NULL, weight_var,
                     replicate_weight_vars, fay = 0.5) {
  if (is.null(group_index)) group_index <- rep(TRUE, nrow(data))
  valid <- group_index & !is.na(data[[outcome]])
  event <- valid & data[[outcome]] == 1
  denom_w <- weighted_total(data[[weight_var]][valid])
  rate <- ifelse(denom_w > 0, weighted_total(data[[weight_var]][event]) / denom_w, NA_real_)
  rep_rates <- rep(NA_real_, length(replicate_weight_vars))
  for (i in seq_along(replicate_weight_vars)) {
    denom_rep <- weighted_total(data[[replicate_weight_vars[[i]]]][valid])
    rep_rates[[i]] <- ifelse(denom_rep > 0, weighted_total(data[[replicate_weight_vars[[i]]]][event]) / denom_rep, NA_real_)
  }
  valid_reps <- sum(!is.na(rep_rates))
  sampling_var <- sum((rep_rates - rate)^2, na.rm = TRUE) / (valid_reps * (1 - fay)^2)
  se <- sqrt(sampling_var)
  data.frame(
    measure_id = measure_id,
    measure_label = measure_label,
    grouping = group_label,
    group = group_value,
    denominator_n = sum(valid, na.rm = TRUE),
    event_n = sum(event, na.rm = TRUE),
    weighted_rate = rate,
    weighted_percent = fmt_pct(rate),
    std_error = se,
    conf_low = rate - 1.96 * se,
    conf_high = rate + 1.96 * se,
    percent_ci = paste0(fmt_pct(rate - 1.96 * se), " to ", fmt_pct(rate + 1.96 * se)),
    replicate_weights = valid_reps,
    stringsAsFactors = FALSE
  )
}

message("[addendum] helpers loaded; outputs -> ", normalizePath(addendum_tables_dir, winslash = "/", mustWork = FALSE))
