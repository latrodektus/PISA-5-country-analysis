## ===========================================================================
## run_all.R -- full reproduction funnel for
## "Gendered digital life tracks the adolescent STEM-aspiration gap but
##  accounts for little of it: evidence from 51 economies and five national
##  panels"
##
## ---------------------------------------------------------------------------
## WHAT THIS RUNS, IN ORDER  (see README.md for the script -> claim map)
## ---------------------------------------------------------------------------
## STAGE 1  PHASE 1 -- PISA 2022, 80 economies                  [R/phase1]
##          00  setup (paths, packages, helpers)
##          00b gendered Fay-BRR estimators + ISCO occupation classifier
##          01  download + read all economies      (skipped if data are local)
##          02  ICT missingness audit + full-ICT flag
##          03  country comparison table
##          04  flat working dataset -> data/pisa2022_all.rds
##          05  descriptive figures
##          06  country shortlists
##          07  gendered STEM aspirations by economy
##          08  digital-technology use by gender
##          09  gender-equality paradox
##          10  Stoet-Geary relative-strength paradox
##          11  technology gap vs aspiration gap
##          12  development / region moderation
##          13  pre-specified robustness battery (FDR, Spearman, partials,
##              leave-one-out, log-OR gap metric)
##          15  country covariates YEAR-MATCHED to 2022 (World Bank WDI via
##              API + WEF GGGI 2022 Table 1.1). RUNS BEFORE 14, which consumes
##              inputs/country_covariates_2022.csv as its moderators.
##          14  ONE INSTRUMENT, 51 ECONOMIES: individual-level models fitted
##              separately in every economy that ran the optional ICT
##              questionnaire, random-effects meta, g-computation gap
##              decomposition, and meta-regression on gaming culture
##          16  achievement sensitivity for the 51-economy set (plausible
##              values pooled by Rubin's rules). Needs 14's ind52_meta.csv.
##          17  the four 51-economy figures, built from aggregate CSVs only
##
## STAGE 2  FIVE COUNTRY CASES, each under its producer-recommended design
##          australia  LSAY: BRR-Fay; narrow-ISCO recode -> harmonised model -> FDR
##          uk         MCS: svyglm; + time-use diary robustness + diary selection
##          germany    NEPS: svyglm
##          usa        HSLS:09: BRR
##          korea      KELS: school-clustered; free-text occupation classifier
##
## STAGE 3  POOLED SYNTHESIS                                    [R/pooled]
##          00        setup
##          10-14     harmonised low-SES models, one per country
##          20        k = 5 two-stage pooling
##          30        full-sample harmonised models + fixed/random meta with
##                    Q / I2 / tau for every term
##          31        RE-POOLING FOR SMALL k: REML tau-squared, Hartung-Knapp
##                    intervals, prediction intervals, Q-profile bounds on
##                    tau2 and I2, leave-one-country-out influence, and the
##                    reported bounds on the gaming x sex interaction
##          40        GAP DECOMPOSITION by g-computation on the probability
##                    scale: how much of each country's sex gap closes when
##                    girls are given boys' digital-use distributions
##          41        REQUIRED-SLOPE calculation: how strong gaming's slope
##                    among girls would have to be for closing the exposure
##                    gap to close 25% or 50% of the aspiration gap
##
## STAGE 4  MANUSCRIPT FIGURES                                  [R/figures]
##          90        built from the collected aggregate CSVs, so this stage
##                    runs anywhere the repository exists, microdata or not
##
## ---------------------------------------------------------------------------
## HOW PATHS WORK -- edit ONE line
## ---------------------------------------------------------------------------
##   PROJECT_ROOT = the directory holding the data folders: PISA-R/, MCS/,
##   NEPS/, USA/, KELS/, lsay_data/, pooled_stem_levers/.
##   Each stage runs with its working directory set to the matching data folder
##   so that pipeline's relative raw_data/ and processed_data/ paths resolve.
##   The scripts sourced are THIS REPOSITORY'S copies (R/<stage>/), so the
##   deposited code is exactly the code that runs.
##
## OUTPUTS: after each stage the aggregate tables, reports and figures are
##   COLLECTED into <repo>/outputs/<stage>/ -- model estimates only, never
##   microdata -- plus outputs/run_log.md (order, timing, per-script status,
##   an expected-output audit, and sessionInfo).
##
## RUNTIME: Stage 1 dominates (EdSurvey over 80 economies; script 14 fits
##   models in 51 economies with 80 replicate weights each). Expect several
##   hours end to end on a first run, far less when PISA data are already local.
## ===========================================================================

## ---- 1. EDIT THIS LINE ----------------------------------------------------
PROJECT_ROOT <- "/Users/michaelkasumovic/unsw_stuff/lsay-paper writing"

## Which stages to EXECUTE. The default is everything, in dependency order, so
## that one call reproduces the whole paper and outputs/run_log.md is a single
## coherent record of it.
##
## To re-run only part of the analysis, drop stages from this vector and leave
## COLLECT_STAGES alone: anything omitted here is still collected into the
## repository from wherever it was last produced. Phase 1 in particular can be
## run on its own from PISA-R/run_all.R, which sources the identical scripts in
## the identical order.
RUN_STAGES <- c("phase1", "australia", "uk", "germany", "usa", "korea", "pooled")

## Which stages' aggregate outputs to copy into this repository. Collection is
## just idempotent file copying, so it is deliberately independent of what was
## executed: a stage run elsewhere still needs collecting, and re-collecting a
## stage costs nothing. Leave this alone unless you know you want a subset.
COLLECT_STAGES <- c("phase1", "australia", "uk", "germany", "usa", "korea", "pooled")

## PISA download guard: step 01 downloads PISA 2022 (large) ONLY if the local
## PISA data folder is absent or empty. Set TRUE to force a re-pull.
FORCE_PISA_DOWNLOAD <- FALSE

## Preflight only: check the environment and stop before running anything.
DRY_RUN <- FALSE

## ---- 2. no edits below ----------------------------------------------------
REPO_ROOT <- normalizePath(if (nzchar(Sys.getenv("PISA_REPO_ROOT"))) {
  Sys.getenv("PISA_REPO_ROOT")
} else ".", mustWork = FALSE)
stopifnot(dir.exists(PROJECT_ROOT))

## Each data folder's own 00_setup.R reassigns the GLOBAL PROJECT_ROOT to its
## getwd() (correct for that stage's PISA_DATA_DIR and OUT_DIR). So the
## orchestrator must not rely on PROJECT_ROOT surviving a stage. Keep a copy.
RUN_ROOT <- PROJECT_ROOT

## stage = (data folder to run in, repo script dir = stage name, scripts in order)
stages <- list(
  list(name = "phase1",    dir = "PISA-R",             scripts = c(
    "00_setup.R", "00b_phase1b_helpers.R", "01_download_load.R",
    "02_ict_coverage_audit.R", "03_country_summary_table.R",
    "04_extract_working_dataset.R", "05_visualisations.R",
    "06_country_selection.R", "07_stem_aspirations.R",
    "08_technology_by_gender.R", "09_gender_equality_paradox.R",
    "10_relative_science_strength.R", "11_tech_aspiration_link.R",
    "12_moderation_development_region.R", "13_phase1_robustness.R",
    "15_country_covariates_2022.R",        # BEFORE 14: builds its moderators
    "14_individual_level_ict_models.R",    # one instrument, 51 economies
    "16_ind52_achievement_sensitivity.R",  # needs 14's ind52_meta.csv
    "17_ind52_figures.R")),                # aggregate CSVs only
  list(name = "australia", dir = "lsay_data",          scripts = c(
    "52_stem_aspiration_iso_recode.R", "51_phase2_tech_type_aspiration.R",
    "53_phase2_fdr.R")),
  list(name = "uk",        dir = "MCS",                scripts = c(
    "00_setup.R", "01_ingest_inventory.R", "02_extract_mcs.R",
    "03_models_mcs.R", "04_diary_selection.R")),
  list(name = "germany",   dir = "NEPS",               scripts = c(
    "00_setup.R", "01_ingest_inventory.R", "02_extract_neps.R", "03_models_neps.R")),
  list(name = "usa",       dir = "USA",                scripts = c(
    "00_setup.R", "01_ingest_inventory.R", "02_extract_usa.R", "03_models_usa.R")),
  list(name = "korea",     dir = "KELS",               scripts = c(
    "00_setup.R", "02_extract_kels.R", "03_models_kels.R")),
  list(name = "pooled",    dir = "pooled_stem_levers", scripts = c(
    "00_setup.R", "10_australia.R", "11_uk.R", "12_germany.R", "13_usa.R",
    "14_korea.R", "20_pool.R", "30_fullsample_models_and_re_meta.R",
    "31_meta_reml_hk_influence.R",    # REML / Hartung-Knapp / PI / leave-one-out
    "40_gap_decomposition.R",         # g-computation gap decomposition
    "41_required_slope_for_lever.R")) # magnitude test of the lever claim
)

## Where each stage's aggregate outputs live inside its data folder.
.out_src <- list(phase1 = "PISA-R/outputs",
                 australia = "lsay_data/publication_addendum_claude_opus48/outputs",
                 uk = "MCS/outputs", germany = "NEPS/outputs", usa = "USA/outputs",
                 korea = "KELS/outputs", pooled = "pooled_stem_levers/outputs")

## Key deliverables per stage. Absence after a run means something failed
## quietly, so the log ends with an explicit present/MISSING audit.
.expect <- list(
  phase1 = c("tables/stem_aspirations_by_gender.csv",
             "tables/tech_aspiration_gap_linked.csv",
             "tables/tech_aspiration_gap_robustness.csv",
             "tables/ind52_country_coefs.csv", "tables/ind52_meta.csv",
             "tables/ind52_decomposition.csv", "tables/ind52_metaregression.csv",
             "tables/ind52_achievement_meta.csv",
             "tables/ind52_achievement_comparison.csv",
             "figures/ind52/figA_caterpillar_51_economies.png",
             "figures/ind52/figB_metaregression_gaming_culture.png",
             "figures/ind52/figC_gap_decomposition_51.png",
             "figures/ind52/figD_achievement_sensitivity.png"),
  pooled = c("tables/pooled_twostage_meta_main.csv",
             "tables/meta_fullsample_main_fe_re.csv",
             "tables/meta_reml_hk_fullsample_main.csv",
             "tables/meta_reml_hk_fullsample_int.csv",
             "tables/meta_reml_hk_lowses_main.csv",
             "tables/meta_reml_hk_lowses_int.csv",
             "tables/meta_leave_one_out.csv", "tables/meta_interaction_bounds.csv",
             "tables/decomp_exposure_by_sex.csv", "tables/decomp_gap_by_country.csv",
             "tables/decomp_marginal_probabilities.csv",
             "tables/decomp_gap_percentages.csv", "tables/decomp_gap_meta.csv",
             "tables/required_slope_for_lever.csv")
)

## Stage 4 writes these directly into the repository (no collection step).
.expect_fig <- c("figures/manuscript/fig1_population_signal.png",
                 "figures/manuscript/fig2_five_societies_one_spine.png",
                 "figures/manuscript/fig3_gradient.png",
                 "figures/manuscript/fig4_synthesis_taxonomy.png")

## ---- 3. PREFLIGHT ---------------------------------------------------------
## One long run should not die two hours in on a missing package or a data
## folder that was never mounted. Check everything first, report, then run.
.pf <- character(0)
.pf_fail <- FALSE
.need_pkgs <- c("EdSurvey", "survey", "dplyr", "readr", "tidyr", "ggplot2",
                "haven", "purrr", "stringr")
.opt_pkgs  <- c("WDI", "countrycode", "patchwork")
for (.p in .need_pkgs) if (!requireNamespace(.p, quietly = TRUE)) {
  .pf <- c(.pf, sprintf("- REQUIRED package missing: %s", .p)); .pf_fail <- TRUE
}
for (.p in .opt_pkgs) if (!requireNamespace(.p, quietly = TRUE))
  .pf <- c(.pf, sprintf("- optional package missing: %s (15 needs WDI and countrycode; 17 uses patchwork for a two-panel figure)", .p))
for (.s in stages) {
  if (!(.s$name %in% RUN_STAGES)) next
  .d <- file.path(RUN_ROOT, .s$dir)
  if (!dir.exists(.d)) {
    .pf <- c(.pf, sprintf("- stage %s: data folder absent (%s)", .s$name, .d)); next
  }
  .pf <- c(.pf, sprintf("- stage %s: will run %d script(s)", .s$name, length(.s$scripts)))
  for (.sc in .s$scripts) {
    .p2 <- file.path(REPO_ROOT, "R", .s$name, .sc)
    if (!file.exists(.p2)) {
      .pf <- c(.pf, sprintf("- stage %s: repo script missing (%s)", .s$name, .p2))
      .pf_fail <- TRUE
    }
  }
}
## Script 15 writes an EMPTY GGGI template on first run and cannot fill it (the
## WEF scores are published only as a PDF table). If the filled file is absent
## the meta-regression moderators go missing rather than wrong, which is easy
## to overlook, so report the fill state up front.
.gggi <- file.path(RUN_ROOT, "PISA-R", "inputs", "gggi_2022_template.csv")
if ("phase1" %in% RUN_STAGES) {
  if (!file.exists(.gggi)) {
    .pf <- c(.pf, "- GGGI 2022 template not found: script 15 will write a blank one. Fill gggi_2022 from WEF Table 1.1, then re-run 15 and 14 for the meta-regression.")
  } else {
    .g <- utils::read.csv(.gggi, stringsAsFactors = FALSE)
    .pf <- c(.pf, sprintf("- GGGI 2022 template: %d of %d economies filled",
                          sum(is.finite(suppressWarnings(as.numeric(.g$gggi_2022)))),
                          nrow(.g)))
  }
}
message("\n########## PREFLIGHT ##########")
message(if (length(.pf)) paste(.pf, collapse = "\n") else "- all checks passed")
if (.pf_fail) stop("Preflight failed. Fix the REQUIRED items above, then re-run.")
if (isTRUE(DRY_RUN)) message("\nDRY_RUN is TRUE. Stopping before any analysis.")

## ---- 4. RUN ---------------------------------------------------------------
## IMPORTANT: stage scripts are sourced into the GLOBAL environment (phase1
## shares objects across its own scripts), and some data scripts legitimately
## assign plain names like `st`, `s` or `wd`. So ALL orchestrator control state
## uses leading-dot names, which stage code never touches. Otherwise a sourced
## script could clobber a loop variable and corrupt the run.
.collect <- function(name) {
  src <- file.path(.root, .out_src[[name]])
  for (sub in c("tables", "reports", "figures")) {
    sdir <- file.path(src, sub); if (!dir.exists(sdir)) next
    ## RECURSIVE: script 17 writes into figures/ind52/, so a flat copy would
    ## silently leave the 51-economy figures behind.
    fs <- list.files(sdir, pattern = "\\.(csv|md|png|pdf)$",
                     full.names = TRUE, recursive = TRUE)
    if (!length(fs)) next
    rel <- substring(fs, nchar(sdir) + 2)          # path relative to sdir
    ## Australia: collect only the harmonised-case (p2_*) outputs. The rest of
    ## the addendum belongs to the companion LSAY pipeline paper.
    if (name == "australia") {
      keep <- grepl("p2_|51_|53_", basename(fs)); fs <- fs[keep]; rel <- rel[keep]
    }
    ## DATA PROTECTION: never collect anything that could contain unit records.
    ## Only aggregate model outputs (coefficients, rates, correlations, metas)
    ## may enter the repository; previews, frames and extracts are excluded by
    ## name. This is a licence condition, not a tidiness preference.
    keep <- !grepl("preview|extract|harmonis|_analysis|frame|linked_raw|unit",
                   basename(fs), ignore.case = TRUE)
    fs <- fs[keep]; rel <- rel[keep]
    if (!length(fs)) next
    for (i in seq_along(fs)) {
      target <- file.path(.repo, "outputs", name, sub, rel[i])
      dir.create(dirname(target), showWarnings = FALSE, recursive = TRUE)
      file.copy(fs[i], target, overwrite = TRUE)
    }
  }
}

.root <- RUN_ROOT; .repo <- REPO_ROOT
.stages <- stages; .run_stages <- RUN_STAGES; .force_dl <- FORCE_PISA_DOWNLOAD
.log <- c("# pisa-analyses run log", "",
          paste0("Started: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")), "",
          "## Preflight", "", .pf, "", "## Scripts", "")
.t_all <- Sys.time(); .old_wd <- getwd()
if (!isTRUE(DRY_RUN)) for (.stage in .stages) {
  if (!(.stage$name %in% .run_stages)) {
    .log <- c(.log, sprintf("- %s: SKIPPED (not in RUN_STAGES)", .stage$name)); next
  }
  .wd <- file.path(.root, .stage$dir)
  if (!dir.exists(.wd)) {
    .log <- c(.log, sprintf("- %s: SKIPPED (missing %s)", .stage$name, .wd)); next
  }
  message("\n########## STAGE: ", .stage$name, " (", .stage$dir, ") ##########")
  setwd(.wd)
  for (.script in .stage$scripts) {
    .sp <- file.path(.repo, "R", .stage$name, .script)
    if (!file.exists(.sp)) {
      .log <- c(.log, sprintf("- %s/%s: MISSING SCRIPT", .stage$name, .script)); next
    }
    ## Never re-download PISA when the data are already local.
    if (.script == "01_download_load.R" && !isTRUE(.force_dl) &&
        dir.exists("pisa_data") && length(list.files("pisa_data", recursive = TRUE)) > 0) {
      .log <- c(.log, sprintf("- %s/%s: SKIPPED (pisa_data/ already populated; set FORCE_PISA_DOWNLOAD <- TRUE to re-pull)",
                              .stage$name, .script))
      next
    }
    message("\n===== ", .stage$name, "/", .script, " =====")
    .t0 <- Sys.time()
    .ok <- tryCatch({ source(.sp); TRUE },
                    error = function(e) {
                      message("!! FAILED: ", .script, " -- ", conditionMessage(e)); FALSE })
    .log <- c(.log, sprintf("- %s/%s: %s (%.1f min)", .stage$name, .script,
                            if (.ok) "OK" else "FAILED",
                            as.numeric(difftime(Sys.time(), .t0, units = "mins"))))
  }
  setwd(.old_wd)
}
setwd(.old_wd)

## Collect AFTER execution, over COLLECT_STAGES rather than RUN_STAGES, so a
## stage run from its own folder (e.g. phase 1 via PISA-R/run_all.R) still
## reaches the repository.
if (!isTRUE(DRY_RUN)) for (.nm in COLLECT_STAGES) {
  .src <- file.path(.root, .out_src[[.nm]])
  if (!dir.exists(.src)) {
    .log <- c(.log, sprintf("- collect %s: SKIPPED (no %s)", .nm, .src)); next
  }
  .n0 <- length(list.files(file.path(.repo, "outputs", .nm), recursive = TRUE))
  .collect(.nm)
  .n1 <- length(list.files(file.path(.repo, "outputs", .nm), recursive = TRUE))
  .log <- c(.log, sprintf("- collect %s: %d file(s) in outputs/%s%s", .nm, .n1, .nm,
                          if (.n1 > .n0) sprintf(" (+%d new)", .n1 - .n0) else ""))
  message(sprintf("collected %s -> outputs/%s (%d files)", .nm, .nm, .n1))
}

## ---- 5. Stage 4: manuscript figures (repo-relative; aggregate CSVs only) ---
if (!isTRUE(DRY_RUN)) {
  Sys.setenv(PISA_REPO_ROOT = .repo)
  .t0 <- Sys.time()
  .ok <- tryCatch({ source(file.path(.repo, "R", "figures", "90_manuscript_figures.R")); TRUE },
                  error = function(e) {
                    message("!! FAILED: figures -- ", conditionMessage(e)); FALSE })
  .log <- c(.log, sprintf("- figures/90_manuscript_figures.R: %s (%.1f min)",
                          if (.ok) "OK" else "FAILED",
                          as.numeric(difftime(Sys.time(), .t0, units = "mins"))))
}

## ---- 6. Expected-output audit ---------------------------------------------
## A script that fails inside a tryCatch still leaves the run looking green.
## This states plainly which deliverables actually exist afterwards.
.log <- c(.log, "", "## Expected outputs", "")
for (.nm in names(.expect)) {
  if (!(.nm %in% COLLECT_STAGES)) next
  for (.rel in .expect[[.nm]]) {
    .f <- file.path(.repo, "outputs", .nm, .rel)
    .log <- c(.log, sprintf("- %s/%s: %s", .nm, .rel,
                            if (file.exists(.f)) "present" else "** MISSING **"))
  }
}
for (.rel in .expect_fig) {
  .f <- file.path(.repo, "outputs", .rel)
  .log <- c(.log, sprintf("- %s: %s", .rel,
                          if (file.exists(.f)) "present" else "** MISSING **"))
}

## ---- 7. Reviewer walkthrough ----------------------------------------------
## analysis.qmd reads ONLY the collected aggregate CSVs, so it must be rendered
## AFTER collection or it will document the previous run. Rendering it here
## removes the chance of committing an analysis.html that disagrees with
## outputs/. Skipped without failing if Quarto is not installed.
if (!isTRUE(DRY_RUN)) {
  .qbin <- Sys.which("quarto")
  if (nzchar(.qbin)) {
    .t0 <- Sys.time()
    .old2 <- getwd()
    .ok <- tryCatch({
      setwd(.repo)
      .out <- system2(.qbin, c("render", "analysis.qmd"), stdout = TRUE, stderr = TRUE)
      identical(attr(.out, "status"), NULL)
    }, error = function(e) {
      message("!! FAILED: quarto render -- ", conditionMessage(e)); FALSE })
    setwd(.old2)
    .log <- c(.log, sprintf("- analysis.qmd: %s (%.1f min)",
                            if (.ok) "rendered" else "FAILED",
                            as.numeric(difftime(Sys.time(), .t0, units = "mins"))))
  } else {
    .log <- c(.log, "- analysis.qmd: SKIPPED (quarto not found on PATH; run `quarto render analysis.qmd` by hand)")
    message("\nNOTE: quarto not found. Render the walkthrough manually:\n  quarto render analysis.qmd")
  }
}

.log <- c(.log, "",
          sprintf("Total: %.1f min", as.numeric(difftime(Sys.time(), .t_all, units = "mins"))),
          "", "## Session info", "", "```",
          utils::capture.output(utils::sessionInfo()), "```")
dir.create(file.path(.repo, "outputs"), showWarnings = FALSE)
writeLines(.log, file.path(.repo, "outputs", "run_log.md"), useBytes = TRUE)
message("\nRun complete. Log: outputs/run_log.md")
message("Read the 'Expected outputs' section of that log before drafting.")
