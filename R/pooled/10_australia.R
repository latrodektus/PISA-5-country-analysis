## ---------------------------------------------------------------------------
## 10_australia.R  --  LSAY subgroup model (design-correct BRR-Fay) + extract
## Outcome: narrow STEM aspiration (stem_aspiration_iso, from LSAY script 52).
## Lever:   gaming (z) with full gaming x gender interaction; social media (z).
## Subgroup: low SES (pooled axis) + LSAY-only refinement (low SES & no STEM family,
##           adding the science-enrichment lever).
## ---------------------------------------------------------------------------

source(file.path("R", "00_setup.R"))

rds <- function(f) { p <- file.path(LSAY_PROC, f); if (!file.exists(p)) stop("missing ", p); readRDS(p) }
foc  <- rds("lsay_y15_focused_equity_story_dataset.rds")
des0 <- rds("lsay_y15_pisa_design_variables.rds")          # W_FSTUWT + W_FSTURWT1..80
iso  <- rds("lsay_y15_stem_aspiration_iso.rds")            # LSAYID + stem_aspiration_iso
odl  <- rds("lsay_y15_other_digital_leisure_dataset.rds")  # social-communication index

pick <- function(cands, d) { h <- cands[cands %in% names(d)]; if (length(h)) h[1] else NA_character_ }
g_col <- pick(c("gaming_frequency_mean_z_imp","game_one_player_freq_z_imp"), foc)
s_col <- pick(c("other_digital_social_communication_index_z_imp"), odl)
e_col <- pick(c("escs_z"), foc)
sci   <- pick(c("hobby_activity_science_enrichment_score_z_imp"), foc)
stopifnot(!is.na(g_col), !is.na(e_col))

## ---- merge what we need by LSAYID ------------------------------------------
rep_vars <- paste0("W_FSTURWT", 1:80)
keep_des <- c("LSAYID", intersect(rep_vars, names(des0)))  # W_FSTUWT already in foc
d <- merge(foc, des0[keep_des], by = "LSAYID", all.x = TRUE, sort = FALSE)
d <- merge(d, iso[, c("LSAYID","stem_aspiration_iso")], by = "LSAYID", all.x = TRUE, sort = FALSE)
if (!is.na(s_col)) d <- merge(d, odl[, c("LSAYID", s_col)], by = "LSAYID", all.x = TRUE, sort = FALSE)
if ("sample_group" %in% names(d)) d <- d[!is.na(d$sample_group) & d$sample_group == "PISA", ]

## ---- harmonised constructs --------------------------------------------------
d$gender   <- stats::relevel(factor(as.character(d$gender)), ref = "Female")
d$gaming_z <- num(d[[g_col]])
d$social_z <- if (!is.na(s_col)) num(d[[s_col]]) else NA_real_
d$sci_z    <- if (!is.na(sci)) num(d[[sci]]) else NA_real_
d$stem_aspiration <- num(d$stem_aspiration_iso)
d$low_ses  <- low_flag(d[[e_col]])
d$no_stem_family <- ifelse(is.na(d$parent_any_stem_isco), NA_integer_, as.integer(d$parent_any_stem_isco == 0))

## ---- design (BRR-Fay via replicate weights) --------------------------------
have_rep <- intersect(rep_vars, names(d))
des <- svrepdesign(data = d, weights = ~W_FSTUWT, repweights = d[, have_rep],
                   type = "Fay", rho = 0.5, mse = TRUE, combined.weights = TRUE)
## NOTE: W_FSTURWT1-80 are PISA/LSAY FULL final replicate weights (each is a
## complete weight, mean ~= the mean of W_FSTUWT), so combined.weights MUST be
## TRUE. Declaring FALSE makes survey multiply them by the sampling weight,
## which effectively weights each replicate by the SQUARE of the base weight
## and corrupts every Australian standard error. survey warns about this
## ("Data look like combined weights").

fit_sub <- function(design, form) tryCatch(
  svyglm(as.formula(form), design = design, family = quasibinomial()), error = function(e) { progress("AU fit failed: %s", conditionMessage(e)); NULL })

## (1) pooled-axis subgroup: low SES, full gaming x gender interaction
f1 <- fit_sub(subset(des, low_ses == 1), "stem_aspiration ~ gaming_z * gender + social_z")
if (!is.null(f1)) write_csv(tidy_svy(f1), file.path(TAB_DIR, "au_lowses_coefs.csv"))

## (1b) main-effects-only (interaction dropped) -- more power for the gaming lever
f1m <- fit_sub(subset(des, low_ses == 1), "stem_aspiration ~ gaming_z + gender + social_z")
if (!is.null(f1m)) write_csv(tidy_svy(f1m), file.path(TAB_DIR, "au_lowses_main_coefs.csv"))

## (2) LSAY-only refinement: low SES & no STEM family, + science enrichment
f2 <- fit_sub(subset(des, low_ses == 1 & no_stem_family == 1),
              "stem_aspiration ~ gaming_z * gender + social_z + sci_z")
if (!is.null(f2)) write_csv(tidy_svy(f2), file.path(TAB_DIR, "au_lowses_nostemfam_coefs.csv"))

## ---- harmonised per-student extract for pooling ----------------------------
ex <- data.frame(country = "Australia", id = d$LSAYID, w = num(d$W_FSTUWT),
                 gender = as.character(d$gender), gaming_z = d$gaming_z, social_z = d$social_z,
                 low_ses = d$low_ses, no_stem_family = d$no_stem_family,
                 stem_aspiration = d$stem_aspiration, stringsAsFactors = FALSE)
saveRDS(ex[, HARMON_COLS], file.path(DATA_DIR, "harmonised_australia.rds"))

n1 <- sum(d$low_ses == 1 & !is.na(d$stem_aspiration), na.rm = TRUE)
n2 <- sum(d$low_ses == 1 & d$no_stem_family == 1 & !is.na(d$stem_aspiration), na.rm = TRUE)
progress("Australia: low-SES n=%d ; low-SES & no-STEM-family n=%d ; gaming=%s social=%s", n1, n2, g_col, ifelse(is.na(s_col),"NA",s_col))
