# pisa-analyses run log

Started: 2026-08-06 18:32:24

## Preflight

- stage phase1: will run 19 script(s)
- stage australia: will run 3 script(s)
- stage uk: will run 5 script(s)
- stage germany: will run 4 script(s)
- stage usa: will run 4 script(s)
- stage korea: will run 3 script(s)
- stage pooled: will run 11 script(s)
- GGGI 2022 template: 73 of 80 economies filled

## Scripts

- phase1/00_setup.R: OK (0.0 min)
- phase1/00b_phase1b_helpers.R: OK (0.0 min)
- phase1/01_download_load.R: SKIPPED (pisa_data/ already populated; set FORCE_PISA_DOWNLOAD <- TRUE to re-pull)
- phase1/02_ict_coverage_audit.R: OK (3.0 min)
- phase1/03_country_summary_table.R: OK (7.3 min)
- phase1/04_extract_working_dataset.R: OK (0.0 min)
- phase1/05_visualisations.R: OK (0.8 min)
- phase1/06_country_selection.R: OK (0.0 min)
- phase1/07_stem_aspirations.R: OK (4.3 min)
- phase1/08_technology_by_gender.R: OK (6.6 min)
- phase1/09_gender_equality_paradox.R: OK (0.0 min)
- phase1/10_relative_science_strength.R: OK (1.6 min)
- phase1/11_tech_aspiration_link.R: OK (0.0 min)
- phase1/12_moderation_development_region.R: OK (0.0 min)
- phase1/13_phase1_robustness.R: OK (0.0 min)
- phase1/15_country_covariates_2022.R: OK (0.1 min)
- phase1/14_individual_level_ict_models.R: OK (8.3 min)
- phase1/16_ind52_achievement_sensitivity.R: OK (9.6 min)
- phase1/17_ind52_figures.R: OK (0.0 min)
- australia/52_stem_aspiration_iso_recode.R: OK (0.3 min)
- australia/51_phase2_tech_type_aspiration.R: OK (1.3 min)
- australia/53_phase2_fdr.R: OK (0.0 min)
- uk/00_setup.R: OK (0.0 min)
- uk/01_ingest_inventory.R: OK (0.7 min)
- uk/02_extract_mcs.R: OK (0.0 min)
- uk/03_models_mcs.R: OK (0.0 min)
- uk/04_diary_selection.R: OK (0.0 min)
- germany/00_setup.R: OK (0.0 min)
- germany/01_ingest_inventory.R: OK (1.8 min)
- germany/02_extract_neps.R: OK (0.0 min)
- germany/03_models_neps.R: OK (0.0 min)
- usa/00_setup.R: OK (0.0 min)
- usa/01_ingest_inventory.R: OK (0.3 min)
- usa/02_extract_usa.R: OK (0.1 min)
- usa/03_models_usa.R: OK (0.6 min)
- korea/00_setup.R: OK (0.0 min)
- korea/02_extract_kels.R: OK (0.0 min)
- korea/03_models_kels.R: OK (0.0 min)
- pooled/00_setup.R: OK (0.0 min)
- pooled/10_australia.R: OK (0.1 min)
- pooled/11_uk.R: OK (0.0 min)
- pooled/12_germany.R: OK (0.0 min)
- pooled/13_usa.R: OK (0.1 min)
- pooled/14_korea.R: OK (0.0 min)
- pooled/20_pool.R: OK (0.0 min)
- pooled/30_fullsample_models_and_re_meta.R: OK (0.5 min)
- pooled/31_meta_reml_hk_influence.R: OK (0.0 min)
- pooled/40_gap_decomposition.R: OK (2.8 min)
- pooled/41_required_slope_for_lever.R: OK (0.1 min)
- collect phase1: 54 file(s) in outputs/phase1 (+21 new)
- collect australia: 8 file(s) in outputs/australia
- collect uk: 12 file(s) in outputs/uk
- collect germany: 7 file(s) in outputs/germany
- collect usa: 7 file(s) in outputs/usa
- collect korea: 6 file(s) in outputs/korea
- collect pooled: 48 file(s) in outputs/pooled (+15 new)
- figures/90_manuscript_figures.R: OK (0.0 min)

## Expected outputs

- phase1/tables/stem_aspirations_by_gender.csv: present
- phase1/tables/tech_aspiration_gap_linked.csv: present
- phase1/tables/tech_aspiration_gap_robustness.csv: present
- phase1/tables/ind52_country_coefs.csv: present
- phase1/tables/ind52_meta.csv: present
- phase1/tables/ind52_decomposition.csv: present
- phase1/tables/ind52_metaregression.csv: present
- phase1/tables/ind52_achievement_meta.csv: present
- phase1/tables/ind52_achievement_comparison.csv: present
- phase1/figures/ind52/figA_caterpillar_51_economies.png: present
- phase1/figures/ind52/figB_metaregression_gaming_culture.png: present
- phase1/figures/ind52/figC_gap_decomposition_51.png: present
- phase1/figures/ind52/figD_achievement_sensitivity.png: present
- pooled/tables/pooled_twostage_meta_main.csv: present
- pooled/tables/meta_fullsample_main_fe_re.csv: present
- pooled/tables/meta_reml_hk_fullsample_main.csv: present
- pooled/tables/meta_reml_hk_fullsample_int.csv: present
- pooled/tables/meta_reml_hk_lowses_main.csv: present
- pooled/tables/meta_reml_hk_lowses_int.csv: present
- pooled/tables/meta_leave_one_out.csv: present
- pooled/tables/meta_interaction_bounds.csv: present
- pooled/tables/decomp_exposure_by_sex.csv: present
- pooled/tables/decomp_gap_by_country.csv: present
- pooled/tables/decomp_marginal_probabilities.csv: present
- pooled/tables/decomp_gap_percentages.csv: present
- pooled/tables/decomp_gap_meta.csv: present
- pooled/tables/required_slope_for_lever.csv: present
- figures/manuscript/fig1_population_signal.png: present
- figures/manuscript/fig2_five_societies_one_spine.png: present
- figures/manuscript/fig3_gradient.png: present
- figures/manuscript/fig4_synthesis_taxonomy.png: present
- analysis.qmd: rendered (0.3 min)

Total: 50.9 min

## Session info

```
R version 4.5.1 (2025-06-13)
Platform: x86_64-apple-darwin20
Running under: macOS Sequoia 15.7.7

Matrix products: default
BLAS:   /System/Library/Frameworks/Accelerate.framework/Versions/A/Frameworks/vecLib.framework/Versions/A/libBLAS.dylib 
LAPACK: /Library/Frameworks/R.framework/Versions/4.5-x86_64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1

locale:
[1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8

time zone: Australia/Sydney
tzcode source: internal

attached base packages:
[1] grid      stats     graphics  grDevices utils     datasets  methods   base     

other attached packages:
 [1] haven_2.5.5     ggrepel_0.9.8   lubridate_1.9.5 forcats_1.0.1   stringr_1.5.2   dplyr_1.1.4     purrr_1.2.0    
 [8] readr_2.1.5     tidyr_1.3.1     tibble_3.3.0    ggplot2_4.0.2   tidyverse_2.0.0 EdSurvey_4.1.0  Dire_3.0.0     
[15] lfactors_1.0.4  car_3.1-5       carData_3.0-6   survey_4.5      survival_3.8-3  Matrix_1.7-3   

loaded via a namespace (and not attached):
 [1] tidyselect_1.2.1    farver_2.1.2        S7_0.2.1            timechange_0.4.0    lifecycle_1.0.4    
 [6] LaF_0.8.6           magrittr_2.0.3      compiler_4.5.1      rlang_1.1.6         tools_4.5.1        
[11] data.table_1.18.2.1 labeling_0.4.3      bit_4.6.0           mnormt_2.1.2        xml2_1.5.2         
[16] RColorBrewer_1.1-3  abind_1.4-8         foreign_0.8-90      wCorr_1.9.8         withr_3.0.2        
[21] numDeriv_2016.8-1.1 NAEPirtparams_1.0.0 xtable_1.8-8        scales_1.4.0        MASS_7.3-65        
[26] cli_3.6.5           crayon_1.5.3        ragg_1.5.1          reformulas_0.4.4    generics_0.1.4     
[31] tzdb_0.5.0          readxl_1.4.5        minqa_1.2.8         DBI_1.3.0           splines_4.5.1      
[36] parallel_4.5.1      cellranger_1.1.0    matrixStats_1.5.0   mitools_2.4         vctrs_0.6.5        
[41] boot_1.3-31         jsonlite_2.0.0      SparseM_1.84-2      patchwork_1.3.2     hms_1.1.3          
[46] bit64_4.6.0-1       Formula_1.2-5       systemfonts_1.3.2   glue_1.8.0          WDI_2.7.10         
[51] nloptr_2.2.1        mvnfast_0.2.8       countrycode_1.8.0   stringi_1.8.7       gtable_0.3.6       
[56] glm2_1.2.1          WeMix_4.0.3         lme4_2.0-1          pillar_1.11.0       quantreg_6.1       
[61] R6_2.6.1            NAEPprimer_1.0.2    textshaping_1.0.5   Rdpack_2.6.6        vroom_1.6.5        
[66] lattice_0.22-7      rbibutils_2.4.1     MatrixModels_0.5-4  Rcpp_1.1.1          nlme_3.1-168       
[71] mgcv_1.9-3          pkgconfig_2.0.3    
```
