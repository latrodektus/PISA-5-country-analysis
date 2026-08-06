## =============================================================================
## 15_country_covariates_2022.R  --  YEAR-MATCHED NATIONAL COVARIATES
## =============================================================================
## WHY THIS EXISTS (reviewer Major comment 9)
##   The paradox analysis currently uses 2025 GGGI scores and approximate 2023
##   GDP figures against PISA 2022 outcomes. Our own inputs README says the GDP
##   values are "indicative only; replace with official World Bank / IMF figures
##   before any published analysis". This script replaces both with year-matched
##   2022 values, retrieved programmatically where an API exists, and records
##   the provenance of every number.
##
##   It also adds ALTERNATIVE equality measures, because the review asks whether
##   the paradox conclusions depend on the composite index used. Testing three
##   different constructs (a composite, an outcome-based inequality index, and a
##   single labour-market indicator) is a stronger answer than re-testing one
##   composite three ways.
##
## WHAT IT PRODUCES  inputs/country_covariates_2022.csv, one row per PISA 2022
##   economy, with:
##     gdp_pc_usd_2022      World Bank NY.GDP.PCAP.CD      (current US$)
##     gdp_pc_ppp_2022      World Bank NY.GDP.PCAP.PP.KD   (constant 2021 PPP$)
##     lfp_ratio_2022       World Bank SL.TLF.CACT.FM.ZS   (female-to-male labour
##                                                          force participation)
##     seats_women_2022     World Bank SG.GEN.PARL.ZS      (% parliament seats)
##     gggi_2022            WEF Global Gender Gap Index 2022  [MANUAL, see below]
##     gii_2022             UNDP Gender Inequality Index 2022 [MANUAL, optional]
##   plus source/year/retrieval columns for each.
##
## WHAT IS AUTOMATED AND WHAT IS NOT
##   AUTOMATED: everything from the World Bank, via the WDI package, pulled for
##   the year 2022 exactly. Reproducible from a clean machine.
##
##   NOT AUTOMATED: the WEF Global Gender Gap Index. The WEF publishes it as a
##   report and spreadsheet with no open API, and its licence does not permit
##   redistributing the table inside this repository. This script therefore
##   writes a TEMPLATE keyed by ISO3, which you fill from the official 2022
##   release, and then VALIDATES what you filled (range, coverage, and the
##   correlation with the old 2025 values, which should be very high; anything
##   below about 0.9 means a transcription error). Do not guess these values.
##   Official source: WEF, Global Gender Gap Report 2022 (July 2022), Table 1.1.
##
##   The UNDP Gender Inequality Index is offered in the same way as an optional
##   second construct; the HDR data portal publishes it as a downloadable CSV.
##
## COUNTRY MATCHING
##   PISA economy names are not ISO codes (the existing `iso` column is a copy of
##   the name), so this script carries an explicit, auditable PISA-name -> ISO3
##   crosswalk. Every unmatched economy is reported rather than silently dropped.
##   Sub-national and non-sovereign entries (Baku, Macao, Hong Kong, Chinese
##   Taipei, Kosovo, Palestinian Authority) are handled explicitly, with the
##   proxy used recorded in the output.
##
## Run from PISA-R/ after step 3 (needs country_summary).
## =============================================================================

if (!exists("TAB_DIR")) source("R/00_setup.R")
suppressPackageStartupMessages({ library(dplyr) })

COVAR_YEAR <- 2022
INPUT_DIR  <- file.path(PROJECT_ROOT, "inputs")
dir.create(INPUT_DIR, showWarnings = FALSE, recursive = TRUE)
out_path   <- file.path(INPUT_DIR, "country_covariates_2022.csv")
gggi_path  <- file.path(INPUT_DIR, "gggi_2022_template.csv")

## ---------------------------------------------------------------------------
## 1. PISA economy -> ISO3 crosswalk (explicit and checkable)
## ---------------------------------------------------------------------------
## `proxy` records where a PISA entity is matched to a different sovereign unit,
## so the paper can state it. `sovereign = FALSE` marks entities that most
## international indices do not score at all.
xwalk <- read.csv(text = "
pisa_name,iso3,sovereign,proxy_note
ALBANIA,ALB,TRUE,
ARGENTINA,ARG,TRUE,
AUSTRALIA,AUS,TRUE,
AUSTRIA,AUT,TRUE,
BAKU (AZERBAIJAN),AZE,TRUE,sub-national: Baku matched to Azerbaijan
BELGIUM,BEL,TRUE,
BRAZIL,BRA,TRUE,
BRUNEI DARUSSALAM,BRN,TRUE,
BULGARIA,BGR,TRUE,
CAMBODIA,KHM,TRUE,
CANADA,CAN,TRUE,
CHILE,CHL,TRUE,
CHINESE TAIPEI,TWN,FALSE,not scored by WEF/UNDP; World Bank coverage absent
COLOMBIA,COL,TRUE,
COSTA RICA,CRI,TRUE,
CROATIA,HRV,TRUE,
KOREA,KOR,TRUE,
CZECH REPUBLIC,CZE,TRUE,
DENMARK,DNK,TRUE,
DOMINICAN REPUBLIC,DOM,TRUE,
EL SALVADOR,SLV,TRUE,
ESTONIA,EST,TRUE,
FINLAND,FIN,TRUE,
FRANCE,FRA,TRUE,
GEORGIA,GEO,TRUE,
GERMANY,DEU,TRUE,
GREECE,GRC,TRUE,
GUATEMALA,GTM,TRUE,
HONG KONG (CHINA),HKG,FALSE,special administrative region; not scored by WEF
HUNGARY,HUN,TRUE,
ICELAND,ISL,TRUE,
INDONESIA,IDN,TRUE,
IRELAND,IRL,TRUE,
ISRAEL,ISR,TRUE,
ITALY,ITA,TRUE,
JAMAICA,JAM,TRUE,
JAPAN,JPN,TRUE,
JORDAN,JOR,TRUE,
KAZAKHSTAN,KAZ,TRUE,
KOSOVO,XKX,FALSE,limited recognition; not in WEF index
LATVIA,LVA,TRUE,
LITHUANIA,LTU,TRUE,
MACAO (CHINA),MAC,FALSE,special administrative region; not scored by WEF
MALAYSIA,MYS,TRUE,
MALTA,MLT,TRUE,
MEXICO,MEX,TRUE,
MONGOLIA,MNG,TRUE,
MONTENEGRO,MNE,TRUE,
MOROCCO,MAR,TRUE,
NETHERLANDS,NLD,TRUE,
NEW ZEALAND,NZL,TRUE,
NORTH MACEDONIA,MKD,TRUE,
NORWAY,NOR,TRUE,
PALESTINIAN AUTHORITY,PSE,FALSE,not in WEF index
PANAMA,PAN,TRUE,
PARAGUAY,PRY,TRUE,
PERU,PER,TRUE,
PHILIPPINES,PHL,TRUE,
POLAND,POL,TRUE,
PORTUGAL,PRT,TRUE,
QATAR,QAT,TRUE,dropped from some WEF editions; check coverage
REPUBLIC OF MOLDOVA,MDA,TRUE,
ROMANIA,ROU,TRUE,
SAUDI ARABIA,SAU,TRUE,
SERBIA,SRB,TRUE,
SINGAPORE,SGP,TRUE,
SLOVAK REPUBLIC,SVK,TRUE,
SLOVENIA,SVN,TRUE,
SPAIN,ESP,TRUE,
SWEDEN,SWE,TRUE,
SWITZERLAND,CHE,TRUE,
THAILAND,THA,TRUE,
TÜRKIYE,TUR,TRUE,
UKRAINIAN REGIONS (18 OF 27),UKR,TRUE,sub-national: matched to Ukraine
UNITED ARAB EMIRATES,ARE,TRUE,
UNITED KINGDOM,GBR,TRUE,
UNITED STATES,USA,TRUE,
URUGUAY,URY,TRUE,
UZBEKISTAN,UZB,TRUE,
VIET NAM,VNM,TRUE,
", stringsAsFactors = FALSE, strip.white = TRUE)
xwalk <- xwalk[nzchar(xwalk$pisa_name), ]

## The economies we actually need
if (!exists("country_summary")) stop("country_summary not found -- run steps 1-3 first.")
pisa_countries <- sort(unique(as.character(country_summary$country)))
unmatched <- setdiff(pisa_countries, xwalk$pisa_name)
if (length(unmatched))
  progress("[15] WARNING: %d PISA economies not in the crosswalk: %s",
           length(unmatched), paste(unmatched, collapse = "; "))
cw <- xwalk[xwalk$pisa_name %in% pisa_countries, ]
progress("[15] Crosswalk matched %d of %d PISA economies.", nrow(cw), length(pisa_countries))

## ---------------------------------------------------------------------------
## 2. World Bank indicators for 2022 (automated, exact year)
## ---------------------------------------------------------------------------
WB_INDICATORS <- c(
  gdp_pc_usd_2022  = "NY.GDP.PCAP.CD",
  gdp_pc_ppp_2022  = "NY.GDP.PCAP.PP.KD",
  lfp_ratio_2022   = "SL.TLF.CACT.FM.ZS",
  seats_women_2022 = "SG.GEN.PARL.ZS")

wb <- NULL
if (requireNamespace("WDI", quietly = TRUE)) {
  wb_raw <- tryCatch(
    WDI::WDI(country = "all", indicator = unname(WB_INDICATORS),
             start = COVAR_YEAR, end = COVAR_YEAR, extra = FALSE),
    error = function(e) { progress("[15] World Bank fetch failed: %s", conditionMessage(e)); NULL })
  if (!is.null(wb_raw)) {
    ## WDI returns iso2c/iso3c depending on version; normalise
    if (!"iso3c" %in% names(wb_raw) && "iso2c" %in% names(wb_raw) &&
        requireNamespace("countrycode", quietly = TRUE)) {
      wb_raw$iso3c <- countrycode::countrycode(wb_raw$iso2c, "iso2c", "iso3c", warn = FALSE)
    }
    keep <- c("iso3c", unname(WB_INDICATORS))
    wb <- wb_raw[, intersect(keep, names(wb_raw)), drop = FALSE]
    names(wb)[match(unname(WB_INDICATORS), names(wb), nomatch = 0)] <-
      names(WB_INDICATORS)[unname(WB_INDICATORS) %in% names(wb)]
    names(wb)[names(wb) == "iso3c"] <- "iso3"
    wb <- wb[!is.na(wb$iso3), ]
    progress("[15] World Bank %d: retrieved %d economies, %d indicators.",
             COVAR_YEAR, nrow(wb), length(WB_INDICATORS))
  }
} else {
  progress("[15] Package 'WDI' not installed. Run install.packages(c('WDI','countrycode')) then re-run.")
}

## ---------------------------------------------------------------------------
## 3. WEF GGGI 2022: template + validation (NOT automated -- see header)
## ---------------------------------------------------------------------------
if (!file.exists(gggi_path)) {
  tmpl <- data.frame(iso3 = cw$iso3, pisa_name = cw$pisa_name,
                     gggi_2022 = NA_real_, gii_2022 = NA_real_,
                     stringsAsFactors = FALSE)
  utils::write.csv(tmpl, gggi_path, row.names = FALSE, na = "")
  progress("[15] Wrote TEMPLATE %s", gggi_path)
  progress("[15]   Fill gggi_2022 from WEF Global Gender Gap Report 2022 (Table 1.1),")
  progress("[15]   gii_2022 is OPTIONAL and unused in the manuscript -- leave it blank.")
}
gggi <- if (file.exists(gggi_path)) utils::read.csv(gggi_path, stringsAsFactors = FALSE) else NULL

## ---------------------------------------------------------------------------
## 4. Assemble, validate, write
## ---------------------------------------------------------------------------
out <- cw
if (!is.null(wb))   out <- merge(out, wb, by = "iso3", all.x = TRUE)
if (!is.null(gggi)) out <- merge(out, gggi[, intersect(c("iso3", "gggi_2022", "gii_2022"), names(gggi))],
                                 by = "iso3", all.x = TRUE)

## provenance columns, so the deposited file documents itself
out$gdp_source  <- "World Bank WDI (NY.GDP.PCAP.CD / NY.GDP.PCAP.PP.KD)"
out$gdp_year    <- COVAR_YEAR
out$gggi_source <- "WEF Global Gender Gap Report 2022, Table 1.1 (manual entry)"
out$gggi_year   <- 2022
out$retrieved   <- as.character(Sys.Date())
utils::write.csv(out, out_path, row.names = FALSE, na = "")
progress("[15] Wrote %s (%d economies).", out_path, nrow(out))

## ---- validation -------------------------------------------------------------
msg <- c()
chk <- function(v, lo, hi, label) {
  if (!v %in% names(out)) return(sprintf("- %s: column absent", label))
  x <- suppressWarnings(as.numeric(out[[v]]))
  bad <- sum(is.finite(x) & (x < lo | x > hi))
  sprintf("- %s: %d/%d present%s", label, sum(is.finite(x)), nrow(out),
          if (bad) sprintf("  ** %d OUT OF RANGE [%s, %s] **", bad, lo, hi) else "")
}
msg <- c(msg, chk("gdp_pc_usd_2022", 100, 250000, "GDP per capita 2022 (US$)"),
              chk("gdp_pc_ppp_2022", 100, 250000, "GDP per capita 2022 (PPP)"),
              chk("lfp_ratio_2022", 0, 150, "Female:male LFP ratio 2022"),
              chk("seats_women_2022", 0, 100, "Women in parliament 2022 (%)"),
              chk("gggi_2022", 0.4, 1.0, "WEF GGGI 2022"))
## UNDP GII is an OPTIONAL fourth gender-equality measure and is NOT used in the
## manuscript. Three operationalisations are already carried (WEF GGGI, the
## female:male labour-force participation ratio, and the share of parliamentary
## seats held by women); a fourth, correlated with those, would add a term to
## the FDR family without adding information. Left empty on purpose, and
## reported as such so an empty column does not read as a failed retrieval.
.gii_n <- sum(is.finite(suppressWarnings(as.numeric(out$gii_2022))))
msg <- c(msg, sprintf("- UNDP GII 2022: %s",
         if (.gii_n == 0) "not populated (optional; not used in the manuscript)"
         else sprintf("%d/%d present (optional column)", .gii_n, nrow(out))))

## cross-check the new GGGI against the old 2025 values: a very high correlation
## is expected, and a low one almost certainly means a transcription error.
old_path <- file.path(INPUT_DIR, "country_gender_equality.csv")
if (file.exists(old_path) && "gggi_2022" %in% names(out)) {
  old <- utils::read.csv(old_path, stringsAsFactors = FALSE)
  cmp <- merge(out[, c("pisa_name", "gggi_2022")], old[, c("country", "gggi")],
               by.x = "pisa_name", by.y = "country")
  ok <- is.finite(cmp$gggi_2022) & is.finite(cmp$gggi)
  if (sum(ok) >= 10) {
    r <- stats::cor(cmp$gggi_2022[ok], cmp$gggi[ok])
    msg <- c(msg, sprintf("- GGGI 2022 vs the old 2025 values: r = %.3f over %d economies%s",
                          r, sum(ok),
                          if (r < 0.9) "   ** CHECK FOR TRANSCRIPTION ERRORS **" else "  (as expected)"))
    d <- abs(cmp$gggi_2022[ok] - cmp$gggi[ok])
    worst <- cmp$pisa_name[ok][order(-d)][1:min(5, sum(ok))]
    msg <- c(msg, paste0("- Largest 2022-vs-2025 differences: ", paste(worst, collapse = ", ")))
  }
}
writeLines(c("# Country covariates 2022 -- coverage and validation", "",
             paste0("Generated: ", Sys.Date()), "",
             sprintf("Economies: %d. Sovereign entities: %d.", nrow(out), sum(out$sovereign == "TRUE" | out$sovereign == TRUE)),
             "", msg, "",
             "Non-sovereign entities (Macao, Hong Kong, Chinese Taipei, Kosovo, Palestinian",
             "Authority) are not scored by the WEF or UNDP and will drop from index-based",
             "analyses. State this in the paper rather than imputing them.",
             "", "Proxies applied:",
             paste0("- ", out$pisa_name[nzchar(out$proxy_note)], ": ", out$proxy_note[nzchar(out$proxy_note)])),
           file.path(OUT_DIR, "reports", "15_country_covariates_2022.md"), useBytes = TRUE)
progress("[15] Validation written to outputs/reports/15_country_covariates_2022.md")
for (m in msg) progress("[15] %s", m)
