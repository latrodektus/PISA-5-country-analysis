## ---------------------------------------------------------------------------
## 00_setup.R  --  pooled STEM-levers analysis: paths, helpers, meta-combine
## Run all scripts FROM THE pooled_stem_levers/ ROOT.
## ---------------------------------------------------------------------------

options(stringsAsFactors = FALSE)
if (!requireNamespace("survey", quietly = TRUE)) stop("install.packages('survey')")
suppressMessages(library(survey))
options(survey.lonely.psu = "adjust")

LSAY_PROC <- file.path("..", "lsay_data", "processed_data")
MCS_PROC  <- file.path("..", "MCS", "processed_data")
NEPS_PROC <- file.path("..", "NEPS", "processed_data")
DATA_DIR  <- "data"
TAB_DIR   <- file.path("outputs", "tables")
REP_DIR   <- file.path("outputs", "reports")
for (d in c(DATA_DIR, TAB_DIR, REP_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

LOW_SES_PCTL <- 1/3                        # "low SES" = bottom tertile of each country's SES z

progress  <- function(fmt, ...) message(sprintf(paste0("[pooled] ", fmt), ...))
write_csv <- function(d, p) { utils::write.csv(d, p, row.names = FALSE, na = "", fileEncoding = "UTF-8"); invisible(p) }
num       <- function(x) suppressWarnings(as.numeric(x))
low_flag  <- function(z, p = LOW_SES_PCTL) { z <- num(z); as.integer(z <= stats::quantile(z, p, na.rm = TRUE)) }

## tidy a svyglm fit -> log-odds estimate + SE (for meta) and OR + CI + p (for display)
tidy_svy <- function(fit, keep = NULL) {
  s <- summary(fit)$coefficients
  out <- data.frame(term = rownames(s), estimate = s[, 1], std_error = s[, 2],
                    odds_ratio = exp(s[, 1]),
                    or_conf_low = exp(s[, 1] - 1.96 * s[, 2]),
                    or_conf_high = exp(s[, 1] + 1.96 * s[, 2]),
                    p_value = s[, 4], stringsAsFactors = FALSE)
  if (!is.null(keep)) out <- out[out$term %in% keep, ]
  rownames(out) <- NULL; out
}

## fixed-effect inverse-variance meta-combine of one term across countries
meta_combine <- function(est, se) {
  ok <- is.finite(est) & is.finite(se) & se > 0
  if (!any(ok)) return(c(estimate = NA, std_error = NA, p_value = NA, k = 0))
  w <- 1 / se[ok]^2
  b <- sum(w * est[ok]) / sum(w); s <- sqrt(1 / sum(w)); z <- b / s
  c(estimate = b, std_error = s, p_value = 2 * stats::pnorm(-abs(z)), k = sum(ok))
}

HARMON_COLS <- c("country","id","w","gender","gaming_z","social_z",
                 "low_ses","no_stem_family","stem_aspiration")

progress("setup loaded. LOW_SES_PCTL=%.2f  LSAY=%s  MCS=%s", LOW_SES_PCTL,
         normalizePath(LSAY_PROC, mustWork = FALSE), normalizePath(MCS_PROC, mustWork = FALSE))
