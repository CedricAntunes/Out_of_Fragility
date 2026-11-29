# Author: Cedric Antunes (FGV-CEPESP) ------------------------------------------
# Date: October, 2026 ----------------------------------------------------------
# 00_common.R: shared helpers for the V-Dem v16 appendix replication -----------
# ------------------------------------------------------------------------------
# Sourced by 01_hazard_tables.R, 02_figure7_alt_democracy.R and
# 03_measurement_diagnostics.R. Base R plus brglm2, sandwich, splines, ggplot2.
# ------------------------------------------------------------------------------

# Required packages ------------------------------------------------------------
suppressPackageStartupMessages({
  library(brglm2)
  library(sandwich)
  library(splines)
})

# Paths -------------------------------------------------------------------------
# Input directory
DATA_PATH <- "D:/Users/cedric/Downloads/Out_of_Fragility_rebuild/out_of_fragility/data/final/standardized_data_final.rds"

# Output directory
OUT_DIR   <- "D:/Users/cedric/Downloads/fe_v16_R/Appendix/v16_outputs_checked"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Variables ---------------------------------------------------------------------
BASE <- c("N_TOTAL_TROOPS", "BOIX_DEMOCRACY", "REGIME_DURABILITY_YEARS",
          "LOG_GDP_PER_CAPITA", "PARTIAL_DEMOCRACY_WITH_FACTIONALISM",
          "GDP_DEFLATOR", "UN_PKO_ONSET_RECENT3", "NAVCO_N_INCUMBENT_ONSET",
          "UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3", "WAR_RECENT5")

BINARY <- c("BOIX_DEMOCRACY", "PARTIAL_DEMOCRACY_WITH_FACTIONALISM",
            "UN_PKO_ONSET_RECENT3", "UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3",
            "WAR_RECENT5", "BMR_DEMOCRATIZATION_RECENT5", "BMR_BREAKDOWN_RECENT5",
            "GWF_DEMOCRACY", "DD_DEMOCRACY", "FH_DEMOCRACY")

# Table rows: label, variable (NA = section header). Labels follow Table 4.
TABLE_ROWS <- list(
  c("Economy", NA),
  c("Inflation, GDP deflator (t-1)", "GDP_DEFLATOR"),
  c("Log GDP per capita, constant 2015 US\\$ (t-1)", "LOG_GDP_PER_CAPITA"),
  c("Political Regime and Institutions", NA),
  c("Democracy (t-1)", "BOIX_DEMOCRACY"),
  c("Partial democracy with factionalism (t-1)", "PARTIAL_DEMOCRACY_WITH_FACTIONALISM"),
  c("Regime durability, years (t-1)", "REGIME_DURABILITY_YEARS"),
  c("Mass Mobilization", NA),
  c("Incumbent-targeting mass campaign onset (t-1)", "NAVCO_N_INCUMBENT_ONSET"),
  c("Conflict and Security", NA),
  c("War, preceding five years", "WAR_RECENT5"),
  c("War cessation, past three years", "UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3"),
  c("External Stabilization", NA),
  c("Foreign troops (t-1)", "N_TOTAL_TROOPS"),
  c("UN peacekeeping onset, past three years", "UN_PKO_ONSET_RECENT3")
)

# Data --------------------------------------------------------------------------
load_panel <- function(path = DATA_PATH) {
  df <- as.data.frame(readRDS(path))
  df$YEAR <- as.integer(df$YEAR)
  df$ISO_CODE_3 <- as.character(df$ISO_CODE_3)
  df[order(df$ISO_CODE_3, df$YEAR), ]
}

# Status rules ------------------------------------------------------------------
# quantile(type = 7) matches the pipeline's annual percentile thresholds.
status_annual <- function(x, year, lo = 0.30, hi = 0.35) {
  plo <- ave(x, year, FUN = function(s) quantile(s, lo, na.rm = TRUE, type = 7))
  phi <- ave(x, year, FUN = function(s) quantile(s, hi, na.rm = TRUE, type = 7))
  out <- ifelse(x <= plo, "Fragile", ifelse(x > phi, "Non Fragile", "Transitioning"))
  out[is.na(x)] <- NA_character_
  out
}

status_fixed <- function(x, lo, hi) {
  out <- ifelse(x <= lo, "Fragile", ifelse(x > hi, "Non Fragile", "Transitioning"))
  out[is.na(x)] <- NA_character_
  out
}

# WGI: annual P30/P35 on observed years. The unpublished years 1997, 1999 and
# 2001 are Fragile or Non Fragile only when both adjacent years share that
# status; otherwise Transitioning (rule stated in the Table A23 note).
wgi_status <- function(df, col) {
  s <- status_annual(df[[col]], df$YEAR)
  key <- paste(df$ISO_CODE_3, df$YEAR)
  look <- setNames(s, key)
  for (gy in c(1997L, 1999L, 2001L)) {
    for (i in which(df$YEAR == gy)) {
      a <- look[paste(df$ISO_CODE_3[i], gy - 1L)]
      b <- look[paste(df$ISO_CODE_3[i], gy + 1L)]
      if (is.na(a) || is.na(b)) next
      s[i] <- if (a == b && a %in% c("Fragile", "Non Fragile")) a else "Transitioning"
    }
  }
  s
}

# Panel preparation -------------------------------------------------------------
# Standardize continuous predictors over the full panel, then complete each
# country's year range so that one-year lags are calendar lags.
prep_panel <- function(df, preds, status) {
  df$STATUS <- status
  for (v in setdiff(preds, BINARY)) df[[v]] <- as.numeric(scale(df[[v]]))
  keep <- c("ISO_CODE_3", "YEAR", "STATUS", preds)
  pieces <- lapply(split(df[, keep], df$ISO_CODE_3), function(g) {
    yrs <- seq(min(g$YEAR), max(g$YEAR))
    full <- data.frame(ISO_CODE_3 = g$ISO_CODE_3[1], YEAR = yrs, stringsAsFactors = FALSE)
    merge(full, g, by = c("ISO_CODE_3", "YEAR"), all.x = TRUE, sort = TRUE)
  })
  do.call(rbind, pieces)
}

# TRUE in position t once a run of >= H consecutive Fragile years has been
# completed (strictly before t if include_current = FALSE).
completed_run <- function(s, H, include_current) {
  out <- logical(length(s)); streak <- 0L; done <- FALSE
  for (i in seq_along(s)) {
    if (!include_current) out[i] <- done
    streak <- if (!is.na(s[i]) && s[i] == "Fragile") streak + 1L else 0L
    if (streak >= H) done <- TRUE
    if (include_current) out[i] <- done
  }
  out
}

# Risk set plus first qualifying exit, for one sustain horizon K.
build_hazard <- function(panel, preds, K, H = 5L) {
  pieces <- lapply(split(panel, panel$ISO_CODE_3), function(g) {
    g <- g[order(g$YEAR), ]
    s <- g$STATUS; n <- length(s)
    nf <- !is.na(s) & s == "Non Fragile"
    nfs <- vapply(seq_len(n), function(t) t + K - 1L <= n && all(nf[t:(t + K - 1L)]), logical(1))
    prev <- c(NA_character_, s[-n])
    prior <- completed_run(s, H, FALSE)
    by_now <- completed_run(s, H, TRUE)
    for (v in preds) g[[paste0(v, "_L1")]] <- c(NA, g[[v]][-n])
    if (all(is.na(s))) return(NULL)
    last_elig <- max(g$YEAR[!is.na(s)]) - (K - 1L)
    g$QE <- nfs & !is.na(prev) & prev %in% c("Fragile", "Transitioning") & prior
    g$by_now <- by_now
    g <- g[g$YEAR <= last_elig, ]
    fy <- if (any(g$QE)) min(g$YEAR[g$QE]) else NA_integer_
    g$EXIT <- as.integer(g$QE & !is.na(fy) & g$YEAR == fy)
    g$at_risk <- as.integer(!is.na(g$STATUS) & g$STATUS %in% c("Fragile", "Transitioning") &
                              g$by_now & (is.na(fy) | g$YEAR < fy))
    h <- g[g$at_risk == 1L | g$EXIT == 1L, ]
    if (!nrow(h)) return(NULL)
    lag_risk <- c(0L, h$at_risk[-nrow(h)])
    start <- h$at_risk == 1L & lag_risk == 0L
    sid <- cumsum(start)
    sid <- ifelse(h$at_risk == 1L, sid, c(0L, sid[-length(sid)]))
    h$spell <- sid
    h$t_at_risk <- ave(seq_len(nrow(h)), h$spell, FUN = seq_along) - 1L
    h
  })
  do.call(rbind, pieces[!vapply(pieces, is.null, logical(1))])
}

# Estimation --------------------------------------------------------------------
fit_hazard <- function(haz, preds) {
  lv <- paste0(preds, "_L1")
  d <- haz[stats::complete.cases(haz[, lv, drop = FALSE]), ]
  sdf <- max(1L, min(3L, length(unique(d$t_at_risk)) - 1L))
  f <- as.formula(paste("EXIT ~", paste(lv, collapse = " + "),
                        "+ splines::ns(t_at_risk, df =", sdf, ")"))
  # Same stabilized controls as Analysis/v-dem_hazard_model.R (zero start,
  # maxit = 2000, epsilon = 1e-7, slowit = 0.5); the estimator is unchanged.
  X <- model.matrix(f, data = d)
  m <- glm(f, data = d, family = binomial("logit"), method = brglm2::brglmFit,
           start = rep(0, ncol(X)),
           control = brglm2::brglmControl(type = "AS_mixed", maxit = 2000L,
                                          epsilon = 1e-7, slowit = 0.5))
  V <- sandwich::vcovCL(m, cluster = d$ISO_CODE_3)
  b <- coef(m)[lv]; se <- sqrt(diag(V))[lv]
  list(or = exp(b), lo = exp(b - qnorm(0.975) * se), hi = exp(b + qnorm(0.975) * se),
       n = nrow(d), countries = length(unique(d$ISO_CODE_3)),
       events = sum(d$EXIT), spline_df = sdf, preds = preds)
}

run_horizons <- function(df, status, preds = BASE, Ks = c(3L, 5L, 7L)) {
  panel <- prep_panel(df, preds, status)
  setNames(lapply(Ks, function(K) {
    haz <- build_hazard(panel, preds, K)
    fit <- fit_hazard(haz, preds)
    fit$identified <- sum(haz$EXIT)
    fit
  }), paste0("K", Ks))
}

cell <- function(fit, v) {
  sprintf("%.2f [%.2f, %.2f]", fit$or[paste0(v, "_L1")], fit$lo[paste0(v, "_L1")], fit$hi[paste0(v, "_L1")])
}

# LaTeX table in the layout of Table 4 ------------------------------------------
latex_table <- function(res, label, title, note) {
  Ks <- names(res)
  L <- c("\\begin{table}[!htbp]", "\\centering", "\\footnotesize",
         sprintf("\\caption{%s}", title), sprintf("\\label{%s}", label),
         "\\begin{tabular}{lccc}", "\\toprule",
         " & \\multicolumn{3}{c}{Sustain horizon (years)} \\\\", "\\cmidrule(lr){2-4}",
         "Predictors & K = 3 & K = 5 & K = 7 \\\\", "\\midrule")
  for (r in TABLE_ROWS) {
    if (is.na(r[2])) L <- c(L, sprintf("\\multicolumn{4}{l}{\\textit{%s}} \\\\", r[1]))
    else L <- c(L, paste0("\\quad ", r[1], " & ",
                          paste(vapply(Ks, function(k) cell(res[[k]], r[2]), ""), collapse = " & "), " \\\\"))
  }
  stat <- function(f) paste(vapply(Ks, function(k) f(res[[k]]), ""), collapse = " & ")
  L <- c(L, "\\midrule", "\\multicolumn{4}{l}{\\textit{Model Information}} \\\\",
         paste0("\\quad Observations & ", stat(function(x) format(x$n, big.mark = ",")), " \\\\"),
         paste0("\\quad Countries & ", stat(function(x) as.character(x$countries)), " \\\\"),
         paste0("\\quad First-exit events & ", stat(function(x) as.character(x$events)), " \\\\"),
         paste0("\\quad Events per substantive parameter & ",
                stat(function(x) sprintf("%.2f", x$events / length(x$preds))), " \\\\"),
         paste0("\\quad Events per total slope parameter & ",
                stat(function(x) sprintf("%.2f", x$events / (length(x$preds) + x$spline_df))), " \\\\"),
         "\\bottomrule", "\\end{tabular}",
         "\\begin{minipage}{0.95\\linewidth}", "\\vspace{0.5em}\\footnotesize",
         paste0("\\textit{Note:} Entries are odds ratios with 95\\% confidence intervals computed from ",
                "country-clustered standard errors. The outcome is the first sustained exit to Non-Fragile ",
                "status in year $t$, persisting for $K$ consecutive years. ", note, " A country is eligible ",
                "for a successful exit only after completing at least five consecutive years classified as ",
                "Fragile before the exit year, and must be Fragile or Transitioning in $t-1$. The estimation ",
                "sample consists of the eligible Fragile and Transitioning risk set plus each country's first ",
                "qualifying exit year. Estimates are from bias-reduced logistic regressions (brglm2, ",
                "AS\\_mixed) with a natural cubic spline in years at risk, omitted from the table. Continuous ",
                "predictors are standardized over the full 1971--2022 country-year panel; binary predictors ",
                "keep their 0--1 scale. Covariates and specification are identical to Table 4. No fixed ",
                "effects are included. Given the limited number of first-exit events and the low ",
                "events-per-parameter ratios, estimates should be interpreted cautiously."),
         "\\end{minipage}", "\\end{table}", "")
  paste(L, collapse = "\n")
}
