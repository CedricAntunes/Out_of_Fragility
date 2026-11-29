# Author: Cedric Antunes (FGV-CEPESP) ------------------------------------------
# Date: October, 2026 ----------------------------------------------------------
# Title: Table 4 check and Tables A20-A22 on V-Dem v16 -------------------------
# ------------------------------------------------------------------------------

source("D:/Users/cedric/Downloads/fe_v16_R/Appendix/v16/00_common.R")

df <- load_panel()
x  <- df$VDEM_INDEX

# 1. Table 4 check ---------------------------------------------------------------
t4 <- run_horizons(df, df$VDEM_STATUS)
paper <- c(K3 = "3.83 [1.69, 8.70]", K5 = "5.93 [2.69, 13.08]", K7 = "8.82 [3.99, 19.52]")
got   <- vapply(names(t4), function(k) cell(t4[[k]], "BOIX_DEMOCRACY"), "")
events <- vapply(t4, function(f) f$events, numeric(1))
cat("Table 4 democracy:", got, "| events:", events, "\n")
stopifnot(identical(unname(got), unname(paper)), all(events == c(36, 35, 29)))
cat("Table 4 reproduced exactly.\n\n")
writeLines(latex_table(t4, "tab:table4check", "Table 4 re-estimated (check)",
                       "Status is assigned annually from the v16 full index (P30/P35)."),
           file.path(OUT_DIR, "table4_check.tex"))

# 2. Tables A20-A22 --------------------------------------------------------------
base_years <- df$YEAR <= 1985
pooled_thr <- quantile(x, c(0.30, 0.35), na.rm = TRUE, type = 7)
base_thr   <- quantile(x[base_years], c(0.30, 0.35), na.rm = TRUE, type = 7)

specs <- list(
  A20 = list(
    status = status_annual(x, df$YEAR, 0.25, 0.40),
    title  = "Sustained Exit from Fragility: Full-Index Sensitivity Using Annual 25th/40th-Percentile Thresholds (1971--2022)",
    note   = paste("Status is reconstructed annually from the v16 full-index score: Fragile denotes scores at or",
                   "below the 25th percentile of that year's cross-country distribution, Non-Fragile scores above",
                   "the 40th percentile, and Transitioning scores in between.")),
  A21 = list(
    status = status_fixed(x, pooled_thr[1], pooled_thr[2]),
    title  = "Sustained Exit from Fragility: V-Dem Sensitivity Using Fixed Pooled 30th/35th-Percentile Thresholds (1971--2022)",
    note   = sprintf(paste("Status is reconstructed from the v16 full-index score using the 30th and 35th percentiles",
                           "of the pooled 1971--2022 country-year distribution (%.3f and %.3f; Table A7), held fixed",
                           "across calendar years. Fragile denotes scores at or below the lower cutoff, Non-Fragile",
                           "scores above the upper cutoff, and Transitioning scores in between."),
                     pooled_thr[1], pooled_thr[2])),
  A22 = list(
    status = status_fixed(x, base_thr[1], base_thr[2]),
    title  = "Sustained Exit from Fragility: V-Dem Sensitivity Using Fixed 1971--1985 Base-Period Thresholds (1971--2022)",
    note   = sprintf(paste("Status is reconstructed from the v16 full-index score using the 30th and 35th percentiles",
                           "of the 1971--1985 country-year distribution (%.3f and %.3f; Table A7), held fixed",
                           "throughout 1971--2022. Fragile denotes scores at or below the lower cutoff, Non-Fragile",
                           "scores above the upper cutoff, and Transitioning scores in between."),
                     base_thr[1], base_thr[2]))
)

tex <- character(0); ev <- list()
for (nm in names(specs)) {
  s <- specs[[nm]]
  res <- run_horizons(df, s$status)
  tex <- c(tex, latex_table(res, paste0("tab:", tolower(nm)), s$title, s$note))
  for (k in names(res)) {
    ev[[length(ev) + 1]] <- data.frame(table = nm, K = k, identified_first_exits = res[[k]]$identified,
                                       observations = res[[k]]$n, countries = res[[k]]$countries,
                                       modeled_events = res[[k]]$events)
  }
  cat(nm, "events (K3/K5/K7):", vapply(res, function(f) f$events, numeric(1)),
      "| democracy K5:", cell(res$K5, "BOIX_DEMOCRACY"),
      "| war cessation K5:", cell(res$K5, "UCDP_SUBSTANTIVE_COUNTRY_CESSATION_RECENT3"), "\n")
}
writeLines(tex, file.path(OUT_DIR, "tables_A20_A22.tex"))
write.csv(do.call(rbind, ev), file.path(OUT_DIR, "hazard_events.csv"), row.names = FALSE)
cat("\nWrote", file.path(OUT_DIR, "tables_A20_A22.tex"), "\n")
