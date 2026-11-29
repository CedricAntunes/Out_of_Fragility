# Author: Cedric Antunes (FGV-CEPESP) ------------------------------------------
# Date: November, 2026 ---------------------------------------------------------
# Title: Table A3, state capacity and fragility status, V-Dem v16 --------------
# ------------------------------------------------------------------------------
# Country-years by state-capacity category (within-year 70th / 30th percentiles
# of the Hanson-Sigman index) and fragility status (annual P30 / P35 rule),
# V-Dem 1971-2015 and WGI 1996-2015.
# Outputs (OUT_DIR): table_A3.tex, table_A3.csv
# ------------------------------------------------------------------------------

source(here::here("Appendix", "00_common_parameters_tables.R"))

df <- load_panel()

# Table A3 ------------------------------------------------------------------------
a3_counts <- function(d, status) {
  q70 <- ave(d$STATE_CAPACITY, d$YEAR, FUN = function(s) quantile(s, 0.70, type = 7))
  q30 <- ave(d$STATE_CAPACITY, d$YEAR, FUN = function(s) quantile(s, 0.30, type = 7))
  hi <- d$STATE_CAPACITY >= q70; lo <- d$STATE_CAPACITY <= q30
  fr <- status == "Fragile";     nf <- status == "Non Fragile"
  n4 <- c("High capacity and non-fragile" = sum(hi & nf),
          "Low capacity and fragile"      = sum(lo & fr),
          "Low capacity but non-fragile"  = sum(lo & nf),
          "High capacity but fragile"     = sum(hi & fr))
  c(n4, "Middle / mixed" = nrow(d) - sum(n4))
}

dva <- df[df$YEAR <= 2015 & !is.na(df$STATE_CAPACITY) & !is.na(df$VDEM_STATUS), ]
dwa <- df[df$YEAR >= 1996 & df$YEAR <= 2015 & !is.na(df$STATE_CAPACITY) & !is.na(df$WGI_STATUS), ]
cv <- a3_counts(dva, dva$VDEM_STATUS)
cw <- a3_counts(dwa, dwa$WGI_STATUS)

a3 <- data.frame(category = names(cv),
                 vdem_n = unname(cv), vdem_share = unname(cv) / nrow(dva),
                 wgi_n  = unname(cw), wgi_share  = unname(cw) / nrow(dwa))
print(a3, digits = 3)
write.csv(a3, file.path(OUT_DIR, "table_A3.csv"), row.names = FALSE)

fmt_n <- function(x) formatC(x, format = "d", big.mark = ",")
fmt_p <- function(x) sprintf("%.1f\\%%", 100 * x)
body <- sprintf("%s & %s & %s & %s & %s \\\\", a3$category, fmt_n(a3$vdem_n), fmt_p(a3$vdem_share),
                fmt_n(a3$wgi_n), fmt_p(a3$wgi_share))
tex <- c(
  "\\begin{table}[!htbp]\\centering\\footnotesize",
  "\\caption{State Capacity and Fragility: High/Low Country-Year Distribution}\\label{tab:a3}",
  "\\begin{tabular}{lrrrr}\\toprule",
  "Category & \\shortstack{V-Dem\\\\country-years} & \\shortstack{V-Dem\\\\share} & \\shortstack{WGI\\\\country-years} & \\shortstack{WGI\\\\share} \\\\ \\midrule",
  body,
  "\\midrule",
  sprintf("Total & %s & 100.0\\%% & %s & 100.0\\%% \\\\", fmt_n(nrow(dva)), fmt_n(nrow(dwa))),
  "\\bottomrule\\end{tabular}",
  "\\end{table}")
writeLines(tex, file.path(OUT_DIR, "table_A3.tex"))
cat("Wrote Table A3 to", OUT_DIR, "\n")
