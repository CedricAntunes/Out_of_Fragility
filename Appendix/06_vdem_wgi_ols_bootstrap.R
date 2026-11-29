# Author: Cedric Antunes (FGV-CEPESP) ------------------------------------------
# Date: November, 2026 ---------------------------------------------------------
# Title: Figure 3, V-Dem vs WGI fragility indices (OLS line), V-Dem v16 --------
# ------------------------------------------------------------------------------
# WGI fragility index against the V-Dem fragility index, full index and
# excluding rule of law, 1996-2022, with the OLS line. Panel labels report the
# pooled and the within-country (country and year fixed effects) Pearson r with
# 95% intervals from a bootstrap of whole country histories.
# Orientation: higher = MORE fragile (VDEM_INDEX and WGI_INDEX are stored
#   higher = less fragile and are negated here).
# Outputs (OUT_DIR): figure3_vdem_wgi_agreement.png/.pdf, figure3_estimates.csv
# ------------------------------------------------------------------------------

source(here::here("Appendix", "00_common_parameters_tables.R"))
suppressPackageStartupMessages(library(ggplot2))

BOOT_REPS <- 2000L
BOOT_SEED <- 20260909L

df <- load_panel()
df$F_FULL <- -df$VDEM_INDEX
df$F_NORL <- -df$VDEM_INDEX_NORL
df$W_FULL <- -df$WGI_INDEX
df$W_NORL <- -df$WGI_INDEX_NORL

# Helpers -----------------------------------------------------------------------
# Remove group means by alternating projections (one-way FE converges at once).
demean <- function(x, groups, iters = 200L, tol = 1e-11) {
  for (it in seq_len(iters)) {
    delta <- 0
    for (g in groups) {
      m  <- rowsum(x, g, reorder = FALSE)[, 1] / as.vector(table(factor(g, levels = unique(g))))
      x  <- x - m[match(g, unique(g))]
      delta <- max(delta, abs(m))
    }
    if (delta < tol || length(groups) == 1L) break
  }
  x
}

corr_spec <- function(a, b, cid, yid, spec) {
  if (spec == "pooled") return(cor(a, b))
  cor(demean(a, list(cid, yid)), demean(b, list(cid, yid)))
}

# Pairs bootstrap of whole country histories; fixed effects are re-estimated in
# every draw, and a country drawn twice counts as two clusters.
boot_corr <- function(d, xa, xb, specs = c("pooled", "country_year")) {
  rows <- split(seq_len(nrow(d)), d$ISO_CODE_3)
  a <- d[[xa]]; b <- d[[xb]]; yid <- d$YEAR
  est <- vapply(specs, function(s) corr_spec(a, b, d$ISO_CODE_3, yid, s), numeric(1))
  draws <- matrix(NA_real_, BOOT_REPS, length(specs), dimnames = list(NULL, specs))
  for (r in seq_len(BOOT_REPS)) {
    pick <- sample.int(length(rows), length(rows), replace = TRUE)
    idx  <- unlist(rows[pick], use.names = FALSE)
    newc <- rep(seq_along(pick), lengths(rows[pick]))
    for (s in specs) draws[r, s] <- corr_spec(a[idx], b[idx], newc, yid[idx], s)
  }
  lapply(setNames(specs, specs), function(s)
    c(est = unname(est[[s]]), lo = unname(quantile(draws[, s], 0.025)),
      hi = unname(quantile(draws[, s], 0.975))))
}
fmt_r <- function(v) sprintf("%.2f [%.2f, %.2f]", v["est"], v["lo"], v["hi"])

# Figure 3 ------------------------------------------------------------------------
d3 <- df[df$YEAR >= 1996 & complete.cases(df[, c("F_FULL", "F_NORL", "W_FULL", "W_NORL")]), ]
cat("Figure 3:", nrow(d3), "country-years;", length(unique(d3$ISO_CODE_3)), "countries;",
    paste(range(d3$YEAR), collapse = "-"), "\n")

set.seed(BOOT_SEED)
panels <- list(c("F_FULL", "W_FULL", "Full index"),
               c("F_NORL", "W_NORL", "Excluding rule of law"))
f3 <- list(); est3 <- list()
for (p in panels) {
  r   <- boot_corr(d3, p[1], p[2])
  ols <- coef(lm(d3[[p[2]]] ~ d3[[p[1]]]))
  lab <- sprintf("%s\nr = %s; within-country r = %s", p[3], fmt_r(r$pooled), fmt_r(r$country_year))
  cat("Figure 3,", p[3], ": pooled r", fmt_r(r$pooled), "| within-country r", fmt_r(r$country_year),
      "| OLS slope", sprintf("%.3f", ols[2]), "\n")
  f3[[p[3]]] <- data.frame(x = d3[[p[1]]], y = d3[[p[2]]], panel = lab)
  est3[[p[3]]] <- data.frame(panel = p[3], n = nrow(d3), countries = length(unique(d3$ISO_CODE_3)),
                             ols_intercept = ols[1], ols_slope = ols[2],
                             r_pooled = r$pooled["est"], r_pooled_lo = r$pooled["lo"],
                             r_pooled_hi = r$pooled["hi"], r_within = r$country_year["est"],
                             r_within_lo = r$country_year["lo"], r_within_hi = r$country_year["hi"],
                             row.names = NULL)
}
write.csv(do.call(rbind, est3), file.path(OUT_DIR, "figure3_estimates.csv"), row.names = FALSE)

f3 <- do.call(rbind, f3)
f3$panel <- factor(f3$panel, levels = unique(f3$panel))  # full index on the left
g3 <- ggplot(f3, aes(x, y)) +
  geom_point(alpha = 0.15, size = 0.6, colour = "grey25") +
  geom_smooth(method = "lm", se = FALSE, colour = "#a50f15", linewidth = 0.6, formula = y ~ x) +
  facet_wrap(~ panel, scales = "free_x") +
  labs(x = "V-Dem fragility index", y = "WGI fragility index") +
  theme_bw(base_size = 9)
ggsave(file.path(OUT_DIR, "figure3_vdem_wgi_agreement.png"), g3, width = 7.5, height = 3.6, dpi = 300)
ggsave(file.path(OUT_DIR, "figure3_vdem_wgi_agreement.pdf"), g3, width = 7.5, height = 3.6)
cat("Wrote Figure 3 to", OUT_DIR, "\n")
