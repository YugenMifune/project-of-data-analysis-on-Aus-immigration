# 03_descriptive_stats.R --------------------------------------------------------
#
# Descriptive statistics for every numeric variable in data/state_quarter.csv
# (2011 Q3 to 2025 Q4), for all six states pooled and for each state separately.
# Base R only, so it runs without installing packages. From the repo root:
#
#   Rscript R/03_descriptive_stats.R
#
# Outputs
#   output/descriptive_stats_overall.csv   one row per variable (states pooled)
#   output/descriptive_stats_by_state.csv  one row per state x variable
#
# Statistics: n (non-missing), missing, mean, sd, min, p25, median, p75, max.

# Sample: 2011 Q3 to 2025 Q4, the same as R/02. The 2026 quarters are left
# out because they are incomplete and provisional.
SAMPLE_END <- "2025-10-01"   # 2025 Q4
dat <- read.csv("data/state_quarter.csv", stringsAsFactors = FALSE)
dat <- dat[dat$qtr <= SAMPLE_END, ]
dir.create("output", showWarnings = FALSE)

# Variables in the order they matter for the analysis: outcome, drivers,
# then the level series they are built from.
vars <- c(
  dlog_real_price = "Change in log real mean dwelling price, x100 (quarterly)",
  nom_rate        = "Net overseas migration, past 4 qtrs, % of population",
  wpi_growth      = "Wage price index, year-ended growth, %",
  approvals_pc    = "Dwelling approvals per 1,000 residents (quarter)",
  unemp_rate      = "Unemployment rate, % (SA, quarterly average)",
  emp_growth      = "Employment, year-ended growth, %",
  price           = "Mean dwelling price, $'000 (nominal)",
  cpi             = "CPI, all groups, capital city (index)",
  real_price      = "Mean dwelling price, $'000 (real, CPI-deflated)",
  nom             = "Net overseas migration, persons (quarter)",
  erp             = "Estimated resident population, persons",
  wpi             = "Wage price index (index)",
  approvals       = "Dwelling units approved, quarter",
  employed        = "Employed persons, '000 (SA)"
)
vars <- vars[names(vars) %in% names(dat)]

# Leave out variables with no data at all (in the current build the labour
# force series are empty, because 01_build_state_quarter.R did not find the
# 6202.0 Table 12 file it looks for).
empty <- names(vars)[vapply(names(vars), function(v) all(is.na(dat[[v]])),
                            logical(1))]
if (length(empty) > 0) {
  message("Skipping variables with no non-missing values: ",
          paste(empty, collapse = ", "))
  vars <- vars[!names(vars) %in% empty]
}

describe <- function(x) {
  ok <- !is.na(x)
  if (!any(ok)) {
    return(c(n = 0, missing = length(x), mean = NA, sd = NA, min = NA,
             p25 = NA, median = NA, p75 = NA, max = NA))
  }
  q <- quantile(x, c(0, .25, .5, .75, 1), na.rm = TRUE, names = FALSE)
  c(n = sum(ok), missing = sum(!ok), mean = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE), min = q[1], p25 = q[2], median = q[3],
    p75 = q[4], max = q[5])
}

summarise_block <- function(d) {
  out <- t(sapply(names(vars), function(v) describe(d[[v]])))
  data.frame(variable = names(vars), description = unname(vars), out,
             row.names = NULL, check.names = FALSE)
}

# Overall (six states pooled) ------------------------------------------------
overall <- summarise_block(dat)

# By state, in the usual ABS order -------------------------------------------
state_order <- intersect(c("NSW", "VIC", "QLD", "SA", "WA", "TAS"),
                         unique(dat$state_abbr))
by_state <- do.call(rbind, lapply(state_order, function(s) {
  cbind(state = s, summarise_block(dat[dat$state_abbr == s, ]))
}))

# Sample period, for the table notes
cat(sprintf("Sample: %s to %s, %d states, %d state-quarters\n",
            min(dat$qtr), max(dat$qtr), length(state_order), nrow(dat)))

round_df <- function(d, k = 3) {
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], round, k)
  d
}

write.csv(round_df(overall), "output/descriptive_stats_overall.csv",
          row.names = FALSE)
write.csv(round_df(by_state), "output/descriptive_stats_by_state.csv",
          row.names = FALSE)

# Console view: overall table, then a compact mean (sd) grid by state
print(round_df(overall[, -2], 2), row.names = FALSE)

grid <- sapply(state_order, function(s) {
  b <- by_state[by_state$state == s, ]
  sprintf("%.2f (%.2f)", b$mean, b$sd)
})
rownames(grid) <- names(vars)
cat("\nMean (sd) by state\n")
print(noquote(grid))
