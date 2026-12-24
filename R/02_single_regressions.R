# 02_single_regressions.R -----------------------------------------------------
#
# For each of the six states separately, regress the quarterly change in log
# real dwelling prices on ONE driver at a time, lagged 1 to 4 quarters:
#
#   dlog_real_price[t] = a + b * driver[t - k] + e[t],   k = 1, 2, 3, 4
#
# These are simple bivariate regressions: no controls, no fixed effects.
# Treat the coefficients as correlations, not causal effects.
#
# Run from the repository root, after 01_build_state_quarter.R:
#
#   Rscript R/02_single_regressions.R
#
# Outputs
#   output/single_regressions.csv        every state x driver x lag model
#   output/single_regressions_lag1.csv   the 1-quarter-lag models only (compact)
#   output/single_regressions.png        coefficient chart with 95% intervals
#   output/single_regressions_lag1_with_without_2026.csv
#                                        lag-1 models on the main sample
#                                        (to 2025 Q4) next to the full sample
#
# Sample: 2011 Q3 to 2025 Q4. The 2026 quarters are left out because they are
# incomplete (population, and so nom_rate and approvals_pc, stops at 2026 Q1)
# and provisional (latest prices are preliminary; ABS revises recent NOM).
# The with/without file shows how much this choice matters.
#
# Standard errors: OLS, plus Newey-West (HAC, 4 lags) because quarterly price
# growth is autocorrelated, which makes plain OLS standard errors too small.
# The p-value and the chart's intervals use the Newey-West errors.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(ggplot2)
  library(sandwich)
})

dir.create("output", showWarnings = FALSE)

SAMPLE_END <- as.Date("2025-10-01")   # 2025 Q4

panel_full <- read_csv("data/state_quarter.csv", show_col_types = FALSE) |>
  arrange(state, qtr)
panel <- panel_full |> filter(qtr <= SAMPLE_END)

drivers <- c(
  nom_rate     = "Net overseas migration (% of population, past year)",
  wpi_growth   = "Wage growth (WPI, % year-ended)",
  unemp_rate   = "Unemployment rate (%)",
  emp_growth   = "Employment growth (% year-ended)",
  approvals_pc = "Dwelling approvals per 1,000 people (quarter)"
)
# Keep only drivers that have data (the labour series are optional).
drivers <- drivers[names(drivers) %in% names(panel)]
drivers <- drivers[map_lgl(names(drivers), ~ any(!is.na(panel[[.x]])))]
lags <- 1:4

fit_one <- function(state_name, driver, k, data = panel) {
  d <- data |>
    filter(state == state_name) |>
    mutate(x = lag(.data[[driver]], k)) |>   # rows are consecutive quarters
    filter(!is.na(dlog_real_price), !is.na(x))
  m <- lm(dlog_real_price ~ x, data = d)
  est    <- unname(coef(m)["x"])
  se_ols <- sqrt(vcov(m)["x", "x"])
  se_nw  <- sqrt(NeweyWest(m, lag = 4, prewhite = FALSE)["x", "x"])
  tibble(
    state        = state_name,
    state_abbr   = d$state_abbr[1],
    driver       = driver,
    driver_label = unname(drivers[driver]),
    lag          = k,
    estimate     = est,
    se_ols       = se_ols,
    se_nw        = se_nw,
    t_nw         = est / se_nw,
    p_nw         = 2 * pt(-abs(est / se_nw), df = m$df.residual),
    r2           = summary(m)$r.squared,
    n            = nobs(m),
    # effect on quarterly real price growth (percentage points) of a
    # one-standard-deviation move in the driver, to compare across drivers
    effect_1sd   = est * sd(d$x),
    sample_start = min(d$qtr),
    sample_end   = max(d$qtr)
  )
}

grid <- expand_grid(state = unique(panel$state), driver = names(drivers), lag = lags)
results <- pmap_dfr(grid, function(state, driver, lag) fit_one(state, driver, lag)) |>
  mutate(state_abbr = factor(state_abbr, levels = c("NSW", "VIC", "QLD", "SA", "WA", "TAS")),
         driver = factor(driver, levels = names(drivers)),
         driver_label = factor(driver_label, levels = unname(drivers))) |>
  arrange(driver, state_abbr, lag)

write_csv(results |> mutate(across(c(estimate:effect_1sd, -n), ~ signif(.x, 4))),
          "output/single_regressions.csv")

lag1 <- results |>
  filter(lag == 1) |>
  transmute(state = state_abbr, driver,
            coef = round(estimate, 3), se_nw = round(se_nw, 3),
            p_nw = round(p_nw, 3), r2 = round(r2, 3), n)
write_csv(lag1, "output/single_regressions_lag1.csv")

# Robustness: the same lag-1 models on the full sample including 2026 -------
lag1_full <- expand_grid(state = unique(panel_full$state), driver = names(drivers)) |>
  pmap_dfr(function(state, driver) fit_one(state, driver, 1, data = panel_full)) |>
  transmute(state = state_abbr, driver,
            coef_with_2026 = round(estimate, 3), p_with_2026 = round(p_nw, 3),
            n_with_2026 = n)
compare <- lag1 |>
  transmute(state = as.character(state), driver = as.character(driver),
            coef_to_2025 = coef, p_to_2025 = p_nw, n_to_2025 = n) |>
  left_join(lag1_full, by = c("state", "driver")) |>
  mutate(coef_change = round(coef_to_2025 - coef_with_2026, 3),
         same_sign = sign(coef_to_2025) == sign(coef_with_2026),
         sig5_to_2025 = p_to_2025 < 0.05, sig5_with_2026 = p_with_2026 < 0.05)
write_csv(compare, "output/single_regressions_lag1_with_without_2026.csv")

# Chart: coefficient and 95% interval by lag, one panel per driver ----------
p <- ggplot(results, aes(x = lag, y = estimate, colour = state_abbr)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_pointrange(aes(ymin = estimate - 1.96 * se_nw, ymax = estimate + 1.96 * se_nw),
                  position = position_dodge(width = 0.6), size = 0.25) +
  facet_wrap(~ driver_label, scales = "free_y", ncol = 2,
             labeller = label_wrap_gen(width = 45)) +
  scale_colour_manual(values = c(NSW = "#2a6fdb", VIC = "#0b1f4b", QLD = "#b5179e",
                                 SA = "#d1495b", WA = "#edae49", TAS = "#2a9d8f")) +
  labs(title = "Single regressions of quarterly real house price growth, by state",
       subtitle = paste("Each point is one model: change in log real mean dwelling price (x100)",
                        "on one driver lagged k quarters.\nBars are 95% intervals",
                        "(Newey-West standard errors)."),
       x = "Lag of driver (quarters)", y = "Coefficient", colour = "State") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("output/single_regressions.png", p, width = 9, height = 7, dpi = 150, bg = "white")

# Console summary -------------------------------------------------------------
cat("Models fitted:", nrow(results), "\n\n")
cat("Lag-1 models (coef, Newey-West SE, p, R2, N):\n")
print(as.data.frame(lag1), row.names = FALSE)
cat("\nLag-1 models, sample to 2025 Q4 vs including 2026:\n")
print(as.data.frame(compare), row.names = FALSE)
cat("\nStrongest lag per state and driver (highest R2):\n")
results |>
  group_by(driver, state_abbr) |>
  slice_max(r2, n = 1) |>
  ungroup() |>
  transmute(driver, state = state_abbr, best_lag = lag, coef = round(estimate, 3),
            p_nw = round(p_nw, 3), r2 = round(r2, 3), effect_1sd = round(effect_1sd, 2)) |>
  as.data.frame() |>
  print(row.names = FALSE)
