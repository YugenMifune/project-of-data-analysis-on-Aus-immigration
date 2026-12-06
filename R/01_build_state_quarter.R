# 01_build_state_quarter.R ----------------------------------------------------
#
# Builds one tidy state-by-quarter dataset for the six states
# (NSW, VIC, QLD, SA, WA, TAS; ACT and NT are left out) from the raw ABS
# downloads in raw-data/. Run from the repository root:
#
#   Rscript R/01_build_state_quarter.R
#
# Output: data/state_quarter.csv, one row per state and quarter.
#
# Outcome
#   dlog_real_price  quarterly change in log real mean dwelling price, x100
#                    (ABS 6432.0 mean price deflated by the state capital's CPI)
# Drivers (all growth rates or shares, never levels)
#   nom_rate         net overseas migration over the past 4 quarters, as % of
#                    the state population 4 quarters earlier (ABS 3101.0).
#                    A 4-quarter sum is used because quarterly NOM swings
#                    strongly with student intakes.
#   wpi_growth       year-ended % growth of the wage price index (ABS 6345.0)
#   approvals_pc     dwelling units approved in the quarter per 1,000 residents
#                    (ABS 8731.0, seasonally adjusted, summed over 3 months)
#   unemp_rate       unemployment rate, %, quarterly average of the seasonally
#                    adjusted monthly series (ABS 6202.0 Table 12)
#   emp_growth       year-ended % growth of employment (ABS 6202.0 Table 12)
# The two labour series are only built when raw-data/abs-6202-labour-force/
# contains 6202012.xlsx (see the message printed below).

source("R/00_abs_helpers.R")

raw <- "raw-data"
dir.create("data", showWarnings = FALSE)

# 1. House prices: mean price of residential dwellings, $'000 ---------------
price <- read_abs(file.path(raw, "abs-6432-dwelling-values/643201.xlsx")) |>
  filter(str_detect(description, "^Mean price of residential dwellings"),
         series_type == "Original") |>
  mutate(state = extract_state(description)) |>
  filter(!is.na(state)) |>
  transmute(state, qtr = to_quarter(date), price = value)

# 2. CPI, all groups, by capital city (quarterly) --------------------------
cpi <- read_abs_from_zip(file.path(raw, "abs-6401-cpi/CPI-Quarterly.zip"),
                         "6401017.xlsx") |>
  filter(str_detect(description, "^Index Numbers ; All groups CPI ;"),
         series_type == "Original") |>
  mutate(city = str_match(description, "All groups CPI ; ([A-Za-z]+) ;")[, 2],
         state = unname(CAPITAL_TO_STATE[city])) |>
  filter(!is.na(state)) |>
  transmute(state, qtr = to_quarter(date), cpi = value)

# 3. Population and net overseas migration ---------------------------------
nom <- read_abs(file.path(raw, "abs-3101-population/310102.xlsx")) |>
  filter(str_detect(description, "^Net Overseas Migration ;")) |>
  mutate(state = extract_state(description)) |>
  filter(!is.na(state)) |>
  transmute(state, qtr = to_quarter(date), nom = value)

erp <- read_abs(file.path(raw, "abs-3101-population/310104.xlsx")) |>
  filter(str_detect(description, "^Estimated Resident Population ; Persons ;")) |>
  mutate(state = extract_state(description)) |>
  filter(!is.na(state)) |>
  transmute(state, qtr = to_quarter(date), erp = value)

# 4. Wage price index, quarterly, all sectors and industries ---------------
wpi <- read_abs_from_zip(file.path(raw, "abs-6345-wpi/Time-series-spreadsheets-all.zip"),
                         "634502b.xlsx") |>
  filter(str_detect(description,
                    "^Quarterly Index ; Total hourly rates of pay excluding bonuses ;"),
         str_detect(description, "Private and Public ; All industries"),
         series_type == "Original") |>
  mutate(state = extract_state(description)) |>
  filter(!is.na(state)) |>
  transmute(state, qtr = to_quarter(date), wpi = value)

# 5. Dwelling approvals, monthly, seasonally adjusted -> quarterly sum ------
approvals <- read_abs_from_zip(file.path(raw, "abs-8731-building-approvals/Dwellings-approved.zip"),
                               "8731007.xlsx") |>
  filter(str_detect(description, "^Total number of dwelling units ;"),
         series_type == "Seasonally Adjusted") |>
  mutate(state = extract_state(description)) |>
  filter(!is.na(state), !is.na(value)) |>
  group_by(state, qtr = to_quarter(date)) |>
  summarise(approvals = sum(value), n_months = n(), .groups = "drop") |>
  filter(n_months == 3) |>           # drop incomplete quarters
  select(-n_months)

# 6. Labour force by state (optional file) ----------------------------------
lf_path <- file.path(raw, "abs-6202-labour-force/6202012.xlsx")
if (file.exists(lf_path)) {
  labour <- read_abs(lf_path) |>
    filter(series_type == "Seasonally Adjusted",
           str_detect(description, "^(Unemployment rate|Employed total) ; Persons ;")) |>
    mutate(state = extract_state(description),
           item = if_else(str_detect(description, "^Unemployment"), "unemp_rate", "employed")) |>
    filter(!is.na(state), !is.na(value)) |>
    group_by(state, item, qtr = to_quarter(date)) |>
    summarise(value = mean(value), n_months = n(), .groups = "drop") |>
    filter(n_months == 3) |>
    select(-n_months) |>
    pivot_wider(names_from = item, values_from = value)
} else {
  message("NOTE: ", lf_path, " not found, so unemp_rate and emp_growth are skipped.\n",
          "  Download ABS 6202.0 Table 12 'Labour force status by Sex, State and Territory'\n",
          "  (file 6202012.xlsx) from the Labour Force, Australia release page into\n",
          "  raw-data/abs-6202-labour-force/ and re-run this script.\n",
          "  (The 62020012.xlsx already there is Table 012 for 15-19 year olds, national only.)")
  labour <- tibble(state = character(), qtr = as.Date(character()),
                   unemp_rate = numeric(), employed = numeric())
}

# 7. Join and build growth rates / shares -----------------------------------
panel <- price |>
  full_join(cpi, by = c("state", "qtr")) |>
  full_join(nom, by = c("state", "qtr")) |>
  full_join(erp, by = c("state", "qtr")) |>
  full_join(wpi, by = c("state", "qtr")) |>
  full_join(approvals, by = c("state", "qtr")) |>
  full_join(labour, by = c("state", "qtr")) |>
  filter(state %in% STATES) |>
  arrange(state, qtr)

# Make sure every state has an unbroken run of quarters, so lag() really
# means "previous quarter".
all_q <- panel |>
  group_by(state) |>
  summarise(qtr = list(seq(min(qtr), max(qtr), by = "quarter")), .groups = "drop") |>
  unnest(qtr)
panel <- all_q |> left_join(panel, by = c("state", "qtr"))

state_quarter <- panel |>
  group_by(state) |>
  mutate(
    real_price      = price / cpi * 100,
    dlog_real_price = 100 * (log(real_price) - log(lag(real_price))),
    nom_4q          = nom + lag(nom) + lag(nom, 2) + lag(nom, 3),
    nom_rate        = 100 * nom_4q / lag(erp, 4),
    wpi_growth      = 100 * (wpi / lag(wpi, 4) - 1),
    approvals_pc    = 1000 * approvals / erp,
    emp_growth      = 100 * (employed / lag(employed, 4) - 1)
  ) |>
  ungroup() |>
  mutate(state_abbr = unname(STATE_ABBR[state]),
         year = year(qtr), quarter = quarter(qtr)) |>
  select(state, state_abbr, qtr, year, quarter,
         dlog_real_price, nom_rate, wpi_growth, approvals_pc,
         unemp_rate, emp_growth,
         price, cpi, real_price, nom, erp, wpi, approvals, employed)

# Keep quarters where the outcome exists (the price series starts Sep 2011).
state_quarter <- state_quarter |> filter(!is.na(price))

readr::write_csv(state_quarter, "data/state_quarter.csv")

cat("Wrote data/state_quarter.csv:", nrow(state_quarter), "rows\n")
cat("Quarters with data, by variable (min - max):\n")
for (v in c("dlog_real_price", "nom_rate", "wpi_growth", "approvals_pc",
            "unemp_rate", "emp_growth")) {
  ok <- state_quarter$qtr[!is.na(state_quarter[[v]])]
  if (length(ok)) cat(sprintf("  %-16s %s - %s\n", v, min(ok), max(ok)))
  else cat(sprintf("  %-16s (no data)\n", v))
}
