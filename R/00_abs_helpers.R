# Helpers for reading ABS time-series spreadsheets ---------------------------
#
# Every ABS "Time Series Workbook" has the same layout: an Index sheet, then
# one or more Data sheets. In each Data sheet, rows 1-10 are metadata
# (description, unit, series type, ..., series ID) and the data start on
# row 11, with dates in column 1 and one series per column.

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(lubridate)
})

STATES <- c("New South Wales", "Victoria", "Queensland",
            "South Australia", "Western Australia", "Tasmania")
STATE_ABBR <- c("New South Wales" = "NSW", "Victoria" = "VIC",
                "Queensland" = "QLD", "South Australia" = "SA",
                "Western Australia" = "WA", "Tasmania" = "TAS")
# CPI is published by capital city; each stands in for its state.
CAPITAL_TO_STATE <- c("Sydney" = "New South Wales", "Melbourne" = "Victoria",
                      "Brisbane" = "Queensland", "Adelaide" = "South Australia",
                      "Perth" = "Western Australia", "Hobart" = "Tasmania")

# Read one Data sheet into long format:
# date | series_id | description | unit | series_type | frequency | value
read_abs_sheet <- function(path, sheet) {
  raw <- read_excel(path, sheet = sheet, col_names = FALSE,
                    col_types = "text", .name_repair = "minimal")
  meta <- tibble(
    col         = seq_len(ncol(raw))[-1],
    description = unlist(raw[1, -1]),
    unit        = unlist(raw[2, -1]),
    series_type = unlist(raw[3, -1]),
    frequency   = unlist(raw[5, -1]),
    series_id   = unlist(raw[10, -1])
  )
  body <- raw[-(1:10), ]
  dates <- as.Date(as.numeric(body[[1]]), origin = "1899-12-30")
  vals <- lapply(meta$col, function(j) suppressWarnings(as.numeric(body[[j]])))
  bind_rows(lapply(seq_along(vals), function(i) {
    tibble(date = dates, value = vals[[i]]) |>
      mutate(series_id   = meta$series_id[i],
             description = str_squish(meta$description[i]),
             unit        = meta$unit[i],
             series_type = meta$series_type[i],
             frequency   = meta$frequency[i])
  })) |>
    filter(!is.na(date))
}

# Read every Data sheet of a workbook.
read_abs <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path)
  sheets <- grep("^Data", excel_sheets(path), value = TRUE)
  bind_rows(lapply(sheets, function(s) read_abs_sheet(path, s)))
}

# Read a workbook that sits inside one of the (unextracted) raw zip files.
read_abs_from_zip <- function(zip_path, file_in_zip) {
  if (!file.exists(zip_path)) stop("File not found: ", zip_path)
  out_dir <- file.path(tempdir(), tools::file_path_sans_ext(basename(zip_path)))
  unzip(zip_path, files = file_in_zip, exdir = out_dir, overwrite = TRUE)
  read_abs(file.path(out_dir, file_in_zip))
}

# Pull the state name out of an ABS description such as
# "Mean price of residential dwellings ; New South Wales ;"
extract_state <- function(description) {
  pattern <- paste0("(", paste(STATES, collapse = "|"), ")")
  str_extract(description, pattern)
}

# First day of the quarter a date falls in (ABS dates quarters by the first
# day of the quarter's last month, e.g. 2026-09-01 for the Sep quarter).
to_quarter <- function(date) floor_date(date, "quarter")
