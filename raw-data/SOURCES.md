# Raw data sources

All files are the original downloads, unchanged (zips not extracted). Downloaded 6 December 2026 (UTC).
`manifest.tsv` lists every file with its exact source URL, size in bytes, SHA-256 hash and download time.

| Folder | Source | Release | Files | Landing page |
|---|---|---|---|---|
| `abs-3101-population/` | ABS 3101.0 National, state and territory population (ERP, net overseas migration, arrivals/departures, by state, quarterly) | Mar 2026 (released 17 Sep 2026) | Time series tables 1, 2, 4, 16A, 16B, 51–59 and data cubes DO001–DO003 | https://www.abs.gov.au/statistics/people/population/national-state-and-territory-population |
| `abs-6432-dwelling-values/` | ABS 6432.0 Total Value of Dwellings (mean dwelling price by state, main price series) | Sep quarter 2026 (released 1 Dec 2026) | 643201, 643202 | https://www.abs.gov.au/statistics/economy/price-indexes-and-inflation/total-value-dwellings |
| `abs-6416-rppi/` | ABS 6416.0 Residential Property Price Indexes: Eight Capital Cities (backup price series, ceased after Dec 2021) | Dec 2021 (final release) | 641601–641604, 641606–641608 | https://www.abs.gov.au/statistics/economy/price-indexes-and-inflation/residential-property-price-indexes-eight-capital-cities |
| `abs-6401-cpi/` | ABS 6401.0 Consumer Price Index, Australia (inflation, rents) | Oct 2026 (released 25 Nov 2026) | CPI-Australia.zip (monthly), CPI-Capital-cities.zip, CPI-Quarterly.zip | https://www.abs.gov.au/statistics/economy/price-indexes-and-inflation/consumer-price-index-australia |
| `abs-6345-wpi/` | ABS 6345.0 Wage Price Index, Australia | Sep 2026 (released 18 Nov 2026) | Time-series-spreadsheets-all.zip | https://www.abs.gov.au/statistics/economy/price-indexes-and-inflation/wage-price-index-australia |
| `abs-6202-labour-force/` | ABS 6202.0 Labour Force, Australia (unemployment) | Oct 2026 (released 19 Nov 2026) | 62020001 (national), 62020012 (by state) | https://www.abs.gov.au/statistics/labour/employment-and-unemployment/labour-force-australia |
| `abs-8731-building-approvals/` | ABS 8731.0 Building Approvals, Australia (housing supply) | Oct 2026 (released 1 Dec 2026) | Dwellings-approved.zip | https://www.abs.gov.au/statistics/industry/building-and-construction/building-approvals-australia |

## Missing

- **RBA F1.1 Interest Rates and Yields: Money Market (cash rate)**, https://www.rba.gov.au/statistics/tables/xls/f01hist.xlsx. The RBA site refused the scripted download (HTTP 403). Save it from a browser into `raw-data/rba-f1.1/` and add a line to `manifest.tsv`.

Source list: `data-sources-stage1.pdf` (project files).
