# Forecasting BPA Wind Generation (EC 522, Fall 2026)

Amanda Rudin — University of Oregon

Forecasts monthly average wind generation (MW) in the Bonneville Power Administration (BPA)
balancing authority at 1-, 3- and 6-month horizons.

## Folder structure

- `data/raw/` — all raw data, as downloaded
- `results/tables/` — monthly dataset, model coefficients, cross-validation accuracy, DM test, final forecast
- `results/figures/` — exploratory plots, capacity comparison, final forecast plot
- `ec522forecastingproject.R` — full analysis
- `report.qmd` / `report.pdf` — final report
- `proposal/` — project proposal

## Data sources

- **BPA** "Total Load, Wind Gen, … Hydro, Thermal, and Net Interchange" 5-minute files, 2007–2026
  (`TotalWindLoad_5Min_*.xls`, `WindGenTotalLoadYTD_*.xls[x]`)
- **Wind speed:** hourly ASOS airport observations for PDT, DLS, ALW and YKM from the
  Iowa Environmental Mesonet (`PDT.csv`, `asos.csv`)
- **Natural gas:** Henry Hub spot price, FRED series MHHNGSP (`MHHNGSP.csv`)
- **Installed wind capacity:** EIA-860M generator inventory, October 2026 (`october_generator2026.xlsx`)

## Note

The combined 5-minute BPA file (`results/tables/bpa_combined_5min.csv`, ~184 MB) is over
GitHub's 100 MB limit, so it is not in the repository. The script rebuilds it from the raw files.