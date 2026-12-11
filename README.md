# EVAP Explorer — Version 6

## Update from Version 5
Stop the app and copy the new `app.R` over your existing `evap_explorer/app.R`. Have `evap_data.rds` and `extreme_data.rds`. Run from the tidy_evap project root:

```r
shiny::runApp('evap_explorer')
```

For a fresh installation, copy all four source files into `evap_explorer/`, then run `source('evap_explorer/prepare_data.R')` and `source('evap_explorer/prepare_extremes.R')` before launching. Dependencies: shiny, bslib, leaflet, plotly, ggplot2, data.table, DT. No new packages required. Include the two prepared RDS files for deployment, subject to data redistribution terms.

## Analysis conventions
- Daily evaporation: mm/day. Monthly and annual evaporation: sums of valid paired daily depths, in mm/month and mm/year. Missing observations are not zero and totals are not extrapolated. Completely missing or excluded periods are gaps.
- Coverage: paired days divided by all calendar days in the month or year, including leap days. Default includes all available pairs (partial totals). Choose 80%, 90% or complete periods only to exclude incomplete totals. Partial first/last periods from a date filter count as incomplete too.
- Station statistics, scatterplot, performance map/table and CSV use the selected temporal resolution and coverage. RMSE and bias have the same units as evaporation; correlation is dimensionless. Bias is GLEAM minus FLUXNET. Correlation is undefined for fewer than two periods or zero variance.
- RMSE colors use up to five relative quantile classes recomputed for the selection; correlation uses fixed numeric classes; signed bias and extreme-day difference use symmetric magnitude classes with separate zero class. Exact values are in tooltips. Quantile and bias class boundaries can change with filters, so compare numeric values rather than colors between selections.
- Seasonal cycle: average of the calendar-month totals across available years, not the mean of daily rates. Coverage filter applies when active.
- Daily extremes: choose one calendar year for the selected station. Side-by-side GLEAM and FLUXNET plots use the same y-axis limits and show daily values, original `evap_event` membership (circles and short duration bars), and original `extreme` flag (open squares). This view ignores the sidebar date and resolution filters. Missing daily observations remain gaps; each dataset is displayed where available.
- Annual counts: sum rows marked `extreme == TRUE` on common valid days with nonmissing extreme flags, by calendar year. For the selected station these are flagged days; for all stations they are station-days, not independent episodes. Valid years with zero flags are included. The annual sum of evaporation during extreme days was removed; the seasonal cycle and coverage table remain. Map and agreement retain their original matched `evap_event` membership definition and sidebar date filter. No re-detection or new data preparation required.
- OpenStreetMap replaces CARTO. Main time series uses blue solid FLUXNET and orange dashed GLEAM, improved labels and legend, no range slider.

## Optional plot gallery
-  raincloud (ggrain-style half density, box and jitter), boxplot, density, violin, histogram, and ECDF. No `ggrain` package needed; the plot is constructed with ggplot2. All plots use the same paired values, selected station, date range, temporal resolution and coverage as the main explorer. Density and violin views require at least three periods and two distinct values per dataset. Raincloud points are thinned evenly across time to 1,500 per dataset if necessary; all data enter its boxplots and density curves. Histogram bin edges and density bandwidth are common across datasets.
- Optional Plotly zoom/hover, plus 300-dpi PNG download. Plot is rendered with ggplot2; interactive conversion may differ slightly in appearance.
- The plot gallery, main explorer, extreme and annual tabs are retained; the second tab is expanded in Version 6.

## Spatial metrics explorer (Version 6)
- The second tab offers RMSE, MAE, Pearson correlation, bias and Nash–Sutcliffe efficiency, all at the sidebar resolution. NSE compares squared error against observed variability and is undefined for constant observations or fewer than two periods.
- Mean daily evaporation, mean monthly total, mean annual total and total evaporation over selected dates use their own defined temporal resolution. The monthly/annual coverage control remains visible even when the sidebar resolution is daily. Mean monthly/annual totals average the accepted calendar-period sums, not daily rates. Total over selected dates is a partial total when observations are missing.
- Extreme-flagged days, ExEvE days, observed ExEvE onsets and ExEvE frequency use original flags and common valid classified days. Onsets count observed FALSE-to-TRUE event transitions with consecutive dates and known flags for both datasets; missing-day and left-censored starts are not inferred. The full record supplies the preceding day at the date-filter boundary. Counts depend on available record length; frequency uses common classified days as denominator. The coverage filter does not apply to extreme indicators.
- Evaporation and extreme metrics support FLUXNET, GLEAM and signed GLEAM minus FLUXNET. Frequency differences are percentage points. The table shows both values, difference and sample support, and can be downloaded as CSV. Skill metrics show the full evaluation table. Relative quantile classes are recalculated for unsigned amounts/counts and errors; differences use signed colors; correlation and NSE have fixed classes. No-data stations stay grey. Compare numeric values rather than colors across selections.
- No new dependencies or prepared data. Previous tabs are retained.

Reviewed statically; R and a live Shiny browser were unavailable in the authoring environment. Test locally before deployment.
