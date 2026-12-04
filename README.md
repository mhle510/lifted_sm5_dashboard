# Lifted SM5 dashboard

Interactive R Shiny dashboard for the **lifted SM5** method: estimating 5-cm soil moisture from
10-cm and 20-cm in situ soil moisture and an antecedent precipitation index (API).

Method: Le, M.-H., Bolten, J. D., & Cosh, M. H. (2026). Statistical and machine learning for improving
the utility of soil moisture networks for satellite-based soil moisture product assessment in the
Upper Missouri River Basin. *Vadose Zone Journal*, 25, e70086. https://doi.org/10.1002/vzj2.70086

## What the demo does

Four example stations from the paper (Fig. 6): **CFCM8** (MT), **SEEN8** (ND), **BYMW4** (WY), **CTWS2** (SD).

- **Experiments** (May–Oct, as in the paper)
  - *Short gap*: random 3-week windows in a chosen year (seed shown, *Re-draw* for a new draw)
  - *Long gap*: the whole May–Oct season of a chosen year
  - *Proxy*: all SM5 removed
- **Lifting equation**: auto (opt1 where SM20 exists, else opt2), opt1 only, or opt2 only
- **Coefficients**: sliders for the opt1/opt2 coefficients, the scaling constants and the API settings;
  the lifted SM5 and the skill update at once. The paper result is kept on the plot (faded) for comparison.
- **Skill** on withheld days only: n, ubRMSE, RMSE, bias, R, anomaly R, with the 0.04 m³/m³ target.

## Quick start

1. Extract the example data (where the harmonized files are, from the repo root):
   ```bash
   Rscript prep/00_extract_example_stations.R <harmonized_root>   # the threshold_1km_umrb folder
   ```
   This writes `data/stations/stations_meta.csv` and one CSV per station.
2. Install the R packages once:
   ```r
   install.packages(c("shiny", "bslib", "plotly", "leaflet"))   # optional: "sf" for the basin outline
   ```
3. Run the app from the repo root:
   ```r
   shiny::runApp()
   ```

Optional: put the basin outline at `data/domain/umrb_boundary.geojson` to draw it on the map.

## Layout

```
app.R                 UI + server
R/
  defaults.R          paper coefficients, scaling constants, API settings, slider ranges
  lift.R              lift_sm5(): opt1 / opt2 equations (flags 70 / 71)
  api.R               compute_api(): API_t = sum_{i=0..33} 0.91^i P_(t-i)
  gaps.R              make_short_gap(), make_long_gap(), make_proxy(), score_mask()
  skill.R             ubRMSE, RMSE, bias, R, anomaly R (+/-30-day pooled climatology)
  plots.R             time-series figure (precip and API on reversed axes)
  palette.R           colours
  data_io.R           load_stations(), eval_years()
data/
  stations/           example station CSVs (from prep/00)
  domain/             basin outline (optional)
prep/
  00_extract_example_stations.R
  nldas3/             NLDAS-3 daily precipitation NetCDF for the MRB box (next step: uploads)
```

## Colours

| Series | Colour |
|---|---|
| Native SM5 (kept) | black, solid |
| Native SM5 withheld (truth) | grey, dotted |
| Lifted SM5 opt1 / opt2 | vermilion `#D55E00` / orange `#E69F00` |
| Lifted SM5, paper coefficients (when changed) | faded vermilion |
| Native SM10 / SM20 | sky blue `#56B4E9` / blue `#0072B2` |
| Precipitation (bars) / API (line), reversed axes | blue-grey / green `#009E73` |
| Withheld period | pale yellow band |

## Notes

- Precipitation in the demo is the pipeline API input (LIS IMERG forcing, 0.04°). The paper fitted the
  coefficients with NLDAS-2 precipitation, so API scaling may differ slightly.
- Station data come from networks with their own data-use terms; keep this repository private
  unless those terms allow redistribution.

## Next steps

- User upload (CSV with site location, SM10, SM20, optional SM5) with an out-of-domain check.
- API from NLDAS-3 1-km daily precipitation (`prep/nldas3/`).
