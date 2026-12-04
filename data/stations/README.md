# Example station data

Made by `prep/00_extract_example_stations.R`.

`stations_meta.csv`: code, site_id, network, state, lat, lon, elevation_m, lift_decision,
first_date, last_date, n_sm5_obs, n_sm10, n_sm20

`<CODE>.csv` (daily):

| Column | Meaning |
|---|---|
| date | YYYY-MM-DD |
| sm5_obs | observed SM5, m³/m³ (`sm_flag == 0` only) |
| sm5_flag | original 5 cm `sm_flag` |
| sm10, sm20 | QC'd SM10 / SM20, m³/m³ (`sm_flag` in 0, 10, 50, 340) |
| precip_mm | daily precipitation, mm |
| api | pipeline API, mm (the app recomputes API from precip_mm) |
