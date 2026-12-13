# Dakar BRT social fare: fuzzy RD at age 25

This project estimates how the BRT social fare changes how students under 25 ride. Only students lose eligibility at 25, so I use a fuzzy regression discontinuity at that age among RNU students who applied for the fare. The data are simulated placeholders with the structure I expect from CETUD.

**Running it:**
1. Set `classpath` at the top of `syntax/0_master.R` to this folder.
2. Run `syntax/0_master.R`. It unzips `zipped_data` into `raw_data` and `gen_datasets`, cleans the data, and writes every table and figure to `tabsfigs`. It takes about 6 minutes.
3. Run `shiny::runApp("dashboard")` for the bilingual dashboard, also online at https://calvinpan.shinyapps.io/brt-social-fare/.

**Data:** `zipped_data` holds one zip per month of card trips, the applications and the built datasets. The card data keep every RNU cardholder and a 1-in-20 random sample of other cardholders. Set `resimulate <- TRUE` in `0_master.R` to rebuild the data from `1_simulate_data.R`.
