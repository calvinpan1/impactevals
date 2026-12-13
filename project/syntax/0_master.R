# TITLE:      0_master.R
# PURPOSE:    Runs the Dakar BRT social fare RD, from placeholder data to every table, figure and the dashboard inputs.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: functions.R, 1_simulate_data.R, 2_clean.R, 3_rd_analysis.R, dashboard/app.R, zipped_data
# PRODUCES:   everything in raw_data (except stations.csv), gen_datasets, tabsfigs and log_files;
#             zipped_data and the shinyapps.io dashboard when asked
# CONTENTS:   1. Paths
#             2. Study parameters
#             3. Packages
#             4. Data
#             5. Run
#             6. Dashboard


# ---- 1. Paths ----

classpath     <- "/Users/calvin/Library/Mobile Documents/com~apple~CloudDocs/Documents/Calvin/UVA/2026-27/LPPA_7220_Impact_Evals/r"
rawdatapath   <- file.path(classpath, "raw_data")
syntaxpath    <- file.path(classpath, "syntax")
gendatapath   <- file.path(classpath, "gen_datasets")
logfilepath   <- file.path(classpath, "log_files")
tabsfigspath  <- file.path(classpath, "tabsfigs")
dashboardpath <- file.path(classpath, "dashboard")
zippath       <- file.path(classpath, "zipped_data")


# ---- 2. Study parameters ----

library(data.table)

cutoff_age        <- 25
date_trips_start  <- as.IDate("2026-05-01")    # baseline starts in May, while students are in class
date_announcement <- as.IDate("2026-09-07")    # social fare applications open
date_approval     <- as.IDate("2027-01-15")    # January approval round
date_cards_start  <- as.IDate("2027-02-15")    # first day social fare cards work
date_trips_end    <- as.IDate("2027-04-30")
date_age_ref      <- date_approval             # running variable: age on the approval date

downtown_ids <- c("papa_gueye_fall", "grande_mosquee", "place_de_la_nation", "dial_diop",
	"grand_dakar", "liberte_1", "sacre_coeur")
max_trip_min <- 180     # longer gaps between taps mean a missed exit tap
corridor_km  <- 18.3    # Sunu BRT corridor length


# ---- 3. Packages ----

library(ggplot2)
library(stringi)
library(rdrobust)
library(rddensity)
library(sf)
source(file.path(syntaxpath, "functions.R"))


# ---- 4. Data ----

resimulate <- FALSE   # TRUE rebuilds raw_data with 1_simulate_data.R instead of using zipped_data
rezip      <- FALSE   # TRUE rewrites zipped_data from raw_data and gen_datasets after the run

# **Unzip the shared data
# Each zip holds paths relative to classpath; a zip is skipped once its files are there.
for (z in list.files(zippath, "\\.zip$", full.names = TRUE)) {
	if (!all(file.exists(file.path(classpath, unzip(z, list = TRUE)$Name)))) unzip(z, exdir = classpath)
}
dir.create(gendatapath, showWarnings = FALSE)
dir.create(logfilepath, showWarnings = FALSE)
dir.create(tabsfigspath, showWarnings = FALSE)


# ---- 5. Run ----

run_script <- function(file) {
	sink(file.path(logfilepath, sub("\\.R$", ".log", file)), split = TRUE)
	on.exit(sink())
	cat("Run on", format(Sys.time()), "\n\n")
	source(file.path(syntaxpath, file), echo = TRUE, max.deparse.length = 300, spaced = TRUE, encoding = "UTF-8")
}

if (resimulate | length(list.files(file.path(rawdatapath, "card_trips"))) == 0) run_script("1_simulate_data.R")
run_script("2_clean.R")
run_script("3_rd_analysis.R")


# **Zip the data for GitHub
# One zip per month keeps each file under GitHub's 100 MB limit.
if (rezip) {
	dir.create(zippath, showWarnings = FALSE)
	old_wd <- setwd(classpath)
	for (f in list.files("raw_data/card_trips", full.names = TRUE)) {
		zip(file.path(zippath, sub("\\.csv\\.gz$", ".zip", basename(f))), f, flags = "-q -X -0")
	}
	zip(file.path(zippath, "applications.zip"), c("raw_data/applications.csv", "raw_data/data_problems_injected.csv"), flags = "-q -X -9")
	zip(file.path(zippath, "gen_datasets.zip"), list.files("gen_datasets", full.names = TRUE), flags = "-q -X -0")
	setwd(old_wd)
}


# ---- 6. Dashboard ----

publish_dashboard <- FALSE   # TRUE republishes the dashboard on shinyapps.io

if (interactive()) shiny::runApp(dashboardpath, launch.browser = TRUE)

# **Publish to shinyapps.io
# shinyapps.io only takes the app's own folder, so the app and the files it reads go into one bundle.
if (publish_dashboard) {
	bundle <- file.path(tempdir(), "brt-social-fare")
	dir.create(file.path(bundle, "syntax"), recursive = TRUE, showWarnings = FALSE)
	dir.create(file.path(bundle, "gen_datasets"), showWarnings = FALSE)
	dir.create(file.path(bundle, "raw_data"), showWarnings = FALSE)
	writeLines(gsub("../", "", readLines(file.path(dashboardpath, "app.R"), encoding = "UTF-8"), fixed = TRUE),
		file.path(bundle, "app.R"), useBytes = TRUE)
	file.copy(file.path(syntaxpath, "functions.R"), file.path(bundle, "syntax"), overwrite = TRUE)
	file.copy(file.path(gendatapath, "dashboard_inputs.rds"), file.path(bundle, "gen_datasets"), overwrite = TRUE)
	file.copy(file.path(rawdatapath, "stations.csv"), file.path(bundle, "raw_data"), overwrite = TRUE)
	rsconnect::deployApp(bundle, appName = "brt-social-fare", account = "calvinpan", forceUpdate = TRUE, launch.browser = FALSE)
}
