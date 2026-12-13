# TITLE:      2_clean.R
# PURPOSE:    Cleans the application and card data, joins them, and builds one row per person and
#             one row per person-month with every outcome.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: raw_data/applications.csv, raw_data/card_trips/card_trips_YYYY-MM.csv.gz, raw_data/stations.csv
# PRODUCES:   gen_datasets/persons.rds, gen_datasets/person_month.rds, gen_datasets/od_social.rds,
#             gen_datasets/station_distances.csv, tabsfigs/cleaning_log.csv
# CONTENTS:   1. Load
#             2. Cleaning helpers
#             3. Applications
#             4. Trips
#             5. Persons
#             6. Outcomes by period
#             7. Outcomes by month
#             8. Social fare trips for the map
#             9. Save


# ---- 1. Load ----

stations <- fread(file.path(rawdatapath, "stations.csv"), encoding = "UTF-8")
apps  <- fread(file.path(rawdatapath, "applications.csv"), colClasses = "character", encoding = "UTF-8")
trip_files <- list.files(file.path(rawdatapath, "card_trips"), pattern = "\\.csv\\.gz$", full.names = TRUE)

dist <- station_distances(stations, corridor_km)
fwrite(dist, file.path(gendatapath, "station_distances.csv"))

cleaning_log <- data.table(step = character(), rows = integer())
# Counts add up across the monthly trip files.
log_step <- function(step, n) {
	if (step %in% cleaning_log$step) {
		cleaning_log[cleaning_log$step == step, rows := rows + as.integer(n)]
	} else {
		cleaning_log <<- rbind(cleaning_log, data.table(step = step, rows = as.integer(n)))
	}
}
log_step("Applications: rows read", nrow(apps))


# ---- 2. Cleaning helpers ----

to_ascii <- function(x) tolower(stri_trans_general(trimws(x), "Latin-ASCII"))

clean_id <- function(x) {
	x <- tolower(trimws(x))
	x[is.na(x) | x == ""] <- NA_character_
	x
}

clean_yes_no <- function(x) {
	s <- to_ascii(x)
	fcase(s %in% c("1", "1.0", "oui", "true", "vrai", "yes"), 1L,
		s %in% c("0", "0.0", "non", "false", "faux", "no"), 0L)
}

station_aliases <- c(pape_gueye_fall = "papa_gueye_fall", petersen = "papa_gueye_fall",
	liberte6 = "liberte_6", pl_de_la_nation = "place_de_la_nation",
	cardinal_thiandoum = "cardinal_hyacinthe_thiandoum", prefecture_de_guediawaye = "prefecture_guediawaye")

clean_station <- function(x) {
	u <- unique(x)
	s <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", to_ascii(u)))
	s <- ifelse(s %in% names(station_aliases), station_aliases[s], s)
	s[!s %in% stations$station_id] <- NA_character_
	s[match(x, u)]
}

# Reads "hh:mm ddmmyyyy", "h:mm ddmmyyyy" and "dd/mm/yyyy hh:mm". Returns the date and minute of the day.
parse_time <- function(x) {
	x <- trimws(x)
	a <- grepl("^[0-9]{1,2}:[0-9]{2} [0-9]{8}$", x)
	b <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4} [0-9]{1,2}:[0-9]{2}$", x)
	x[a & nchar(x) == 13] <- paste0("0", x[a & nchar(x) == 13])
	x[b & nchar(x) == 15] <- sub(" ", " 0", x[b & nchar(x) == 15])
	hh <- as.integer(fifelse(a, substr(x, 1, 2), fifelse(b, substr(x, 12, 13), NA_character_)))
	mi <- as.integer(fifelse(a, substr(x, 4, 5), fifelse(b, substr(x, 15, 16), NA_character_)))
	ymd <- fifelse(a, paste(substr(x, 11, 14), substr(x, 9, 10), substr(x, 7, 8), sep = "-"),
		fifelse(b, paste(substr(x, 7, 10), substr(x, 4, 5), substr(x, 1, 2), sep = "-"), NA_character_))
	u <- unique(ymd)
	date <- as.IDate(as.Date(u, format = "%Y-%m-%d"))[match(ymd, u)]
	minute <- hh * 60L + mi
	minute[is.na(hh) | hh > 23 | mi > 59] <- NA_integer_
	list(date, minute)
}


# ---- 3. Applications ----

apps[, id := clean_id(id_national_hash)]
log_step("Applications: missing ID, dropped", apps[is.na(id), .N])
apps <- apps[!is.na(id)]

apps[, statut := fcase(grepl("^accept", to_ascii(statut_de_demande)), "accepte",
	grepl("^(en.?cours|process)", to_ascii(statut_de_demande)), "en_cours",
	grepl("^(rejet|refus)", to_ascii(statut_de_demande)), "rejete")]
log_step("Applications: status unreadable", apps[is.na(statut), .N])

apps[, cat_raw := to_ascii(categorie)]
apps[, categorie := fcase(grepl("^etudiant", cat_raw), "etudiant",
	grepl("60", cat_raw), "plus_60",
	grepl("chef", cat_raw), "femme_chef_menage",
	grepl("emploi|chomeur", cat_raw), "sans_emploi",
	grepl("handicap", cat_raw), "handicap")]
log_step("Applications: category missing or unreadable, set to inconnue", apps[is.na(categorie), .N])
apps[is.na(categorie), categorie := "inconnue"]

apps[, rnu_app := clean_yes_no(rnu_statut)]
apps[, sexe := fcase(grepl("^(f)", to_ascii(sexe)), "F", grepl("^(m|h)", to_ascii(sexe)), "M")]
apps[, age_app := suppressWarnings(as.numeric(age))]
apps[age_app < 10 | age_app > 100, age_app := NA]

# A person who applied twice keeps their most advanced status.
apps[, status_rank := match(statut, c("accepte", "en_cours", "rejete"))]
setorder(apps, id, status_rank, na.last = TRUE)
log_step("Applications: repeat applications by the same person, kept the most advanced status", apps[duplicated(id), .N])
apps <- apps[!duplicated(id), .(id, statut, categorie, sexe, rnu_app, age_app)]


# ---- 4. Trips ----

# Each monthly file is cleaned on its own, which keeps memory and temporary disk space low.
clean_trips <- function(trips) {
	log_step("Trips: rows read", nrow(trips))
	n_before <- nrow(trips)
	trips <- unique(trips)
	log_step("Trips: exact duplicate rows, dropped", n_before - nrow(trips))

	trips[, id := clean_id(id_national_hash)]
	log_step("Trips: missing ID, dropped", trips[is.na(id), .N])
	trips <- trips[!is.na(id)]
	trips[, id_national_hash := NULL]

	# **Stations
	trips[, orig := clean_station(commence_trajet)]
	trips[, dest := clean_station(fin_trajet)]
	log_step("Trips: entry station unknown, set to missing", trips[is.na(orig) & commence_trajet != "", .N])
	log_step("Trips: exit station unknown, set to missing", trips[is.na(dest) & fin_trajet != "", .N])
	log_step("Trips: no exit tap", trips[fin_trajet == "" | temps_fin_trajet == "", .N])
	trips[, c("commence_trajet", "fin_trajet") := NULL]

	# **Times
	trips[, c("start_date", "start_min") := parse_time(temps_commence_trajet)]
	trips[, c("end_date", "end_min") := parse_time(temps_fin_trajet)]
	log_step("Trips: entry time missing or unreadable, dropped", trips[is.na(start_date) | is.na(start_min), .N])
	trips <- trips[!is.na(start_date) & !is.na(start_min)]
	log_step("Trips: dated outside the data window, dropped",
		trips[start_date < date_trips_start | start_date > date_trips_end, .N])
	trips <- trips[start_date >= date_trips_start & start_date <= date_trips_end]
	trips[, c("temps_commence_trajet", "temps_fin_trajet") := NULL]

	trips[, dur_min := (as.integer(end_date) - as.integer(start_date)) * 1440L + end_min - start_min]
	log_step("Trips: exit time before entry time, duration set to missing", trips[dur_min < 0, .N])
	trips[dur_min < 0, dur_min := NA]
	log_step("Trips: over 3 hours between taps, exit treated as missing", trips[dur_min > max_trip_min, .N])
	trips[dur_min > max_trip_min, `:=`(dest = NA, dur_min = NA)]
	trips[is.na(dest), dur_min := NA]

	log_step("Trips: entry and exit at the same station, dropped", trips[orig == dest, .N])
	trips <- trips[is.na(orig) | is.na(dest) | orig != dest]

	trips[dist, km := i.km, on = .(orig = from_id, dest = to_id)]

	# **Social fare flag
	trips[, social := clean_yes_no(carte_tarif_social)]
	log_step("Trips: social fare flag unreadable, set to 0", trips[is.na(social), .N])
	trips[is.na(social), social := 0L]
	log_step("Trips: social fare flag before cards worked, set to 0", trips[social == 1 & start_date < date_cards_start, .N])
	trips[social == 1 & start_date < date_cards_start, social := 0L]
	trips[, carte_tarif_social := NULL]

	# **Age and RNU
	trips[, age_row := suppressWarnings(as.numeric(age))]
	log_step("Trips: age missing or implausible, set to missing", trips[is.na(age_row) | age_row < 10 | age_row > 100, .N])
	trips[age_row < 10 | age_row > 100, age_row := NA]
	trips[, age_at_ref := age_row + as.numeric(date_age_ref - start_date) / 365.25]
	trips[, rnu_row := clean_yes_no(rnu_statut)]
	log_step("Trips: RNU status unreadable", trips[is.na(rnu_row), .N])
	trips[, c("age", "rnu_statut", "age_row") := NULL]

	trips[, period := fcase(start_date < date_announcement, "pre",
		start_date >= date_cards_start, "post", default = "between")]
	trips[, month := format(start_date, "%Y-%m")]
	trips[, c("start_min", "end_date", "end_min") := NULL]
	trips[]
}

trips <- rbindlist(lapply(trip_files, function(f) {
	cat("Cleaning", basename(f), "\n")
	clean_trips(fread(f, colClasses = "character", encoding = "UTF-8"))
}))
gc()


# ---- 5. Persons ----

persons <- trips[, .(
	age_card = median(age_at_ref, na.rm = TRUE),
	age_spread = diff(range(age_at_ref, na.rm = TRUE)),
	rnu_card = as.integer(mean(rnu_row, na.rm = TRUE) >= 0.5),
	first_trip = min(start_date),
	social_post = as.integer(any(social == 1 & period == "post"))
), by = id]
log_step("Persons: ages that disagree by over a year across rows, used the median", persons[age_spread > 1, .N])

# Origin station: the station where the rider most often tapped in before the announcement.
origin <- trips[period == "pre" & !is.na(orig), .N, by = .(id, orig)][order(id, -N)][!duplicated(id), .(id, origin = orig)]
persons[origin, origin := i.origin, on = "id"]

log_step("Applications: applicant has no registered card trips, not in the analysis", apps[!id %in% persons$id, .N])
persons <- merge(persons, apps, by = "id", all.x = TRUE)
persons[is.na(statut), `:=`(statut = "non_demandeur", categorie = "non_demandeur")]

log_step("Persons: RNU status differs between application and card data, used the application",
	persons[!is.na(rnu_app) & !is.na(rnu_card) & rnu_app != rnu_card, .N])
persons[, rnu := fifelse(!is.na(rnu_app), rnu_app, rnu_card)]
persons[, age := fifelse(!is.na(age_card), age_card, age_app)]
log_step("Persons: no usable age, dropped", persons[is.na(age), .N])
persons <- persons[!is.na(age)]

persons[, treated := as.integer(statut == "accepte" | social_post == 1)]
persons[, has_pre_card := as.integer(first_trip < date_announcement)]
persons[is.na(origin), origin := "none"]


# ---- 6. Outcomes by period ----

weeks <- c(pre = as.numeric(date_announcement - date_trips_start) / 7,
	post = as.numeric(date_trips_end - date_cards_start + 1L) / 7)

summarise_trips <- function(d) d[, .(
	n_trips = .N,
	avg_km = mean(km, na.rm = TRUE),
	avg_min = mean(dur_min, na.rm = TRUE),
	n_to_pgf = sum(dest == "papa_gueye_fall", na.rm = TRUE),
	n_from_pgf = sum(orig == "papa_gueye_fall", na.rm = TRUE),
	n_to_downtown = sum(dest %in% downtown_ids),
	n_from_downtown = sum(orig %in% downtown_ids)
), by = c("id", intersect(c("period", "month"), names(d)))]

per <- summarise_trips(trips[period != "between", .(id, period, km, dur_min, orig, dest)])
per <- per[CJ(id = persons$id, period = c("pre", "post")), on = .(id, period)]
for (v in c("n_trips", "n_to_pgf", "n_from_pgf", "n_to_downtown", "n_from_downtown")) set(per, which(is.na(per[[v]])), v, 0L)
for (v in c("avg_km", "avg_min")) set(per, which(is.nan(per[[v]])), v, NA_real_)

per[, w := weeks[period]]
per[, `:=`(
	trips_week = n_trips / w,
	km_week = fifelse(n_trips == 0, 0, avg_km * n_trips / w),
	to_pgf = n_to_pgf / w,
	from_pgf = n_from_pgf / w,
	to_downtown = n_to_downtown / w,
	from_downtown = n_from_downtown / w
)]

outcomes <- outcome_info$outcome
wide <- dcast(per, id ~ period, value.var = outcomes)
persons <- merge(persons, wide, by = "id", all.x = TRUE)

# No registered card before the announcement means no "before" to compare against.
for (o in outcomes) {
	set(persons, which(persons$has_pre_card == 0), paste0(o, "_pre"), NA_real_)
	set(persons, j = paste0("d_", o), value = persons[[paste0(o, "_post")]] - persons[[paste0(o, "_pre")]])
}


# ---- 7. Outcomes by month ----

months <- format(seq(as.Date(date_trips_start), as.Date(date_trips_end), by = "month"), "%Y-%m")
days_in_window <- trips[, .(days = uniqueN(start_date)), by = month][match(months, month), days]
weeks_month <- setNames(days_in_window / 7, months)

pm <- summarise_trips(trips[, .(id, month, km, dur_min, orig, dest)])
keep_ids <- persons[has_pre_card == 1, id]
pm <- pm[CJ(id = keep_ids, month = months), on = .(id, month)]
for (v in c("n_trips", "n_to_pgf", "n_from_pgf", "n_to_downtown", "n_from_downtown")) set(pm, which(is.na(pm[[v]])), v, 0L)
for (v in c("avg_km", "avg_min")) set(pm, which(is.nan(pm[[v]])), v, NA_real_)
pm[, w := weeks_month[month]]
pm[, `:=`(
	trips_week = n_trips / w,
	km_week = fifelse(n_trips == 0, 0, avg_km * n_trips / w),
	to_pgf = n_to_pgf / w,
	from_pgf = n_from_pgf / w,
	to_downtown = n_to_downtown / w,
	from_downtown = n_from_downtown / w
)]
pm <- pm[, c("id", "month", outcomes), with = FALSE]


# ---- 8. Social fare trips for the map ----

st <- trips[social == 1 & period == "post"]
od_social <- list(
	from  = st[!is.na(orig), .(riders = uniqueN(id), trips = .N), by = .(station_id = orig)],
	to    = st[!is.na(dest), .(riders = uniqueN(id), trips = .N), by = .(station_id = dest)],
	pairs = st[!is.na(orig) & !is.na(dest), .(riders = uniqueN(id), trips = .N), by = .(from_id = orig, to_id = dest)]
)
rm(st)


# ---- 9. Save ----

saveRDS(persons, file.path(gendatapath, "persons.rds"))
saveRDS(pm, file.path(gendatapath, "person_month.rds"))
saveRDS(od_social, file.path(gendatapath, "od_social.rds"))
log_step("Persons: in card data", nrow(persons))
log_step("Persons: RNU with a registered card before the announcement (RD sample)", persons[rnu == 1 & has_pre_card == 1, .N])
fwrite(cleaning_log, file.path(tabsfigspath, "cleaning_log.csv"))
print(cleaning_log)
