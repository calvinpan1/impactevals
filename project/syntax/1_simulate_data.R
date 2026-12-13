# TITLE:      1_simulate_data.R
# PURPOSE:    Makes placeholder application and card data with the structure I expect from CETUD,
#             including the data problems 2_clean.R has to fix.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: raw_data/stations.csv; dates, cutoff_age and corridor_km from 0_master.R
# PRODUCES:   raw_data/applications.csv, raw_data/card_trips/card_trips_YYYY-MM.csv.gz, raw_data/data_problems_injected.csv,
#             gen_datasets/sim_truth.rds
# CONTENTS:   1. Assumptions
#             2. Stations
#             3. Riders
#             4. Applications
#             5. Trips and data problems, one file per month
#             6. Applications and their data problems
#             7. Save


# ---- 1. Assumptions ----

set.seed(20270115)

# **Scale
# At today's ridership the RD has too few students near 25 to detect the effects in the literature
# (3_rd_analysis.R, section 9). I simulate ten times the riders and keep every share the same.
scale_riders              <- 10
share_nonrnu_in_card_data <- 0.05   # CETUD shares every RNU cardholder and a 1 in 20 random sample of the rest

# **Riders
n_riders            <- 100000 * scale_riders   # 100,000 riders today; Mbodji (2025) reports about 60,000 passengers a weekday in mid-2025
share_rnu           <- 0.20     # share of riders on the RNU poverty registry
share_id_linked     <- 0.20     # guess: share with a registered card before the social fare; no published figure
id_link_freq_slope  <- 0.8      # frequent riders are likelier to hold a registered card, since monthly passes need one
age_min_cni         <- 15       # national ID cards start at 15 (unverified)
age_max_triangle    <- 82       # a density falling in a straight line from 0 to 82 has median 24 and mean 27,
                                # the figures ANSD (2026) reports for Dakar region in RGPH-5

# **Categories
student_share_young <- 0.40     # share of riders 15 to 19 who are students
student_share_old   <- 0.02     # share from age 32 on; the share falls in a straight line from 19 to 32,
                                # smoothly through 25, so students over 25 exist but are ineligible
share_female_head   <- 0.15     # of women 18 and older
share_unemployed    <- 0.12     # of people 18 to 59
share_disabled      <- 0.03

# **Applications
n_approved                  <- 4000 * scale_riders   # January 2027 approval round; 4% of riders
n_approved_under25          <- 1000 * scale_riders
n_approved_60plus           <- 1200 * scale_riders   # the rest of the over-25 approvals come from the other categories
share_rejected              <- 0.20   # of applicants
share_processing            <- 0.10
share_applicants_prior_card <- 0.80   # guess: early applicants are mostly frequent riders who already hold a registered card
share_approved_ineligible   <- 0.03   # CETUD approves some people who don't qualify (Gueye, personal communication, 21 October 2026)
share_students_approved_under25 <- 0.90   # student applicants under 25; the rest are rejected for documents or still processing
share_students_approved_over25  <- 0.05   # student applicants 25 and over, approved by mistake
age_max_student_applicant       <- 35     # RNU students up to 35 apply, at the same rate on both sides of 25
share_pickup_first2w        <- 0.70   # approved who start using the card in its first two weeks
mean_late_delay_days        <- 21     # mean extra delay for the rest
share_never_ride            <- 0.05   # approved, but no social fare trip by the end of April

# **Ridership
base_weekly_trips_median <- 3.36 * 0.30 * 0.80 * 7   # EMTASUD 2015: 3.36 trips a person a day, 30% motorized,
                                                     # 80% of motorized trips by public transport: 5.6 a week
sd_log_frequency      <- 0.6
age_slope_frequency   <- -0.01   # younger riders ride a little more
sd_log_drift          <- 0.12    # each rider's ridership drifts up or down over the twelve months
date_holiday_start    <- as.IDate("2026-07-01")
date_holiday_end      <- as.IDate("2026-09-30")
student_holiday_factor <- 0.6
dow_factor            <- c(Sun = 0.45, Mon = 1.15, Tue = 1.15, Wed = 1.15, Thu = 1.15, Fri = 1.15, Sat = 0.8)
share_commute_trips   <- 0.75    # first two trips of the day go home to main destination and back
share_social_trips_on_new_card <- 0.90   # approved riders with an old registered card still use it sometimes

# **Fare response
fare_discount     <- 0.50
elasticity_week1  <- -0.57   # Guzman, Gomez and Moncada (2020), TransMilenio, one week after a fare change
elasticity_month1 <- -0.41   # same paper, one month after; no estimate exists for an African BRT
# Trips multiply by (1 - fare_discount)^elasticity: 48% more in week 1, falling to 33% more from week 4.

# **Travel
end_to_end_min     <- 45     # CETUD (2025): 45 minutes from Préfecture de Guédiawaye to Petersen
station_access_min <- 4      # entry tap to boarding plus alighting to exit tap
sd_travel_min      <- 3

# **Origins and destinations
# No station-level boardings are published, and Google Maps lists no reviews for BRT stations.
# Attraction follows where jobs are: about 6 in 10 of the region's jobs are in the Dakar department,
# concentrated in Plateau (CNRS/PRODIG, 2026). Residential weights follow where the corridor's population lives.
station_weights <- data.table(
	station_id = c("papa_gueye_fall", "grande_mosquee", "place_de_la_nation", "dial_diop", "grand_dakar",
		"liberte_1", "sacre_coeur", "liberte_5", "liberte_6", "khar_yalla", "scat_urbam",
		"cardinal_hyacinthe_thiandoum", "grand_medine", "police_parcelles", "croisement_22", "parcelles",
		"ndingala", "golf_sud", "dalal_jam", "fith_mith", "golf_nord", "gueule_tapee", "prefecture_guediawaye"),
	residential = c(1, 2, 2, 3, 4, 3, 3, 3, 4, 4, 4, 4, 6, 6, 6, 8, 6, 6, 5, 5, 6, 5, 8),
	attraction  = c(22, 6, 8, 3, 4, 2, 5, 2, 4, 2, 2, 2, 5, 2, 2, 3, 1, 1, 4, 1, 1, 1, 3)
)

# **Data problems, as shares of rows
rate_duplicate_rows   <- 0.010
rate_missing_exit     <- 0.030
rate_same_station     <- 0.005
rate_station_variant  <- 0.080
rate_station_unknown  <- 0.001
rate_hour_no_zero     <- 0.020
rate_slash_format     <- 0.010
rate_missing_start    <- 0.003
rate_default_1970     <- 0.002
rate_end_before_start <- 0.005
rate_exit_next_day    <- 0.003
rate_missing_id       <- 0.002
rate_id_format        <- 0.010
rate_age_missing      <- 0.005
rate_age_implausible  <- 0.002
share_persons_age_off <- 0.010   # people whose age is 10 years off on 30% of their rows
rate_rnu_variant      <- 0.050
rate_social_variant   <- 0.050
rate_social_early     <- 0.001   # social fare flag on trips before cards worked
share_apps_duplicate  <- 0.030
share_apps_rnu_flip   <- 0.005
share_apps_cat_miss   <- 0.020
share_apps_id_format  <- 0.020


# ---- 2. Stations ----

stations <- fread(file.path(rawdatapath, "stations.csv"), encoding = "UTF-8")
stations <- merge(stations, station_weights, by = "station_id")
setorder(stations, station_order)
n_st <- nrow(stations)

dist <- station_distances(stations, corridor_km)
km_mat <- matrix(0, n_st, n_st)
km_mat[cbind(match(dist$from_id, stations$station_id), match(dist$to_id, stations$station_id))] <- dist$km


# ---- 3. Riders ----

riders <- data.table(person = seq_len(n_riders))
riders[, age_ref := age_max_triangle - (age_max_triangle - age_min_cni) * sqrt(1 - runif(.N))]
riders[, rnu := rbinom(.N, 1, share_rnu)]
riders[, female := rbinom(.N, 1, 0.5)]
riders[, z_freq := rnorm(.N)]
riders[, weekly_trips := base_weekly_trips_median * exp(sd_log_frequency * z_freq + age_slope_frequency * (age_ref - 35))]

alpha <- uniroot(function(a) mean(plogis(a + id_link_freq_slope * riders$z_freq)) - share_id_linked, c(-10, 10))$root
riders[, id_linked_prior := rbinom(.N, 1, plogis(alpha + id_link_freq_slope * z_freq))]

riders[, student := rbinom(.N, 1, student_share_young +
	(student_share_old - student_share_young) * pmin(pmax((age_ref - 19) / (32 - 19), 0), 1))]
riders[, female_head := female * (age_ref >= 18) * rbinom(.N, 1, share_female_head)]
riders[, unemployed := (age_ref >= 18 & age_ref < 60) * rbinom(.N, 1, share_unemployed)]
riders[, disabled := rbinom(.N, 1, share_disabled)]
riders[, eligible_cat := (student == 1 & age_ref < cutoff_age) | age_ref >= 60 | female_head == 1 |
	unemployed == 1 | disabled == 1]

riders[, home := sample.int(n_st, .N, TRUE, stations$residential)]
riders[, dest_main := sample.int(n_st, .N, TRUE, stations$attraction)]
for (i in 1:5) riders[dest_main == home, dest_main := sample.int(n_st, .N, TRUE, stations$attraction)]
riders[dest_main == home, dest_main := fifelse(home == 1L, 2L, 1L)]

riders[, id := sprintf("%08x%08x", sample.int(.Machine$integer.max, .N), sample.int(.Machine$integer.max, .N))]


# ---- 4. Applications ----

n_applicants <- round(n_approved / (1 - share_rejected - share_processing))
n_rejected   <- round(n_applicants * share_rejected)
n_processing <- n_applicants - n_approved - n_rejected
n_ineligible <- round(n_approved * share_approved_ineligible)

riders[, statut := NA_character_]
riders[, categorie := NA_character_]

# Applicants are drawn so that the share with a prior registered card matches share_applicants_prior_card.
draw <- function(pool, n) {
	n <- min(n, length(pool))
	prior <- riders$id_linked_prior[pool] == 1
	n_prior <- min(round(n * share_applicants_prior_card), sum(prior))
	c(pool[prior][sample.int(sum(prior), n_prior)], pool[!prior][sample.int(sum(!prior), n - n_prior)])
}
claimed_category <- function(n) sample(c("etudiant", "sans_emploi", "femme_chef_menage", "handicap"), n, TRUE)
own_category <- quote(fcase(student == 1 & age_ref < cutoff_age, "etudiant", age_ref >= 60, "plus_60",
	disabled == 1, "handicap", female_head == 1, "femme_chef_menage", default = "sans_emploi"))

# **Approved
# Only students lose eligibility at 25. RNU students apply at the same rate on both sides of 25, and CETUD
# approves 90% of student applicants under 25 and 5% of those 25 and over. The other categories are approved
# at the same rate at every age under 60. Approvals off the RNU make up the rest of the 4,000.
a <- draw(riders[rnu == 1 & age_ref >= 60, person], n_approved_60plus)
riders[a, `:=`(statut = "accepte", categorie = "plus_60")]

pool <- riders[is.na(statut) & rnu == 1 & age_ref < 60 & !(student == 1 & age_ref < age_max_student_applicant) &
	(female_head == 1 | unemployed == 1 | disabled == 1), person]
share_pool_under25 <- mean(riders$age_ref[pool] < cutoff_age)
n_other <- round((n_approved - n_approved_60plus - n_ineligible - n_approved_under25) / (1 - share_pool_under25))
a <- draw(pool, n_other)
riders[a, `:=`(statut = "accepte", categorie = eval(own_category))]

students <- riders[is.na(statut) & rnu == 1 & student == 1 & age_ref < age_max_student_applicant, person]
n_student_applicants_under25 <- (n_approved_under25 - riders[statut == "accepte" & age_ref < cutoff_age, .N]) /
	share_students_approved_under25
share_students_apply <- n_student_applicants_under25 / sum(riders$age_ref[students] < cutoff_age)
a <- draw(students, round(share_students_apply * length(students)))
u <- runif(length(a))
riders[a, categorie := "etudiant"]
riders[a, statut := fifelse(age_ref < cutoff_age,
	fcase(u < share_students_approved_under25, "accepte",
		u < (1 + share_students_approved_under25) / 2, "rejete", default = "en_cours"),
	fifelse(u < share_students_approved_over25, "accepte", "rejete"))]

a <- draw(riders[is.na(statut) & rnu == 0, person], max(n_approved - riders[statut == "accepte", .N], 0))
riders[a, `:=`(statut = "accepte", categorie = claimed_category(.N))]

# **Rejected
not_student <- quote(!(student == 1 & age_ref < age_max_student_applicant))
n_left <- max(n_rejected - riders[statut == "rejete", .N], 0)
a <- draw(riders[is.na(statut) & rnu == 0, person], round(n_left / 2))
riders[a, `:=`(statut = "rejete", categorie = claimed_category(.N))]
a <- draw(riders[is.na(statut) & rnu == 1 & eligible_cat == TRUE & eval(not_student), person],
	max(n_rejected - riders[statut == "rejete", .N], 0))
riders[a, `:=`(statut = "rejete", categorie = eval(own_category))]

# **Processing
a <- draw(riders[is.na(statut) & rnu == 1 & eligible_cat == TRUE & eval(not_student), person],
	max(n_processing - riders[statut == "en_cours", .N], 0))
riders[a, `:=`(statut = "en_cours", categorie = eval(own_category))]

# **Card start dates
acc <- riders[statut == "accepte", which = TRUE]
u <- runif(length(acc))
delay <- fifelse(u < share_pickup_first2w, runif(length(acc), 0, 14), 14 + rexp(length(acc), 1 / mean_late_delay_days))
delay[u >= 1 - share_never_ride] <- NA
riders[, card_start := as.IDate(NA)]
riders[acc, card_start := date_cards_start + as.integer(floor(delay))]
riders[card_start > date_trips_end, card_start := NA]
riders[, in_card_data := (id_linked_prior == 1 | !is.na(card_start)) & (rnu == 1 | runif(.N) < share_nonrnu_in_card_data)]


# ---- 5. Trips and data problems, one file per month ----

fmt_ts <- function(date, minute) {
	sprintf("%02d:%02d %02d%02d%04d", minute %/% 60L, minute %% 60L, mday(date), month(date), year(date))
}
recode <- function(x, map) {
	out <- x
	for (v in names(map)) {
		w <- which(x == v)
		out[w] <- sample(map[[v]], length(w), TRUE)
	}
	out
}
variants <- lapply(seq_len(n_st), function(s) {
	nm <- stations$station_name[s]
	c(nm, toupper(nm), stri_trans_general(nm, "Latin-ASCII"), paste0(stations$station_id[s], " "))
})
names(variants) <- stations$station_id
variants$papa_gueye_fall       <- c(variants$papa_gueye_fall, "Pape Gueye Fall", "Petersen")
variants$liberte_6             <- c(variants$liberte_6, "Liberte6")
variants$place_de_la_nation    <- c(variants$place_de_la_nation, "Pl. de la Nation")
variants$cardinal_hyacinthe_thiandoum <- c(variants$cardinal_hyacinthe_thiandoum, "Cardinal Thiandoum")
variants$prefecture_guediawaye <- c(variants$prefecture_guediawaye, "Prefecture Guediawaye")

cu <- riders[in_card_data == TRUE]
cu[, drift := exp(rnorm(.N, 0, sd_log_drift))]
age_off_people <- sample(cu$person, round(share_persons_age_off * nrow(cu)))
approved_people <- riders[statut == "accepte", person]
days <- seq(date_trips_start, date_trips_end, by = 1L)
span <- as.numeric(date_trips_end - date_trips_start)
trips_dir <- file.path(rawdatapath, "card_trips")
dir.create(trips_dir, showWarnings = FALSE)
injected <- list()
add_count <- function(name, n) injected[[name]] <<- sum(injected[[name]], n)
n_written <- 0

for (mo in unique(format(days, "%Y-%m"))) {

	# **Trips
	trip_list <- list()
	for (day in as.list(days[format(days, "%Y-%m") == mo])) {
		f_dow <- dow_factor[wday(day)]
		f_hol <- if (day >= date_holiday_start & day <= date_holiday_end) fifelse(cu$student == 1, student_holiday_factor, 1) else 1
		on_card <- !is.na(cu$card_start) & day >= cu$card_start
		wk <- as.numeric(day - cu$card_start) / 7
		eps <- fifelse(wk < 1, elasticity_week1,
			fifelse(wk < 4, elasticity_week1 + (elasticity_month1 - elasticity_week1) * (wk - 1) / 3, elasticity_month1))
		mult <- fifelse(on_card, (1 - fare_discount)^eps, 1)
		lam <- cu$weekly_trips / 7 * f_dow * f_hol * cu$drift^(as.numeric(day - date_trips_start) / span) * mult
		n <- rpois(nrow(cu), lam) * (cu$id_linked_prior == 1 | on_card)
		if (sum(n) == 0) next

		idx <- rep.int(seq_len(nrow(cu)), n)
		kk <- sequence(n[n > 0])
		m <- length(idx)
		h <- cu$home[idx]
		d <- cu$dest_main[idx]
		commute <- runif(m) < share_commute_trips & kk <= 2
		orig <- fifelse(kk == 1L, h, d)
		dest <- fifelse(kk == 1L, d, h)
		r <- !commute
		orig[r] <- fifelse(runif(sum(r)) < 0.5, h[r], sample.int(n_st, sum(r), TRUE, stations$attraction))
		dest[r] <- sample.int(n_st, sum(r), TRUE, stations$attraction)
		same <- orig == dest
		dest[same] <- sample.int(n_st, sum(same), TRUE, stations$attraction)
		same <- orig == dest
		dest[same] <- fifelse(orig[same] == 1L, 2L, 1L)

		start <- fifelse(kk == 1L, rnorm(m, 450, 60), fifelse(kk == 2L, rnorm(m, 1050, 75), runif(m, 540, 1260)))
		start <- as.integer(pmin(pmax(round(start), 330), 1380))
		travel <- as.integer(pmax(3, round(end_to_end_min * km_mat[cbind(orig, dest)] / corridor_km +
			station_access_min + rnorm(m, 0, sd_travel_min))))
		social <- on_card[idx] & (cu$id_linked_prior[idx] == 0 | runif(m) < share_social_trips_on_new_card)

		trip_list[[length(trip_list) + 1]] <- data.table(row = idx, date = day, start, travel, orig, dest, social)
	}
	trips <- rbindlist(trip_list)
	rm(trip_list)
	trips[, end_abs := start + travel]
	trips[, end_date := date + end_abs %/% 1440L]
	trips[, end_min := end_abs %% 1440L]

	raw <- trips[, .(
		id_national_hash      = cu$id[row],
		age                   = sprintf("%.1f", cu$age_ref[row] - as.numeric(date_age_ref - date) / 365.25),
		rnu_statut            = as.character(cu$rnu[row]),
		carte_tarif_social    = fifelse(social, "TRUE", "FALSE"),
		commence_trajet       = stations$station_id[orig],
		fin_trajet            = stations$station_id[dest],
		temps_commence_trajet = fmt_ts(date, start),
		temps_fin_trajet      = fmt_ts(end_date, end_min),
		.person = cu$person[row], .date = date, .start = start
	)]
	rm(trips)
	n0 <- nrow(raw)
	pick <- function(rate) sample.int(n0, round(rate * n0))

	# **Data problems: exit taps
	i <- pick(rate_missing_exit)
	raw[i, `:=`(fin_trajet = "", temps_fin_trajet = "")]
	add_count("missing_exit_tap", length(i))

	i <- pick(rate_same_station)
	raw[i, fin_trajet := commence_trajet]
	add_count("same_station_in_out", length(i))

	i <- pick(rate_end_before_start)
	raw[i, c("temps_commence_trajet", "temps_fin_trajet") := .(temps_fin_trajet, temps_commence_trajet)]
	add_count("exit_before_entry", length(i))

	i <- pick(rate_exit_next_day)
	raw[i, temps_fin_trajet := fmt_ts(.date + 1L, sample(360:600, .N, TRUE))]
	add_count("exit_next_day", length(i))

	# **Data problems: station names
	for (col in c("commence_trajet", "fin_trajet")) {
		i <- pick(rate_station_variant)
		i <- i[raw[[col]][i] != ""]
		set(raw, i, col, recode(raw[[col]][i], variants))
		add_count(paste0("station_spelling_", col), length(i))
		i <- pick(rate_station_unknown)
		set(raw, i, col, sample(c("statoin_inconnue", "liberte_99", "XXX"), length(i), TRUE))
		add_count(paste0("station_unknown_", col), length(i))
	}

	# **Data problems: timestamps
	i <- pick(rate_hour_no_zero)
	raw[i, temps_commence_trajet := sub("^0", "", temps_commence_trajet)]
	add_count("hour_without_leading_zero", length(i))

	i <- pick(rate_slash_format)
	raw[i, temps_commence_trajet := sprintf("%02d/%02d/%04d %02d:%02d", mday(.date), month(.date), year(.date),
		.start %/% 60L, .start %% 60L)]
	add_count("date_with_slashes", length(i))

	i <- pick(rate_missing_start)
	raw[i, temps_commence_trajet := ""]
	add_count("missing_entry_time", length(i))

	i <- pick(rate_default_1970)
	raw[i, `:=`(temps_commence_trajet = "00:00 01011970", temps_fin_trajet = "00:00 01011970")]
	add_count("default_date_1970", length(i))

	# **Data problems: IDs, age, RNU and social fare flag
	i <- pick(rate_missing_id)
	raw[i, id_national_hash := ""]
	add_count("missing_id", length(i))

	i <- pick(rate_id_format)
	raw[i, id_national_hash := paste0(" ", toupper(id_national_hash))]
	add_count("id_case_or_space", length(i))

	i <- pick(rate_age_missing)
	raw[i, age := ""]
	add_count("age_missing", length(i))

	i <- pick(rate_age_implausible)
	raw[i, age := sample(c("0", "199", "-3"), .N, TRUE)]
	add_count("age_implausible", length(i))

	i <- raw[.person %in% age_off_people & age != "", which = TRUE]
	i <- i[runif(length(i)) < 0.3]
	raw[i, age := sprintf("%.1f", as.numeric(age) + 10)]
	add_count("age_off_by_10_years", length(i))

	i <- pick(rate_rnu_variant)
	raw[i, rnu_statut := recode(rnu_statut, list(`1` = c("oui", "Oui", "TRUE", "1.0"), `0` = c("non", "Non", "FALSE", "0.0")))]
	add_count("rnu_coding", length(i))

	i <- pick(rate_social_variant)
	raw[i, carte_tarif_social := recode(carte_tarif_social, list(`TRUE` = c("1", "oui", "VRAI"), `FALSE` = c("0", "non", "FAUX")))]
	add_count("social_flag_coding", length(i))

	i <- raw[.person %in% approved_people & .date < date_cards_start, which = TRUE]
	i <- i[runif(length(i)) < rate_social_early * 20]
	raw[i, carte_tarif_social := "TRUE"]
	add_count("social_flag_before_cards", length(i))

	# **Data problems: duplicate rows
	i <- pick(rate_duplicate_rows)
	raw <- rbind(raw, raw[i])
	add_count("duplicate_rows", length(i))

	# **Write the month
	raw <- raw[sample.int(.N)]
	raw[, c(".person", ".date", ".start") := NULL]
	fwrite(raw, file.path(trips_dir, paste0("card_trips_", mo, ".csv.gz")), compress = "gzip")
	n_written <- n_written + nrow(raw)
	rm(raw)
	gc()
	cat(mo, "written\n")
}


# ---- 6. Applications and their data problems ----

apps <- riders[!is.na(statut), .(
	id_national_hash  = id,
	rnu_statut        = as.character(rnu),
	age               = sprintf("%.1f", age_ref - runif(.N, 0, 0.35)),
	sexe              = fifelse(female == 1, "F", "M"),
	categorie,
	statut_de_demande = statut
)]

i <- sample.int(nrow(apps), round(share_apps_duplicate * nrow(apps)))
dups <- apps[i][, statut_de_demande := "rejete"]
apps <- rbind(apps, dups)
injected$apps_duplicate <- length(i)

i <- sample.int(nrow(apps), round(share_apps_rnu_flip * nrow(apps)))
apps[i, rnu_statut := fifelse(rnu_statut == "1", "0", "1")]
injected$apps_rnu_conflicts_with_card <- length(i)

i <- sample.int(nrow(apps), round(share_apps_cat_miss * nrow(apps)))
apps[i, categorie := ""]
injected$apps_category_missing <- length(i)

i <- sample.int(nrow(apps), round(share_apps_id_format * nrow(apps)))
apps[i, id_national_hash := paste0(toupper(id_national_hash), " ")]
injected$apps_id_case_or_space <- length(i)

apps[, statut_de_demande := recode(statut_de_demande, list(
	accepte = c("accepte", "accepte", "Accepté", "ACCEPTE", "accepted"),
	en_cours = c("en_cours", "En cours", "processing"),
	rejete = c("rejete", "Rejeté", "refusé", "REJETE")))]
apps[, categorie := recode(categorie, list(
	etudiant = c("etudiant", "Étudiant", "ETUDIANT ", "etudiante"),
	plus_60 = c("plus_60", "60+", "Plus de 60 ans"),
	femme_chef_menage = c("femme_chef_menage", "Femme chef de ménage"),
	sans_emploi = c("sans_emploi", "Sans emploi", "chomeur"),
	handicap = c("handicap", "Handicapé", "personne handicapée")))]
apps[, sexe := recode(sexe, list(F = c("F", "F", "Femme", "f"), M = c("M", "M", "Homme", "m")))]
apps[, rnu_statut := recode(rnu_statut, list(`1` = c("1", "1", "oui"), `0` = c("0", "0", "non")))]
injected$apps_without_card_data <- riders[!is.na(statut) & in_card_data == FALSE, .N]


# ---- 7. Save ----

apps <- apps[sample.int(.N)]
fwrite(apps, file.path(rawdatapath, "applications.csv"), bom = TRUE)
fwrite(data.table(problem = names(injected), rows = unlist(injected)), file.path(rawdatapath, "data_problems_injected.csv"))
saveRDS(riders[in_card_data == TRUE | !is.na(statut), .(id, age_ref, rnu, student, id_linked_prior, statut, card_start, in_card_data)],
	file.path(gendatapath, "sim_truth.rds"))

cat("Trips written:", n_written, "\nApplications written:", nrow(apps), "\n")
