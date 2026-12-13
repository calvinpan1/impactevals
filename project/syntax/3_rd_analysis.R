# TITLE:      3_rd_analysis.R
# PURPOSE:    Fuzzy RD of the social fare at age 25, with and without origin station fixed effects:
#             validity checks, main estimates, balance, placebos, bandwidths and monthly estimates.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: gen_datasets/persons.rds, gen_datasets/person_month.rds, gen_datasets/od_social.rds,
#             raw_data/stations.csv
# PRODUCES:   tabsfigs/tab_*.csv and .tex, tabsfigs/fig_*.png, gen_datasets/dashboard_inputs.rds
# CONTENTS:   1. Samples
#             2. Validity checks
#             3. Main estimates
#             4. Balance
#             5. Placebo cutoffs
#             6. Bandwidth sensitivity
#             7. Estimates by month
#             8. Selection at the cutoff
#             9. Sample size needed
#             10. Tables
#             11. Figures
#             12. Dashboard inputs


# ---- 1. Samples ----

persons   <- readRDS(file.path(gendatapath, "persons.rds"))
pm        <- readRDS(file.path(gendatapath, "person_month.rds"))
od_social <- readRDS(file.path(gendatapath, "od_social.rds"))
stations  <- fread(file.path(rawdatapath, "stations.csv"), encoding = "UTF-8")

# Running variable: years below 25, so the eligible side is on the right of zero.
persons[, rv := cutoff_age - age]

# **RD sample: RNU riders who applied as students and had a registered card before the announcement
# Only students lose eligibility at 25, so this is where approval jumps.
rd <- persons[rnu == 1 & has_pre_card == 1 & categorie == "etudiant"]
# Stations with fewer than 30 riders in the sample are pooled, so each fixed effect has enough riders.
rd[, origin_group := fifelse(origin %in% rd[, .N, by = origin][N >= 30, origin], origin, "pooled")]
origin_fe <- model.matrix(~ origin_group, rd)[, -1]

# **Placebo sample: riders not on the RNU, who cannot get the social fare
nonrnu <- persons[rnu == 0 & has_pre_card == 1]

outcomes <- outcome_info$outcome
window <- 7   # ages shown in the RD graphs: 18 to 32

# Conventional estimate with the robust bias-corrected standard error and p-value
# (Calonico, Cattaneo and Titiunik, 2014).
tidy_rd <- function(fit) {
	if (is.null(fit)) return(data.table(coef = NA_real_, se = NA_real_, p = NA_real_, h = NA_real_, n = NA_real_, f = NA_real_))
	data.table(coef = fit$coef[1], se = fit$se[3], p = fit$pv[3], h = fit$bws[1, 1], n = sum(fit$N_h),
		f = if (is.null(fit$tau_T)) NA_real_ else (fit$tau_T[1] / fit$se_T[1])^2)
}
try_rd <- function(expr) tryCatch(expr, error = function(e) NULL)


# ---- 2. Validity checks ----

# **Density of age at the cutoff, riders before and after the social fare
riders_pre  <- persons[rnu == 1 & has_pre_card == 1]
riders_post <- persons[rnu == 1 & trips_week_post > 0]
dens_pre  <- rddensity(X = riders_pre$age, c = cutoff_age)
dens_post <- rddensity(X = riders_post$age, c = cutoff_age)
dens_rd   <- rddensity(X = rd$age, c = cutoff_age)

# **First stage: approved for the social fare
fs <- rdrobust(y = rd$treated, x = rd$rv, c = 0)

# **RNU status should not jump at 25 before the announcement
rnu_check <- rdrobust(y = persons[has_pre_card == 1, rnu], x = persons[has_pre_card == 1, rv], c = 0)

validity <- rbind(
	data.table(test = "density_pre", stat = dens_pre$test$t_jk, p = dens_pre$test$p_jk, n = nrow(riders_pre)),
	data.table(test = "density_post", stat = dens_post$test$t_jk, p = dens_post$test$p_jk, n = nrow(riders_post)),
	data.table(test = "density_sample", stat = dens_rd$test$t_jk, p = dens_rd$test$p_jk, n = nrow(rd)),
	data.table(test = "first_stage", stat = fs$coef[1], p = fs$pv[3], n = sum(fs$N_h)),
	data.table(test = "rnu_jump", stat = rnu_check$coef[1], p = rnu_check$pv[3], n = sum(rnu_check$N_h))
)
validity[, se := c(NA, NA, NA, fs$se[3], rnu_check$se[3])]
print(validity)


# ---- 3. Main estimates ----

main <- list()
plots <- list()
for (o in outcomes) {
	y <- rd[[paste0("d_", o)]]

	# **Fuzzy RD, no station fixed effects
	fit_nofe <- rdrobust(y = y, x = rd$rv, c = 0, fuzzy = rd$treated)

	# **Fuzzy RD, origin station fixed effects
	fit_fe <- try_rd(rdrobust(y = y, x = rd$rv, c = 0, fuzzy = rd$treated, covs = origin_fe))

	for (fe in c("no", "yes")) {
		fit <- if (fe == "no") fit_nofe else fit_fe
		est <- tidy_rd(fit)
		if (is.na(est$h)) est$h <- tidy_rd(fit_nofe)$h
		pre_mean <- mean(rd[age >= cutoff_age & age <= cutoff_age + est$h][[paste0(o, "_pre")]], na.rm = TRUE)
		# The graph with fixed effects shows the change net of each origin station's mean.
		y_plot <- if (fe == "no") y else {
			ok <- !is.na(y)
			out <- rep(NA_real_, length(y))
			out[ok] <- resid(lm(y[ok] ~ rd$origin_group[ok])) + mean(y[ok])
			out
		}
		pd <- rd_plot_data(rd$age, y_plot, cutoff_age, est$h, window)
		main[[paste(o, fe)]] <- cbind(data.table(outcome = o, fe = fe), est,
			pre_mean = pre_mean, itt = pd$jump, itt_pct = 100 * pd$jump / pre_mean,
			late_pct = 100 * est$coef / pre_mean)
		plots[[paste(o, fe)]] <- pd
	}
}
main <- rbindlist(main)
print(main)


# ---- 4. Balance ----

balance <- list()
for (o in outcomes) {
	h <- main[outcome == o & fe == "no", h]

	# **Reduced form on the level before the announcement
	fit_pre <- rdrobust(y = rd[[paste0(o, "_pre")]], x = rd$rv, c = 0, h = h)

	# **Reduced form on the level after cards started working
	fit_post <- rdrobust(y = rd[[paste0(o, "_post")]], x = rd$rv, c = 0, h = h)

	near <- rd[age >= cutoff_age & age <= cutoff_age + h]
	balance[[o]] <- data.table(outcome = o,
		mean_pre = mean(near[[paste0(o, "_pre")]], na.rm = TRUE), tidy_rd(fit_pre)[, .(coef_pre = coef, se_pre = se, p_pre = p)],
		mean_post = mean(near[[paste0(o, "_post")]], na.rm = TRUE), tidy_rd(fit_post)[, .(coef_post = coef, se_post = se, p_post = p)])
}
balance <- rbindlist(balance)


# ---- 5. Placebo cutoffs ----

placebo <- list()
below <- rd[age < cutoff_age]
above <- rd[age >= cutoff_age]
for (o in outcomes) {
	v <- paste0("d_", o)

	# **Reduced form at the real cutoff, 25
	fit_25 <- rdrobust(y = rd[[v]], x = rd$rv, c = 0)

	# **Reduced form at 24, everyone eligible on both sides
	fit_24 <- try_rd(rdrobust(y = below[[v]], x = 24 - below$age, c = 0))

	# **Reduced form at 26, no one eligible on either side
	fit_26 <- try_rd(rdrobust(y = above[[v]], x = 26 - above$age, c = 0))

	# **Reduced form at 25 for riders not on the RNU
	fit_nonrnu <- try_rd(rdrobust(y = nonrnu[[v]], x = nonrnu$rv, c = 0))

	placebo[[o]] <- rbind(
		cbind(data.table(outcome = o, spec = "cutoff_25"), tidy_rd(fit_25)),
		cbind(data.table(outcome = o, spec = "cutoff_24"), tidy_rd(fit_24)),
		cbind(data.table(outcome = o, spec = "cutoff_26"), tidy_rd(fit_26)),
		cbind(data.table(outcome = o, spec = "nonrnu_25"), tidy_rd(fit_nonrnu)))
}
placebo <- rbindlist(placebo)


# ---- 6. Bandwidth sensitivity ----

bw <- list()
for (o in outcomes) {
	y <- rd[[paste0("d_", o)]]
	h_star <- main[outcome == o & fe == "no", h]
	for (m in c(0.5, 0.75, 1, 1.25, 1.5, 2)) {

		# **Fuzzy RD at m times the optimal bandwidth, no station fixed effects
		fit_nofe <- try_rd(rdrobust(y = y, x = rd$rv, c = 0, fuzzy = rd$treated, h = m * h_star))

		# **Fuzzy RD at m times the optimal bandwidth, origin station fixed effects
		fit_fe <- try_rd(rdrobust(y = y, x = rd$rv, c = 0, fuzzy = rd$treated, h = m * h_star, covs = origin_fe))

		bw[[paste(o, m)]] <- rbind(
			cbind(data.table(outcome = o, mult = m, fe = "no"), tidy_rd(fit_nofe)),
			cbind(data.table(outcome = o, mult = m, fe = "yes"), tidy_rd(fit_fe)))
	}
}
bw <- rbindlist(bw)


# ---- 7. Estimates by month ----

# Outcome each month minus the same person's average before the announcement, at each outcome's optimal bandwidth.
months <- sort(unique(pm$month))
pm <- merge(pm, rd[, c("id", "rv", "treated", "origin_group", paste0(outcomes, "_pre")), with = FALSE], by = "id")
es <- list()
for (o in outcomes) {
	h <- main[outcome == o & fe == "no", h]
	for (mo in months) {
		d <- pm[month == mo]
		y <- d[[o]] - d[[paste0(o, "_pre")]]
		fe_m <- model.matrix(~ origin_group, d)[, -1]

		# **Fuzzy RD for one month, no station fixed effects
		fit_nofe <- try_rd(rdrobust(y = y, x = d$rv, c = 0, fuzzy = d$treated, h = h))

		# **Fuzzy RD for one month, origin station fixed effects
		fit_fe <- try_rd(rdrobust(y = y, x = d$rv, c = 0, fuzzy = d$treated, h = h, covs = fe_m))

		es[[paste(o, mo)]] <- rbind(
			cbind(data.table(outcome = o, month = mo, fe = "no"), tidy_rd(fit_nofe)),
			cbind(data.table(outcome = o, month = mo, fe = "yes"), tidy_rd(fit_fe)))
	}
}
es <- rbindlist(es)
month_index <- function(m) as.integer(substr(m, 1, 4)) * 12L + as.integer(substr(m, 6, 7))
es[, rel_approval := month_index(month) - month_index(format(date_approval, "%Y-%m"))]
es[, rel_announcement := month_index(month) - month_index(format(date_announcement, "%Y-%m"))]
es[, `:=`(lo = coef - 1.96 * se, hi = coef + 1.96 * se)]


# ---- 8. Selection at the cutoff ----

# The student-applicant sample assumes students over 25 apply as often as students under 25. Here I break
# that on purpose: half of the student applicants 25 and over never apply, chosen four different ways.
h_sel <- main[outcome == "trips_week" & fe == "no", h]
older <- rd[age >= cutoff_age]
set.seed(20270116)
dropped <- list(
	holds        = character(0),
	random       = sample(older$id, nrow(older) %/% 2),
	light_riders = older[order(trips_week_pre)][seq_len(.N %/% 2), id],
	riding_falls = older[order(d_trips_week)][seq_len(.N %/% 2), id],
	riding_rises = older[order(-d_trips_week)][seq_len(.N %/% 2), id]
)

selection <- list()
for (s in names(dropped)) {
	d <- rd[!id %in% dropped[[s]]]
	dens <- rddensity(X = d$age, c = cutoff_age)

	# **Fuzzy RD on the applicants who remain
	fit <- rdrobust(y = d$d_trips_week, x = d$rv, c = 0, fuzzy = d$treated, h = h_sel)

	# **Trimming bounds (Lee, 2009; Gerard, Rokkanen and Rothe, 2020): the density gap at 25 gives the share
	# of applicants under 25 with no counterpart over 25; dropping that share from the top or bottom of the
	# outcome gives the lowest and highest estimates consistent with the data.
	excess <- max(0, 1 - dens$hat$right / dens$hat$left)
	near <- d[age < cutoff_age & age >= cutoff_age - h_sel]
	k <- floor(excess * nrow(near))
	top <- near[order(-d_trips_week)][seq_len(k), id]
	bottom <- near[order(d_trips_week)][seq_len(k), id]
	d_lo <- d[!id %in% top]
	d_hi <- d[!id %in% bottom]
	fit_lo <- rdrobust(y = d_lo$d_trips_week, x = d_lo$rv, c = 0, fuzzy = d_lo$treated, h = h_sel)
	fit_hi <- rdrobust(y = d_hi$d_trips_week, x = d_hi$rv, c = 0, fuzzy = d_hi$treated, h = h_sel)

	selection[[s]] <- data.table(scenario = s, density_p = dens$test$p_jk, excess = excess,
		coef = fit$coef[1], se = fit$se[3], p = fit$pv[3], lower = fit_lo$coef[1], upper = fit_hi$coef[1])
}
selection <- rbindlist(selection)

# **Hedge: every RNU cardholder, applicant or not, so no one is selected on applying
all_rnu <- persons[rnu == 1 & has_pre_card == 1]
fit_all <- rdrobust(y = all_rnu$d_trips_week, x = all_rnu$rv, c = 0, fuzzy = all_rnu$treated)
selection <- rbind(selection, cbind(data.table(scenario = "all_rnu"), tidy_rd(fit_all)[, .(coef, se, p, f, n)]), fill = TRUE)
print(selection)


# ---- 9. Sample size needed ----

# Riders within the bandwidth needed to detect, with 80% power at the 5% level, a rise of a third over the
# pre-period mean: the one-month elasticity of -0.41 in Guzman, Gomez and Moncada (2020) applied to a 50% discount.
# Trip length and time have no expected effect, so no sample size applies to them.
power <- main[, .(outcome, fe, n, se, pre_mean)]
power[, effect := fifelse(outcome %in% c("avg_km", "avg_min"), NA_real_, pre_mean / 3)]
power[, n_needed := ceiling(n * ((qnorm(0.975) + qnorm(0.8)) * se / effect)^2)]
print(power)


# ---- 10. Tables ----

data_note <- paste0("Data: placeholder application and card data built in 1_simulate_data.R to match the structure ",
	"I expect from CETUD; application data cover applicants, card data cover every rider with a card registered to a national ID. ",
	"Station coordinates are from Google Maps. ")
method_note <- paste0("I report the local linear estimate with a triangular kernel and, in parentheses, the robust ",
	"bias-corrected standard error (Calonico, Cattaneo and Titiunik, 2014). The sample is riders on the RNU ",
	"who applied for the social fare as students and held a registered card before it was announced on 7 September 2026. ")
col_names <- outcome_info$short_en

# **Main estimates
tab_row <- function(label, values) as.data.table(setNames(as.list(c(label, values)), c("", col_names)))
m_no <- main[fe == "no"][match(outcomes, outcome)]
m_fe <- main[fe == "yes"][match(outcomes, outcome)]
tab_main <- rbind(
	tab_row("Social fare, no station fixed effects", fmt_coef(m_no$coef, m_no$p)),
	tab_row("", fmt_se(m_no$se)),
	tab_row("First-stage F", fmt_num(m_no$f, 1)),
	tab_row("Social fare, origin station fixed effects", fmt_coef(m_fe$coef, m_fe$p)),
	tab_row("", fmt_se(m_fe$se)),
	tab_row("First-stage F", fmt_num(m_fe$f, 1)),
	tab_row("Mean before, ages 25 to 25 + bandwidth", fmt_num(m_no$pre_mean)),
	tab_row("Bandwidth, years", fmt_num(m_no$h)),
	tab_row("Observations", fmt_num(m_no$n, 0)))
write_table(tab_main, file.path(tabsfigspath, "tab_main"),
	"Effect of the social fare on BRT use, fuzzy RD at age 25",
	paste0(data_note, method_note, "The outcome is the change from 1 May to 6 September 2026 to 15 February to 30 April 2027. ",
		"Treatment is approval for the social fare. Origin station fixed effects pool stations with fewer than 30 riders in the sample. Downtown is the seven stations from Papa Gueye Fall to Sacré-Cœur. ",
		"Km per week is average trip length times trips per week. * p<0.10, ** p<0.05, *** p<0.01."))

# **Balance
b <- balance[match(outcomes, outcome)]
tab_balance <- rbind(
	tab_row("Mean before, ages 25 to 25 + bandwidth", fmt_num(b$mean_pre)),
	tab_row("Discontinuity before", fmt_coef(b$coef_pre, b$p_pre)),
	tab_row("", fmt_se(b$se_pre)),
	tab_row("Mean after, ages 25 to 25 + bandwidth", fmt_num(b$mean_post)),
	tab_row("Discontinuity after", fmt_coef(b$coef_post, b$p_post)),
	tab_row("", fmt_se(b$se_post)))
write_table(tab_balance, file.path(tabsfigspath, "tab_balance"),
	"Outcome levels at age 25, before the announcement and after cards started working",
	paste0(data_note, method_note, "Each discontinuity is a reduced form on the outcome level at the optimal bandwidth ",
		"of the main estimate. Before is 1 May to 6 September 2026; after is 15 February to 30 April 2027. ",
		"* p<0.10, ** p<0.05, *** p<0.01."))

# **Placebo cutoffs
pl <- function(s, col) placebo[spec == s][match(outcomes, outcome)][[col]]
tab_placebo <- rbind(
	tab_row("Age 25, real cutoff", fmt_coef(pl("cutoff_25", "coef"), pl("cutoff_25", "p"))),
	tab_row("", fmt_se(pl("cutoff_25", "se"))),
	tab_row("Age 24, ages under 25", fmt_coef(pl("cutoff_24", "coef"), pl("cutoff_24", "p"))),
	tab_row("", fmt_se(pl("cutoff_24", "se"))),
	tab_row("Age 26, ages 25 and over", fmt_coef(pl("cutoff_26", "coef"), pl("cutoff_26", "p"))),
	tab_row("", fmt_se(pl("cutoff_26", "se"))),
	tab_row("Age 25, riders not on the RNU", fmt_coef(pl("nonrnu_25", "coef"), pl("nonrnu_25", "p"))),
	tab_row("", fmt_se(pl("nonrnu_25", "se"))))
write_table(tab_placebo, file.path(tabsfigspath, "tab_placebo"),
	"Reduced-form discontinuities at the real and placebo cutoffs",
	paste0(data_note, method_note, "Each cell is a reduced form on the change in the outcome at its own optimal bandwidth. ",
		"Only the first row should show an effect. Riders not on the RNU cannot get the social fare at any age. ",
		"* p<0.10, ** p<0.05, *** p<0.01."))

# **Validity checks
v <- function(key, col) validity[[col]][validity$test == key]
tab_validity <- data.table(
	c("Density of age, RNU riders before the announcement", "Density of age, RNU riders after cards started working",
		"Density of age, student applicants", "First stage, approved for the social fare", "",
		"RNU status before the announcement", ""),
	c(fmt_num(v("density_pre", "stat")), fmt_num(v("density_post", "stat")), fmt_num(v("density_sample", "stat")),
		fmt_coef(v("first_stage", "stat"), v("first_stage", "p")), fmt_se(v("first_stage", "se")),
		fmt_coef(v("rnu_jump", "stat"), v("rnu_jump", "p")), fmt_se(v("rnu_jump", "se"))),
	c(fmt_num(v("density_pre", "p"), 3), fmt_num(v("density_post", "p"), 3), fmt_num(v("density_sample", "p"), 3),
		"", "", "", ""),
	c(fmt_num(v("density_pre", "n"), 0), fmt_num(v("density_post", "n"), 0), fmt_num(v("density_sample", "n"), 0),
		fmt_num(v("first_stage", "n"), 0), "", fmt_num(v("rnu_jump", "n"), 0), ""))
setnames(tab_validity, c("", "Estimate", "p-value", "Observations"))
write_table(tab_validity, file.path(tabsfigspath, "tab_validity"),
	"Checks on the regression discontinuity at age 25",
	paste0(data_note, "Density rows report the jackknife t-statistic of the density test (Cattaneo, Jansson and Ma, 2020). ",
		"The RNU row uses every rider with a registered card before the announcement. ",
		"Other rows report the local linear discontinuity and robust bias-corrected standard error. ",
		"* p<0.10, ** p<0.05, *** p<0.01."))
# **Selection at the cutoff
sel_label <- c(
	holds        = "Students over 25 apply as often as students under 25",
	random       = "Half of students over 25 do not apply, at random",
	light_riders = "Half do not apply: the lightest riders",
	riding_falls = "Half do not apply: those whose riding would fall",
	riding_rises = "Half do not apply: those whose riding would rise",
	all_rnu      = "Every RNU cardholder, applicant or not")
tab_selection <- rbindlist(lapply(seq_len(nrow(selection)), function(r) {
	x <- selection[r]
	rbind(data.table(a = sel_label[[x$scenario]], b = fmt_num(x$density_p, 3), c = fmt_coef(x$coef, x$p),
			d = fmt_num(x$lower), e = fmt_num(x$upper)),
		data.table(a = "", b = "", c = fmt_se(x$se), d = "", e = ""))
}))
setnames(tab_selection, c("", "Density test p-value", "Estimate", "Lower bound", "Upper bound"))
write_table(tab_selection, file.path(tabsfigspath, "tab_selection"),
	"Effect on trips per week when students over 25 apply less often",
	paste0(data_note, "Each row except the last drops half of the student applicants 25 and over, chosen as described, ",
		"and re-estimates the fuzzy RD at the bandwidth of the main estimate. Bounds trim the applicants under 25 with ",
		"no counterpart over 25, as measured by the density gap at 25, from the top or bottom of the outcome ",
		"(Lee, 2009; Gerard, Rokkanen and Rothe, 2020). The last row uses every RNU rider with a registered card ",
		"before the announcement, at its own optimal bandwidth; nobody in it is selected on applying. ",
		"* p<0.10, ** p<0.05, *** p<0.01."))

# **Sample size needed
pw_no <- power[fe == "no"][match(outcomes, outcome)]
pw_fe <- power[fe == "yes"][match(outcomes, outcome)]
tab_power <- rbind(
	tab_row("Riders in the bandwidth, no station fixed effects", fmt_num(pw_no$n, 0)),
	tab_row("Riders needed, no station fixed effects", fmt_num(pw_no$n_needed, 0)),
	tab_row("Riders in the bandwidth, origin station fixed effects", fmt_num(pw_fe$n, 0)),
	tab_row("Riders needed, origin station fixed effects", fmt_num(pw_fe$n_needed, 0)),
	tab_row("Effect to detect", fmt_num(pw_no$effect)))
write_table(tab_power, file.path(tabsfigspath, "tab_sample_size"),
	"Student applicants within the bandwidth needed to detect the effect in the literature",
	paste0(data_note, "Riders needed gives 80% power at the 5% level to detect a rise of a third over the pre-period ",
		"mean, the one-month fare elasticity of -0.41 in Guzman, Gomez and Moncada (2020) applied to a 50% discount. ",
		"It scales the current sample by the ratio of standard errors. Trip length and time have no expected effect."))
fwrite(bw, file.path(tabsfigspath, "tab_bandwidth.csv"))
fwrite(es, file.path(tabsfigspath, "tab_by_month.csv"))


# ---- 11. Figures ----

age_lab <- "Age on 15 January 2027"
save_fig <- function(p, name, w = 7, h = 4.5) ggsave(file.path(tabsfigspath, paste0(name, ".png")), p, width = w, height = h, dpi = 200)

# **Density of age
dens <- rbind(data.table(age = riders_pre$age, group = "Riders before the announcement"),
	data.table(age = riders_post$age, group = "Riders after cards started working"))
dens[, group := factor(group, c("Riders before the announcement", "Riders after cards started working"))]
p <- ggplot(dens[age >= 15 & age <= 40], aes(x = age)) +
	geom_histogram(aes(fill = age < cutoff_age), binwidth = 0.5, boundary = cutoff_age, colour = "white") +
	geom_vline(xintercept = cutoff_age, linetype = "dashed", colour = "grey40") +
	facet_wrap(~ group, ncol = 1, scales = "free_y") +
	scale_fill_manual(values = c(`TRUE` = cetud_green, `FALSE` = cetud_blue), guide = "none") +
	labs(x = age_lab, y = "Riders on the RNU") +
	theme_cetud()
save_fig(p, "fig_density_age", h = 6)

# **First stage
pd <- rd_plot_data(rd$age, rd$treated, cutoff_age, fs$bws[1, 1], window)
save_fig(plot_rd(pd$bins, pd$fits, cutoff_age, "Share approved for the social fare", age_lab,
	jump_label = paste0("+", round(100 * pd$jump), " pp")), "fig_first_stage")

# **RNU status
pr <- persons[has_pre_card == 1]
pd <- rd_plot_data(pr$age, pr$rnu, cutoff_age, rnu_check$bws[1, 1], window)
save_fig(plot_rd(pd$bins, pd$fits, cutoff_age, "Share of riders on the RNU", age_lab), "fig_rnu_continuity")

# **Outcomes
for (o in outcomes) for (spec in c("no", "yes")) {
	pd <- plots[[paste(o, spec)]]
	m <- main[outcome == o & fe == spec]
	lab <- outcome_info[outcome == o, label_en]
	p <- plot_rd(pd$bins, pd$fits, cutoff_age,
		paste0("Change in ", tolower(substr(lab, 1, 1)), substr(lab, 2, nchar(lab))), age_lab,
		jump_label = sprintf("%+.0f%%", m$itt_pct))
	save_fig(p, paste0("fig_rd_", o, if (spec == "yes") "_fe" else ""))
}

# **Bandwidth sensitivity
bw_plot <- merge(bw, outcome_info[, .(outcome, short_en)], by = "outcome")
bw_plot[, short_en := factor(short_en, outcome_info$short_en)]
p <- ggplot(bw_plot, aes(x = mult, y = coef, colour = fe)) +
	geom_hline(yintercept = 0, colour = "grey50") +
	geom_pointrange(aes(ymin = coef - 1.96 * se, ymax = coef + 1.96 * se), position = position_dodge(width = 0.1), size = 0.3) +
	facet_wrap(~ short_en, scales = "free_y", ncol = 4) +
	scale_colour_manual(values = c(no = cetud_blue, yes = cetud_green),
		labels = c(no = "No station fixed effects", yes = "Origin station fixed effects"), name = NULL) +
	labs(x = "Bandwidth as a multiple of the optimal bandwidth", y = "Fuzzy RD estimate") +
	theme_cetud(10)
save_fig(p, "fig_bandwidth", w = 10, h = 5.5)

# **Estimates by month
for (o in outcomes) {
	d <- es[outcome == o & fe == "no", .(rel = rel_approval, est = coef, lo, hi)]
	lab <- outcome_info[outcome == o, label_en]
	save_fig(plot_es(d, "Months since approval, January 2027 = 0",
		paste0("Effect on change in ", tolower(substr(lab, 1, 1)), substr(lab, 2, nchar(lab)))), paste0("fig_by_month_", o))
}


# ---- 12. Dashboard inputs ----

# **Social fare trips on the map
st_xy <- stations[, .(station_id, station_name, lat, lon)]
map_from <- merge(st_xy, od_social$from, by = "station_id")
map_to   <- merge(st_xy, od_social$to, by = "station_id")
pairs <- merge(od_social$pairs, st_xy[, .(from_id = station_id, lat0 = lat, lon0 = lon, from_name = station_name)], by = "from_id")
pairs <- merge(pairs, st_xy[, .(to_id = station_id, lat1 = lat, lon1 = lon, to_name = station_name)], by = "to_id")

# Each trip is a curved arc so that trips in opposite directions do not overlap.
arc <- function(lat0, lon0, lat1, lon1, bend = 0.12, n = 24) {
	k <- cos(lat0 * pi / 180)
	dx <- (lon1 - lon0) * k; dy <- lat1 - lat0
	cx <- (lon0 * k + lon1 * k) / 2 + bend * dy
	cy <- (lat0 + lat1) / 2 - bend * dx
	t <- seq(0, 1, length.out = n)
	x <- (1 - t)^2 * lon0 * k + 2 * (1 - t) * t * cx + t^2 * lon1 * k
	y <- (1 - t)^2 * lat0 + 2 * (1 - t) * t * cy + t^2 * lat1
	list(lon = x / k, lat = y)
}
arcs <- rbindlist(lapply(seq_len(nrow(pairs)), function(i) {
	a <- with(pairs[i], arc(lat0, lon0, lat1, lon1))
	data.table(pair = i, lon = a$lon, lat = a$lat)
}))

dashboard_inputs <- list(
	outcome_info = outcome_info,
	main = main,
	plots = plots,
	es = es,
	map = list(from = map_from, to = map_to, pairs = pairs, arcs = arcs, stations = st_xy),
	meta = list(n_rd = nrow(rd), cutoff = cutoff_age, n_social_riders = uniqueN(persons[social_post == 1, id]))
)
saveRDS(dashboard_inputs, file.path(gendatapath, "dashboard_inputs.rds"))
