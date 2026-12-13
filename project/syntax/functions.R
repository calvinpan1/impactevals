# TITLE:      functions.R
# PURPOSE:    Shared helpers for station distances, outcome labels and RD plots.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: nothing
# PRODUCES:   nothing; sourced by 1_simulate_data.R, 2_clean.R, 3_rd_analysis.R and dashboard/app.R
# CONTENTS:   1. Colours and theme
#             2. Station distances
#             3. Outcome labels
#             4. Tables
#             5. RD plot
#             6. Event study plot


# ---- 1. Colours and theme ----

cetud_blue  <- "#014494"
cetud_green <- "#0BA486"
grey_points <- "#6B7280"

theme_cetud <- function(base_size = 12) {
	theme_minimal(base_size = base_size) +
		theme(
			panel.grid.minor = element_blank(),
			panel.grid.major.x = element_blank(),
			axis.title = element_text(colour = "grey25"),
			plot.title = element_text(face = "bold", colour = cetud_blue),
			legend.position = "bottom"
		)
}


# ---- 2. Station distances ----

haversine_km <- function(lat1, lon1, lat2, lon2) {
	rad <- pi / 180
	dlat <- (lat2 - lat1) * rad
	dlon <- (lon2 - lon1) * rad
	a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
	2 * 6371 * asin(sqrt(a))
}

# Distance along the corridor between every pair of stations. Straight lines between
# neighbouring stations understate road distance, so I scale the total to the corridor length.
station_distances <- function(stations, corridor_km) {
	s <- stations[order(station_order)]
	seg <- haversine_km(s$lat[-nrow(s)], s$lon[-nrow(s)], s$lat[-1], s$lon[-1])
	cum_km <- c(0, cumsum(seg)) * corridor_km / sum(seg)
	d <- CJ(from_id = s$station_id, to_id = s$station_id, sorted = FALSE)
	d[, km := abs(cum_km[match(from_id, s$station_id)] - cum_km[match(to_id, s$station_id)])]
	d[]
}


# ---- 3. Outcome labels ----

# In the templates, square brackets mark the size of the effect, which the dashboard colours.
outcome_info <- data.table(
	outcome = c("trips_week", "km_week", "avg_km", "avg_min",
		"to_pgf", "from_pgf", "to_downtown", "from_downtown"),
	short_en = c("Trips/week", "Km/week", "Km/trip", "Min/trip", "To PGF", "From PGF", "To downtown", "From downtown"),
	short_fr = c("Trajets/sem.", "Km/sem.", "Km/trajet", "Min/trajet", "Vers PGF", "Depuis PGF",
		"Vers centre", "Depuis centre"),
	label_en = c("Trips per week", "Km ridden per week", "Average trip length, km",
		"Average trip time, minutes", "Trips per week to Papa Gueye Fall",
		"Trips per week from Papa Gueye Fall", "Trips per week to downtown",
		"Trips per week from downtown"),
	label_fr = c("Trajets par semaine", "Km parcourus par semaine", "Longueur moyenne du trajet, km",
		"Durée moyenne du trajet, minutes", "Trajets par semaine vers Papa Gueye Fall",
		"Trajets par semaine depuis Papa Gueye Fall", "Trajets par semaine vers le centre-ville",
		"Trajets par semaine depuis le centre-ville"),
	more_en = c("rode the BRT [{x}% more]", "rode [{x}% more km]", "took trips [{x}% longer]",
		"spent [{x}% more time] per trip", "made [{x}% more trips] to Papa Gueye Fall",
		"made [{x}% more trips] from Papa Gueye Fall", "made [{x}% more trips] downtown",
		"made [{x}% more trips] from downtown"),
	less_en = c("rode the BRT [{x}% less]", "rode [{x}% fewer km]", "took trips [{x}% shorter]",
		"spent [{x}% less time] per trip", "made [{x}% fewer trips] to Papa Gueye Fall",
		"made [{x}% fewer trips] from Papa Gueye Fall", "made [{x}% fewer trips] downtown",
		"made [{x}% fewer trips] from downtown"),
	more_fr = c("ont pris le BRT [{x} % plus souvent]", "ont parcouru [{x} % de km en plus]",
		"ont fait des trajets [{x} % plus longs]", "ont passé [{x} % de temps en plus] par trajet",
		"ont fait [{x} % de trajets en plus] vers Papa Gueye Fall",
		"ont fait [{x} % de trajets en plus] depuis Papa Gueye Fall",
		"ont fait [{x} % de trajets en plus] vers le centre-ville",
		"ont fait [{x} % de trajets en plus] depuis le centre-ville"),
	less_fr = c("ont pris le BRT [{x} % moins souvent]", "ont parcouru [{x} % de km en moins]",
		"ont fait des trajets [{x} % plus courts]", "ont passé [{x} % de temps en moins] par trajet",
		"ont fait [{x} % de trajets en moins] vers Papa Gueye Fall",
		"ont fait [{x} % de trajets en moins] depuis Papa Gueye Fall",
		"ont fait [{x} % de trajets en moins] vers le centre-ville",
		"ont fait [{x} % de trajets en moins] depuis le centre-ville")
)


# ---- 4. Tables ----

stars <- function(p) fcase(is.na(p), "", p < 0.01, "***", p < 0.05, "**", p < 0.1, "*", default = "")
fmt_num <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, digits = d, format = "f", big.mark = ","))
fmt_coef <- function(b, p) paste0(fmt_num(b), stars(p))
fmt_se <- function(s) ifelse(is.na(s), "", paste0("(", fmt_num(s), ")"))

# tab: character data.table, first column the row labels. Writes a .csv and a .tex.
write_table <- function(tab, file, caption, note) {
	fwrite(setnames(copy(tab), 1, ""), paste0(file, ".csv"))
	esc <- function(x) gsub("([%&_#])", "\\\\\\1", x)
	cols <- names(tab)
	tex <- c("\\begin{table}[htbp]", "\\centering", "\\small",
		paste0("\\caption{", esc(caption), "}"),
		paste0("\\begin{tabular}{l", strrep("c", length(cols) - 1), "}"),
		"\\hline\\hline",
		paste0(paste(c("", esc(cols[-1])), collapse = " & "), " \\\\"),
		"\\hline",
		apply(tab, 1, function(r) paste0(paste(esc(r), collapse = " & "), " \\\\")),
		"\\hline\\hline",
		"\\end{tabular}",
		paste0("\\begin{minipage}{0.95\\textwidth}\\footnotesize \\vspace{0.5em} ", esc(note), "\\end{minipage}"),
		"\\end{table}")
	writeLines(tex, paste0(file, ".tex"))
}


# ---- 5. RD plot ----

wrap_label <- function(x, width = 32) paste(strwrap(x, width), collapse = "\n")

# Binned means and local linear fits on each side of the cutoff, within bandwidth h,
# with the same triangular kernel rdrobust uses. side "left" is below the cutoff.
rd_plot_data <- function(age, y, cutoff, h, window, bin_width = 0.5) {
	ok <- !is.na(age) & !is.na(y) & abs(age - cutoff) <= window
	age <- age[ok]; y <- y[ok]
	bin <- cutoff + (floor((age - cutoff) / bin_width) + 0.5) * bin_width
	bins <- data.table(age_mid = bin, y)[, .(mean = mean(y), n = .N), by = age_mid][order(age_mid)]
	fits <- rbindlist(lapply(c("left", "right"), function(side) {
		s <- if (side == "left") age < cutoff & age >= cutoff - h else age >= cutoff & age <= cutoff + h
		d <- data.frame(xc = age[s] - cutoff, y = y[s])
		m <- lm(y ~ xc, data = d, weights = 1 - abs(d$xc) / h)
		edge <- if (side == "left") max(-h, -window) else min(h, window)
		g <- data.frame(xc = seq(edge, 0, length.out = 40))
		pr <- predict(m, g, se.fit = TRUE)
		data.table(age = cutoff + g$xc, fit = pr$fit, lo = pr$fit - 1.96 * pr$se.fit,
			hi = pr$fit + 1.96 * pr$se.fit, side = side)
	}))
	jump <- fits[side == "left" & age == cutoff, fit] - fits[side == "right" & age == cutoff, fit]
	list(bins = bins, fits = fits, jump = jump)
}

# A curly brace "{" with its tip pointing left, spanning y0 to y1, arms ending at x.
brace_path <- function(x, y0, y1, width, n = 120) {
	t <- seq(0, 1, length.out = n)
	ramp <- function(z) 1 / (1 + exp(-z))
	a <- 60
	dx <- (width / 2) * ramp(a * (t - 0.08)) + (width / 2) * ramp(a * (t - 0.92))
	ymid <- (y0 + y1) / 2
	upper <- data.frame(x = (x - width) + dx, y = ymid + t * (max(y0, y1) - ymid))
	lower <- data.frame(x = (x - width) + dx, y = ymid - t * (ymid - min(y0, y1)))
	rbind(lower[rev(seq_len(n)), ], upper)
}

# bins: age_mid, mean. fits: age, fit, lo, hi, side. jump_label: e.g. "+8%".
plot_rd <- function(bins, fits, cutoff, ylab, xlab, jump_label = NULL, title = NULL) {
	p <- ggplot() +
		geom_vline(xintercept = cutoff, linetype = "dashed", colour = "grey60") +
		geom_ribbon(data = fits, aes(x = age, ymin = lo, ymax = hi, group = side),
			fill = cetud_blue, alpha = 0.12) +
		geom_point(data = bins, aes(x = age_mid, y = mean), colour = grey_points, size = 1.8) +
		geom_line(data = fits, aes(x = age, y = fit, group = side), colour = cetud_blue, linewidth = 1.1) +
		labs(x = xlab, y = wrap_label(ylab), title = title) +
		theme_cetud()
	if (!is.null(jump_label)) {
		y_left  <- fits$fit[fits$side == "left" & fits$age == cutoff]
		y_right <- fits$fit[fits$side == "right" & fits$age == cutoff]
		x_span <- diff(range(c(bins$age_mid, fits$age)))
		w <- 0.025 * x_span
		x_brace <- cutoff - 0.01 * x_span
		br <- brace_path(x_brace, y_right, y_left, w)
		p <- p +
			geom_path(data = br, aes(x = x, y = y), colour = cetud_green, linewidth = 1) +
			annotate("label", x = x_brace - w - 0.01 * x_span, y = (y_left + y_right) / 2,
				label = jump_label, hjust = 1, colour = cetud_green, fill = "white", fontface = "bold", size = 5.5,
				label.padding = unit(0.3, "lines"))
	}
	p
}


# ---- 6. Event study plot ----

# es: rel (months), est, lo, hi
plot_es <- function(es, xlab, ylab) {
	ggplot(es, aes(x = rel, y = est)) +
		geom_hline(yintercept = 0, colour = "grey50") +
		geom_vline(xintercept = -0.5, linetype = "dashed", colour = "grey60") +
		geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.18, colour = cetud_blue) +
		geom_point(size = 2.6, colour = cetud_blue) +
		scale_x_continuous(breaks = es$rel) +
		labs(x = xlab, y = wrap_label(ylab)) +
		theme_cetud()
}
