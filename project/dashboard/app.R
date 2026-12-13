# TITLE:      app.R
# PURPOSE:    Bilingual dashboard of where social fare riders ride and the RD estimates at age 25.
# AUTHOR:     Calvin Pan
# CREATED:    12 December 2026
# UPDATED:    12 December 2026
# CALLS UPON: ../syntax/functions.R, ../gen_datasets/dashboard_inputs.rds
# PRODUCES:   the dashboard; run with shiny::runApp() from this folder
# CONTENTS:   1. Setup
#             2. Text
#             3. Map layers
#             4. Interface
#             5. Server


# ---- 1. Setup ----

library(shiny)
library(bslib)
library(leaflet)
library(data.table)
library(ggplot2)
library(sf)
source("../syntax/functions.R", encoding = "UTF-8")

inputs <- readRDS("../gen_datasets/dashboard_inputs.rds")
oi <- outcome_info
cutoff <- inputs$meta$cutoff
# Trips toward Papa Gueye Fall are purple, trips toward Guédiawaye dark yellow; deeper colour means more trips.
trip_purple <- "#5B1A8C"
trip_yellow <- "#B8860B"
arrival_red <- "#D62828"


# ---- 2. Text ----

txt <- list(
	en = list(
		banner = "Explanatory, using simulated placeholder data",
		title = "How does the BRT social fare change riders under 25's behavior?",
		outcome = "Outcome",
		fe = "Origin station fixed effects",
		from = "Departure stations",
		to = "Arrival stations",
		trips_pgf = "Toward Papa Gueye Fall",
		trips_gued = "Toward Guédiawaye",
		trip_word = "trips",
		map_hint = "Click a station to see trips leaving it; click the map to go back to the main trips.",
		riders = "riders",
		age = "Age on 15 January 2027",
		change = "Change in {x}",
		effect = "Effect on change in {x}",
		timing = c(approval = "Months since approval", announcement = "Months since announcement"),
		es_x = c(approval = "Months since approval, January 2027 = 0",
			announcement = "Months since announcement, September 2026 = 0"),
		sentence = "Among students under 25, riders using social fare cards {pred} than riders who did not.",
		not_sig = "Not statistically different from zero.",
		pct = "%+.0f%%",
		credit = "Created by Calvin Pan, Master's in Public Policy Candidate at the University of Virginia, calvinpan@virginia.edu"
	),
	fr = list(
		banner = "Explicatif, à partir de données fictives simulées",
		title = "Comment le tarif social du BRT change-t-il le comportement des usagers de moins de 25 ans ?",
		outcome = "Indicateur",
		fe = "Effets fixes de station d'origine",
		from = "Stations de départ",
		to = "Stations d'arrivée",
		trips_pgf = "Vers Papa Gueye Fall",
		trips_gued = "Vers Guédiawaye",
		trip_word = "trajets",
		map_hint = "Cliquez sur une station pour voir les trajets qui en partent ; cliquez sur la carte pour revenir aux principaux trajets.",
		riders = "usagers",
		age = "Âge au 15 janvier 2027",
		change = "Variation : {x}",
		effect = "Effet sur la variation : {x}",
		timing = c(approval = "Mois depuis l'approbation", announcement = "Mois depuis l'annonce"),
		es_x = c(approval = "Mois depuis l'approbation, janvier 2027 = 0",
			announcement = "Mois depuis l'annonce, septembre 2026 = 0"),
		sentence = "Parmi les étudiants de moins de 25 ans, les usagers de la carte tarif social {pred} que ceux qui ne l'utilisent pas.",
		not_sig = "Pas statistiquement différent de zéro.",
		pct = "%+.0f %%",
		credit = "Réalisé par Calvin Pan, candidat au Master en politiques publiques, Université de Virginie, calvinpan@virginia.edu"
	)
)
lower_first <- function(x) paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x)))


# ---- 3. Map layers ----

m <- inputs$map
pairs <- copy(m$pairs)
pairs[, pair := .I]
arcs <- m$arcs
pal_pgf  <- colorNumeric(c("#E6D9F2", trip_purple), domain = c(0, 1))
pal_gued <- colorNumeric(c("#F5E9B8", trip_yellow), domain = c(0, 1))
n_top_trips <- 8   # biggest flows shown in each direction
corridor <- m$stations[order(match(station_id, fread("../raw_data/stations.csv")[order(station_order), station_id]))]
station_rank <- setNames(seq_len(nrow(corridor)), corridor$station_id)
pairs[, dir := fifelse(station_rank[to_id] < station_rank[from_id], "pgf", "gued")]

# Arcs with arrowheads for a set of station pairs, scaled within that set.
trip_layers <- function(p) {
	p <- copy(p)[order(trips)]
	p[, share := trips / max(trips)]
	p[, colour := fifelse(dir == "pgf", pal_pgf(share), pal_gued(share))]
	p[, width := 1.5 + 14 * share]
	lines <- st_sf(p[, .(dir, colour, width, trips, riders, from_name, to_name)], geometry = st_sfc(lapply(p$pair, function(i) {
		st_linestring(as.matrix(arcs[pair == i, .(lon, lat)]))
	}), crs = 4326))
	heads <- st_sf(p[, .(dir, colour)], geometry = st_sfc(lapply(seq_len(nrow(p)), function(r) {
		a <- arcs[pair == p$pair[r]]
		n <- nrow(a)
		k <- cos(a$lat[n] * pi / 180)
		dx <- (a$lon[n] - a$lon[n - 2]) * k; dy <- a$lat[n] - a$lat[n - 2]
		len <- sqrt(dx^2 + dy^2); dx <- dx / len; dy <- dy / len
		size <- 0.0012 + 0.0025 * p$share[r]
		bx <- a$lon[n] * k - size * dx; by <- a$lat[n] - size * dy
		tri <- rbind(c(a$lon[n] * k, a$lat[n]), c(bx - 0.6 * size * dy, by + 0.6 * size * dx),
			c(bx + 0.6 * size * dy, by - 0.6 * size * dx), c(a$lon[n] * k, a$lat[n]))
		tri[, 1] <- tri[, 1] / k
		st_polygon(list(tri))
	}), crs = 4326))
	list(lines = lines, heads = heads)
}

# Radius proportional to riders, so a station with twice the riders has a circle twice as wide.
circle_radius <- function(x) 2 + 30 * x / max(c(m$from$riders, m$to$riders))
swatch <- function(colour, label, ring = FALSE) {
	style <- if (ring) sprintf("border: 2.5px solid %s;", colour) else sprintf("background: %s;", colour)
	sprintf("<span style='display: inline-block; width: 11px; height: 11px; border-radius: 50%%; %s margin-right: 4px;'></span>%s",
		style, label)
}


# ---- 4. Interface ----

theme <- bs_theme(
	version = 5,
	primary = cetud_blue,
	secondary = cetud_green,
	base_font = font_collection("Segoe UI", "Open Sans", "system-ui", "sans-serif"),
	heading_font = font_collection("Segoe UI", "Open Sans", "system-ui", "sans-serif")
)

css <- sprintf("
	body { background: #F5F7FA; }
	.banner { font-style: italic; color: #555; font-size: 0.85rem; padding: 4px 16px; background: #FFF6D6; }
	.topbar { background: %s; color: white; padding: 10px 16px; display: flex; align-items: center; gap: 24px; }
	.topbar h1 { font-size: 1.25rem; margin: 0; flex: 1; font-weight: 600; }
	.topbar .form-group, .topbar .shiny-input-container { margin-bottom: 0; }
	.topbar .form-check-label, .topbar label { color: white; }
	.panel { background: white; border-radius: 6px; padding: 12px; height: 100%%; }
	.sentence { font-size: 1.15rem; line-height: 1.45; margin: 6px 4px 10px 4px; }
	.pred { color: %s; font-weight: 600; }
	.mag { color: %s; font-weight: 700; }
	.muted { color: #777; font-size: 0.9rem; }
	.credit { position: fixed; right: 14px; bottom: 6px; font-size: 0.75rem; color: #555; background: rgba(255,255,255,0.85); padding: 2px 6px; border-radius: 4px; }
	.leaflet-control-layers { font-size: 0.85rem; }
	.map-hint { font-size: 0.85rem; color: #555; margin: 0 2px 6px 2px; }
", cetud_blue, cetud_blue, cetud_green)

ui <- page_fillable(
	theme = theme,
	padding = 0,
	gap = 0,
	tags$head(tags$style(HTML(css))),
	uiOutput("banner"),
	div(class = "topbar",
		uiOutput("title", inline = TRUE, style = "flex: 1;"),
		radioButtons("lang", NULL, setNames(c("en", "fr"), c("English", "Français")), inline = TRUE)
	),
	layout_columns(
		col_widths = c(5, 7),
		gap = "12px",
		style = "padding: 12px 12px 28px 12px;",
		div(class = "panel", style = "display: flex; flex-direction: column;",
			uiOutput("map_hint"),
			div(style = "flex: 1; min-height: 0;", leafletOutput("map", height = "100%"))),
		div(class = "panel", style = "overflow-y: auto;",
			uiOutput("controls"),
			plotOutput("rd_plot", height = "320px"),
			uiOutput("sentence"),
			uiOutput("timing"),
			plotOutput("es_plot", height = "240px")
		)
	),
	uiOutput("credit")
)


# ---- 5. Server ----

server <- function(input, output, session) {
	t <- reactive(txt[[if (is.null(input$lang)) "en" else input$lang]])
	lab <- function(o, l) oi[outcome == o][[paste0("label_", l)]]

	output$banner <- renderUI(div(class = "banner", t()$banner))
	output$title <- renderUI(h1(t()$title))
	output$credit <- renderUI(div(class = "credit", t()$credit))

	output$controls <- renderUI({
		l <- input$lang
		choices <- setNames(oi$outcome, oi[[paste0("label_", l)]])
		layout_columns(col_widths = c(7, 5),
			selectInput("outcome", t()$outcome, choices, selected = isolate(input$outcome)),
			div(style = "padding-top: 30px;",
				input_switch("fe", t()$fe, value = isolate(if (is.null(input$fe)) FALSE else input$fe))))
	})

	output$timing <- renderUI({
		radioButtons("timing", NULL, setNames(c("approval", "announcement"), t()$timing),
			selected = isolate(if (is.null(input$timing)) "approval" else input$timing), inline = TRUE)
	})

	sel <- reactive({
		req(input$outcome)
		list(o = input$outcome, fe = if (isTRUE(input$fe)) "yes" else "no")
	})

	output$rd_plot <- renderPlot({
		s <- sel()
		pd <- inputs$plots[[paste(s$o, s$fe)]]
		est <- inputs$main[outcome == s$o & fe == s$fe]
		ylab <- sub("{x}", lower_first(lab(s$o, input$lang)), t()$change, fixed = TRUE)
		plot_rd(pd$bins, pd$fits, cutoff, ylab, t()$age, jump_label = sprintf(t()$pct, est$itt_pct)) +
			theme_cetud(14)
	}, res = 96)

	output$sentence <- renderUI({
		s <- sel()
		l <- input$lang
		est <- inputs$main[outcome == s$o & fe == s$fe]
		template <- oi[outcome == s$o][[paste0(if (est$late_pct >= 0) "more_" else "less_", l)]]
		pred <- sub("{x}", round(abs(est$late_pct)), template, fixed = TRUE)
		pred <- sub("\\[(.*)\\]", "<span class='mag'>\\1</span>", pred)
		sentence <- sub("{pred}", paste0("<span class='pred'>", pred, "</span>"), t()$sentence, fixed = TRUE)
		if (est$p >= 0.05) sentence <- paste0(sentence, " <span class='muted'>", t()$not_sig, "</span>")
		div(class = "sentence", HTML(sentence))
	})

	output$es_plot <- renderPlot({
		s <- sel()
		timing <- if (is.null(input$timing)) "approval" else input$timing
		d <- inputs$es[outcome == s$o & fe == s$fe]
		d <- d[, .(rel = get(paste0("rel_", timing)), est = coef, lo, hi)]
		ylab <- sub("{x}", lower_first(lab(s$o, input$lang)), t()$effect, fixed = TRUE)
		plot_es(d, t()$es_x[[timing]], ylab) + theme_cetud(13)
	}, res = 96)

	output$map_hint <- renderUI(div(class = "map-hint", t()$map_hint))

	station <- reactiveVal(NULL)
	observeEvent(input$map_marker_click, station(sub("^(from|to|dot)_", "", input$map_marker_click$id)))
	observeEvent(input$map_click, station(NULL))

	output$map <- renderLeaflet({
		tt <- t()
		g <- c(from = swatch(cetud_green, tt$from), to = swatch(arrival_red, tt$to, ring = TRUE),
			pgf = swatch(trip_purple, tt$trips_pgf), gued = swatch(trip_yellow, tt$trips_gued))
		shown <- if (is.null(station())) pairs[order(-trips), head(.SD, n_top_trips), by = dir] else pairs[from_id == station()]
		tl <- trip_layers(shown)
		label_riders <- function(name, n) paste0(name, ": ", format(n, big.mark = ","), " ", tt$riders)
		map <- leaflet(options = leafletOptions(zoomSnap = 0.25, zoomDelta = 0.5)) |>
			addProviderTiles(providers$Esri.WorldGrayCanvas) |>
			addPolylines(lng = corridor$lon, lat = corridor$lat, color = "#333333", weight = 3, opacity = 0.7) |>
			addCircleMarkers(options = pathOptions(bubblingMouseEvents = FALSE), data = m$from, lng = ~lon, lat = ~lat, radius = ~circle_radius(riders),
				layerId = ~paste0("from_", station_id), color = cetud_green, fillColor = cetud_green,
				fillOpacity = 0.55, weight = 1, group = g[["from"]], label = ~label_riders(station_name, riders)) |>
			addCircleMarkers(options = pathOptions(bubblingMouseEvents = FALSE), data = m$to, lng = ~lon, lat = ~lat, radius = ~circle_radius(riders),
				layerId = ~paste0("to_", station_id), color = arrival_red, fill = FALSE, weight = 2.5,
				opacity = 0.9, group = g[["to"]], label = ~label_riders(station_name, riders)) |>
			addPolylines(data = tl$lines[tl$lines$dir == "pgf", ], color = ~colour, weight = ~width, opacity = 0.85,
				group = g[["pgf"]], label = ~paste0(from_name, " → ", to_name, ": ", format(trips, big.mark = ","), " ", tt$trip_word)) |>
			addPolygons(data = tl$heads[tl$heads$dir == "pgf", ], fillColor = ~colour, color = ~colour, weight = 1,
				fillOpacity = 0.95, opacity = 0.95, group = g[["pgf"]]) |>
			addPolylines(data = tl$lines[tl$lines$dir == "gued", ], color = ~colour, weight = ~width, opacity = 0.85,
				group = g[["gued"]], label = ~paste0(from_name, " → ", to_name, ": ", format(trips, big.mark = ","), " ", tt$trip_word)) |>
			addPolygons(data = tl$heads[tl$heads$dir == "gued", ], fillColor = ~colour, color = ~colour, weight = 1,
				fillOpacity = 0.95, opacity = 0.95, group = g[["gued"]]) |>
			addCircleMarkers(options = pathOptions(bubblingMouseEvents = FALSE), data = m$stations, lng = ~lon, lat = ~lat, radius = 3, layerId = ~paste0("dot_", station_id),
				color = "#333333", fillColor = "white", fillOpacity = 1, weight = 1.5, label = ~station_name) |>
			addLayersControl(overlayGroups = unname(g), options = layersControlOptions(collapsed = FALSE))
		b <- isolate(input$map_bounds)
		if (is.null(b)) {
			fitBounds(map, min(m$stations$lon), min(m$stations$lat), max(m$stations$lon), max(m$stations$lat))
		} else {
			fitBounds(map, b$west, b$south, b$east, b$north)
		}
	})
}

shinyApp(ui, server)
