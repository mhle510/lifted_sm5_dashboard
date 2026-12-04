# Lifted SM5 interactive dashboard - four example stations (demo)
# Method: Le, Bolten & Cosh (2026), Vadose Zone Journal 25:e70086, doi:10.1002/vzj2.70086
# Run:  shiny::runApp()   (from this folder)

library(shiny)
library(bslib)
library(plotly)
library(leaflet)

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

STATIONS <- load_stations("data/stations")
if (is.null(STATIONS)) {
  stop("No station data in data/stations/. Run prep/00_extract_example_stations.R first (see README).")
}
META <- STATIONS$meta
station_choices <- stats::setNames(META$code, paste0(META$code, " (", META$state, ")"))

slider_from_spec <- function(s) {
  sliderInput(s[[1]], s[[2]], min = s[[5]], max = s[[6]], step = s[[7]],
              value = PAPER[[s[[3]]]][[s[[4]]]], ticks = FALSE)
}

method_text <- HTML(paste0(
  "<p><b>Standardise</b>: z10 = (SM10 &minus; 0.206)/0.096, z20 = (SM20 &minus; 0.230)/0.106, ",
  "zA = (API &minus; 20.468)/17.759</p>",
  "<p><b>opt1</b> (flag 70): SM5 = 0.07667&middot;z10 + 0.00298&middot;z20 + 0.01405&middot;zA + 0.17474<br>",
  "<b>opt2</b> (flag 71, no SM20): SM5 = 0.07923&middot;z10 + 0.01395&middot;zA + 0.17465</p>",
  "<p><b>API</b><sub>t</sub> = &Sigma;<sub>i=0..33</sub> 0.91<sup>i</sup> P<sub>t&minus;i</sub> ",
  "(missing P = 0).</p>",
  "<p><b>Experiments</b> (May&ndash;Oct, as in the paper): ",
  "<i>short gap</i> = random 3-week windows in one year; ",
  "<i>long gap</i> = the whole May&ndash;Oct season of one year; ",
  "<i>proxy</i> = no SM5 at all. Skill is computed only on withheld days with observed SM5.</p>",
  "<p class='text-muted small'>Demo precipitation: the pipeline API file (LIS IMERG forcing, 0.04&deg;). ",
  "The paper fitted the coefficients with NLDAS-2 precipitation.</p>",
  "<p class='text-muted small'>Le, M.-H., Bolten, J. D., &amp; Cosh, M. H. (2026). Vadose Zone Journal, 25, e70086. ",
  "<a href='https://doi.org/10.1002/vzj2.70086' target='_blank'>doi:10.1002/vzj2.70086</a></p>"))

ui <- page_sidebar(
  title = "Lifted SM5: estimating 5-cm soil moisture from SM10, SM20 and API",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 340,
    selectInput("station", "Example station", choices = station_choices),
    radioButtons("experiment", "Experiment",
                 c("Short gap (3 weeks)" = "short",
                   "Long gap (May–Oct season)" = "long",
                   "Proxy (no SM5 at all)" = "proxy")),
    conditionalPanel("input.experiment != 'proxy'",
                     selectInput("year", "Test year", choices = NULL)),
    conditionalPanel("input.experiment == 'short'",
                     sliderInput("n_seg", "Number of 3-week gaps", 1, 4, 1, step = 1, ticks = FALSE),
                     div(class = "d-flex gap-2 align-items-end",
                         numericInput("seed", "Seed", 42, min = 1, step = 1, width = "110px"),
                         actionButton("redraw", "Re-draw gaps", class = "btn-sm mb-3"))),
    radioButtons("option", "Lifting equation",
                 c("Auto: opt1 if SM20 exists, else opt2" = "auto",
                   "opt1 only (SM10 + SM20 + API)" = "opt1",
                   "opt2 only (SM10 + API)" = "opt2")),
    checkboxInput("show_all", "Show lifted SM5 on all days", FALSE),
    accordion(
      open = FALSE,
      accordion_panel("Coefficients: opt1", lapply(COEF_SLIDERS$opt1, slider_from_spec)),
      accordion_panel("Coefficients: opt2", lapply(COEF_SLIDERS$opt2, slider_from_spec)),
      accordion_panel("Scaling and API", lapply(COEF_SLIDERS$scale, slider_from_spec))
    ),
    actionButton("reset", "Reset to paper values", class = "btn-outline-secondary btn-sm")
  ),
  layout_columns(
    col_widths = c(5, 3, 4),
    card(card_header("Skill on withheld days"), tableOutput("metrics"), uiOutput("badge")),
    card(card_header("Station"), leafletOutput("map", height = 230), uiOutput("station_info")),
    card(card_header("Method"), method_text)
  ),
  card(full_screen = TRUE, card_header("Time series (drag to zoom, double-click to reset)"),
       plotlyOutput("ts", height = "580px"))
)

server <- function(input, output, session) {

  stn <- reactive({
    req(input$station)
    STATIONS$data[[input$station]]
  })

  observeEvent(stn(), {
    yrs <- eval_years(stn())
    sel <- if ("2023" %in% yrs) "2023" else utils::tail(yrs, 1)
    updateSelectInput(session, "year", choices = yrs, selected = sel)
  })

  observeEvent(input$redraw, updateNumericInput(session, "seed", value = sample.int(99999, 1)))

  observeEvent(input$reset, {
    for (grp in COEF_SLIDERS) for (s in grp)
      updateSliderInput(session, s[[1]], value = PAPER[[s[[3]]]][[s[[4]]]])
  })

  coef_user  <- reactive(coef_from_input(input))
  modified   <- reactive(!coef_equal(coef_user(), PAPER))

  api_user   <- reactive(compute_api(stn()$precip_mm, coef_user()$api[["k"]], coef_user()$api[["n"]]))
  api_paper  <- reactive(compute_api(stn()$precip_mm, PAPER$api[["k"]], PAPER$api[["n"]]))

  lifted     <- reactive(lift_sm5(stn()$sm10, stn()$sm20, api_user(), coef_user(), input$option))
  lifted_ref <- reactive(lift_sm5(stn()$sm10, stn()$sm20, api_paper(), PAPER, input$option))

  is_gap <- reactive({
    d <- stn()
    if (input$experiment == "proxy") return(make_proxy(d$date))
    req(input$year)
    yr <- as.integer(input$year)
    if (input$experiment == "long") return(make_long_gap(d$date, yr))
    req(input$seed)
    make_short_gap(d$date, d$sm5_obs, yr, n_seg = input$n_seg, seed = input$seed)
  })

  obs_clim <- reactive(clim_pooled(stn()$date, stn()$sm5_obs))

  skill_of <- function(lf) {
    d <- stn()
    m <- score_mask(d$date, is_gap(), d$sm5_obs, lf$value)
    skill(d$sm5_obs, lf$value, m, obs_clim(), clim_pooled(d$date, lf$value))
  }
  sk_user <- reactive(skill_of(lifted()))
  sk_ref  <- reactive(skill_of(lifted_ref()))

  output$metrics <- renderTable({
    validate(need(sk_user()[["n"]] >= 3, "Too few withheld days with observed SM5. Pick another year or re-draw."))
    tab <- data.frame(Metric = SKILL_LABELS, Lifted = format_skill(sk_user()), check.names = FALSE)
    if (modified()) {
      names(tab)[2] <- "Your coefficients"
      tab[["Paper coefficients"]] <- format_skill(sk_ref())
    }
    tab
  }, striped = TRUE, spacing = "s")

  output$badge <- renderUI({
    ub <- sk_user()[["ubRMSE"]]
    if (is.na(ub)) return(NULL)
    ok <- ub <= UBRMSE_TARGET
    span(class = paste("badge", if (ok) "bg-success" else "bg-danger"),
         sprintf("ubRMSE %.3f %s %.2f m³/m³ (paper target)", ub, if (ok) "≤" else ">", UBRMSE_TARGET))
  })

  output$station_info <- renderUI({
    m <- META[META$code == input$station, ]
    tags$div(class = "small text-muted mt-2",
             sprintf("%s | %s | %s", m$site_id, m$network,
                     if (is.na(m$lat) || is.na(m$lon)) "no coordinates" else sprintf("%.3f, %.3f", m$lat, m$lon)),
             if (!is.null(m$lift_decision)) tags$br(), if (!is.null(m$lift_decision)) paste("Pipeline decision:", m$lift_decision))
  })

  output$map <- renderLeaflet({
    mp <- leaflet(options = leafletOptions(zoomControl = FALSE, attributionControl = FALSE)) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      fitBounds(-114.5, 40.5, -95.5, 49.5)
    bnd <- "data/domain/umrb_boundary.geojson"
    if (file.exists(bnd) && requireNamespace("sf", quietly = TRUE)) {
      mp <- addPolylines(mp, data = sf::st_read(bnd, quiet = TRUE), color = PAL$sm20, weight = 1.5)
    }
    mp
  })

  observe({
    sel <- input$station
    m   <- META[!is.na(META$lat) & !is.na(META$lon), , drop = FALSE]
    if (!nrow(m)) return(invisible(NULL))
    leafletProxy("map") %>%
      clearGroup("stn") %>%
      addCircleMarkers(data = m, lng = ~lon, lat = ~lat, layerId = ~code, group = "stn",
                       label = ~paste0(code, " (", state, ")"),
                       radius = ifelse(m$code == sel, 8, 5),
                       fillColor = ifelse(m$code == sel, PAL$station_sel, PAL$station),
                       color = "white", weight = 1.5, fillOpacity = 1)
  })

  observeEvent(input$map_marker_click, {
    updateSelectInput(session, "station", selected = input$map_marker_click$id)
  })

  output$ts <- renderPlotly({
    d <- stn()
    xr <- if (input$experiment == "proxy") {
      range(d$date[!is.na(d$sm5_obs)])
    } else {
      req(input$year)
      as.Date(paste0(input$year, c("-04-20", "-11-10")))
    }
    ts_plot(d, api_user(), is_gap(), lifted(),
            lifted_ref = if (modified()) lifted_ref() else NULL,
            show_all = input$show_all, xrange = xr)
  })
}

shinyApp(ui, server)
