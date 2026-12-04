## Map tab: choropleths by economy with Natural Earth boundaries (no tiles)

mod_map_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      radioButtons(ns("stat"), "Map", c("Share of firms in a configuration" = "share",
                                        "Weighted mean of an outcome" = "mean", "Number of firms" = "n")),
      conditionalPanel("input.stat == 'share'", ns = ns, selectInput(ns("configuration"), "Configuration", NULL)),
      conditionalPanel("input.stat == 'mean'", ns = ns, selectInput(ns("outcome"), "Outcome", NULL)),
      radioButtons(ns("kind"), "View", c("Publication map" = "static", "Interactive" = "leaflet"), inline = TRUE),
      downloadButton(ns("dl_png"), "PNG"), downloadButton(ns("dl_pdf"), "PDF"),
      helpText("Boundaries: Natural Earth 1:110m (public domain), with no third-party map tiles,",
               "so the maps can be published without licence restrictions.")
    ),
    bslib::card(
      bslib::card_body(conditionalPanel("input.kind == 'static'", ns = ns, plotOutput(ns("map"), height = "480px")),
                       conditionalPanel("input.kind == 'leaflet'", ns = ns, leaflet::leafletOutput(ns("leaflet"), height = "480px"))),
      textOutput(ns("unmapped"))),
    bslib::card(bslib::card_header("By economy"), DT::DTOutput(ns("table")))
  )
}

mod_map_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    observe({
      updateSelectInput(session, "configuration", choices = state$spec$configurations %||% character(0),
                        selected = utils::tail(state$spec$configurations, 1L))
      d <- state$built %||% state$data
      num <- if (is.null(d)) character(0) else app_numeric_columns(d, unlist(state$roles))
      updateSelectInput(session, "outcome", choices = num, selected = default_outcomes(num)[1])
    })
    stat <- reactive({
      iso <- state$roles$iso3
      need_step(!is.null(state$data), "Load a data set.")
      need_step(!is.null(iso), "Set the ISO3 column in the Data tab (for example 'iso3').")
      if (input$stat == "share") need_step(!is.null(state$built), "Build an index first (Index tab).")
      if (input$stat == "mean") req(input$outcome)
      d <- if (input$stat == "n") state$data else state$built %||% state$data
      app_country_stat(d, iso, input$stat, spec = state$spec, configuration = input$configuration,
                       outcome = input$outcome, weights = state$roles$weights)
    })
    title <- reactive(switch(input$stat, share = paste("Share in", input$configuration),
                             mean = paste("Mean", input$outcome), n = "Firms"))
    joined <- reactive(app_map_join(stat()))
    static_map <- reactive(app_map_plot(joined(), title(), percent = input$stat == "share"))
    output$map <- renderPlot(static_map())
    output$leaflet <- leaflet::renderLeaflet(app_map_leaflet(joined(), title(), percent = input$stat == "share"))
    output$unmapped <- renderText({
      u <- joined()$unmapped
      if (length(u)) paste("Economies with data but no boundary at this scale:", paste(u, collapse = ", ")) else ""
    })
    output$table <- DT::renderDT({
      s <- stat(); ly <- app_map_layers()
      s$economy <- c(ly$countries$name, ly$points$name)[match(s$iso3, c(ly$countries$iso3, ly$points$iso3))]
      app_dt(s[, c("iso3", "economy", "value", "n")], page = 15L)
    })
    save_map <- function(file, device) ggplot2::ggsave(file, static_map(), width = 10, height = 5.6, device = device,
                                                       bg = "white")
    output$dl_png <- downloadHandler(function() "stratorient_map.png", function(file) save_map(file, "png"))
    output$dl_pdf <- downloadHandler(function() "stratorient_map.pdf", function(file) save_map(file, "pdf"))
  })
}
