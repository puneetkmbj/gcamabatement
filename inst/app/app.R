library(shiny)
library(gcamabatement)

options(shiny.maxRequestSize = 2000 * 1024^2)
start_path <- getOption("gcamabatement.start_path", Sys.getenv("GCAMABATEMENT_FILE", ""))
if (is.null(start_path)) start_path <- ""

palette_choices <- c("Default" = "default", "Colour-blind safe" = "colour-blind",
                     "Greyscale" = "greyscale", "Muted" = "muted", "Custom" = "custom")
# Default period for a cumulative chart: from 2025 (or the first year) to the last.
keep_period <- function(value, years) {
  if (!is.null(value) && value[1] >= min(years) && value[2] <= max(years)) return(value)
  c(if (2025 %in% years) 2025 else min(years), max(years))
}
sector_names <- c(Total = "Start and end bars", Growth = "Reference growth")
# SVG needs the svglite package.
formats <- c("PNG" = "png", "PDF" = "pdf", if (requireNamespace("svglite", quietly = TRUE)) c("SVG" = "svg"))

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background: #F5F7FA; color: #1F2933; }
    .well { background: #FFFFFF; border: 1px solid #E4E7EB; box-shadow: none; }
    .note { color: #8A4B08; font-size: 13px; margin: 4px 0; }
    .ok { color: #1B7F4D; font-size: 13px; }
    .tab-content { background: #FFFFFF; padding: 12px; border: 1px solid #E4E7EB; border-top: 0; }
    details { margin: 6px 0 10px; }
    details summary { cursor: pointer; font-weight: 600; margin-bottom: 8px; }
    .picker { display: flex; align-items: center; gap: 8px; margin: 3px 0; font-size: 13px; }
    .picker input[type=color] { width: 34px; height: 22px; padding: 0; border: 1px solid #CBD2D9; background: none; }
    .names { font-size: 12px; color: #52606D; max-height: 160px; overflow-y: auto; }
  "))),
  titlePanel("GCAM abatement charts"),
  sidebarLayout(
    sidebarPanel(width = 2,
      fileInput("file", "GCAM project file (.dat)", accept = c(".dat", ".proj")),
      actionLink("example", "Or use illustrative example data"),
      br(), br(),
      radioButtons("type", "Chart", c("Waterfall (one year)" = "waterfall", "Wedge (full time series)" = "wedge",
                                      "Cumulative waterfall (period)" = "cumulative")),
      uiOutput("controls"),
      checkboxInput("credit", "Credit electricity saved in buildings to Buildings", TRUE),
      hr(),
      tags$details(
        tags$summary("Sector grouping"),
        helpText("Move a GCAM sector to another chart sector. Totals don't change."),
        selectizeInput("move_sector", "GCAM sector", choices = NULL),
        selectInput("move_to", "Move to", chart_sectors()),
        actionButton("move", "Move", class = "btn-sm"),
        uiOutput("moves")
      ),
      tags$details(
        tags$summary("Colours"),
        selectInput("palette", "Palette", palette_choices, "default"),
        uiOutput("pickers"),
        downloadLink("save_palette", "Save colours"),
        fileInput("palette_file", "Load colours (.csv)", accept = ".csv")
      ),
      tags$details(
        tags$summary("Titles and labels"),
        textInput("title", "Title", placeholder = "Automatic"),
        checkboxInput("show_subtitle", "Show subtitle", TRUE),
        conditionalPanel("input.show_subtitle",
          textInput("subtitle", "Subtitle", placeholder = "Automatic")),
        sliderInput("text_size", "Text size", min = 0.8, max = 1.6, value = 1, step = 0.1),
        numericInput("min_value", "Label wedges of at least (MtCO2e)", 0.5, min = 0, step = 0.5),
        textAreaInput("labels", "Rename wedges and sectors", rows = 4,
                      placeholder = "Renewables & Turbine Efficiency = Renewables\nCDR = Carbon removal"),
        tags$details(tags$summary(style = "font-weight: normal; font-size: 12px;", "Names on this chart"),
                     uiOutput("names"))
      ),
      tags$details(
        tags$summary("Export"),
        selectInput("format", "Format", formats),
        fluidRow(column(6, numericInput("width", "Width (in)", 13, min = 4, max = 30, step = 0.5)),
                 column(6, numericInput("height", "Height (in)", 7.5, min = 3, max = 20, step = 0.5))),
        conditionalPanel("input.format == 'png'",
          numericInput("dpi", "Resolution (dpi)", 200, min = 72, max = 600, step = 50))
      ),
      downloadButton("chart_file", "Chart"),
      downloadButton("csv", "Wedges (CSV)")
    ),
    mainPanel(width = 10,
      uiOutput("status"),
      tabsetPanel(
        tabPanel("Chart", div(style = "overflow-x: auto;", imageOutput("chart", width = "1200px", height = "auto"))),
        tabPanel("Wedge table", tableOutput("table")),
        tabPanel("Checks", tableOutput("checks"))
      )
    )
  )
)

server <- function(input, output, session) {
  # The most recent choice wins: an uploaded file or the example data.
  source <- reactiveVal(if (nzchar(start_path)) "start" else "none")
  observeEvent(input$file, source("upload"))
  observeEvent(input$example, source("example"))

  # Sector grouping: GCAM sectors moved to another chart sector.
  overrides <- reactiveVal(character(0))
  observeEvent(project(), overrides(character(0)))
  observe({
    req(project())
    sectors <- list_sectors(project(), overrides())
    choices <- stats::setNames(sectors$sector, sprintf("%s (%s)", sectors$sector, sectors$group))
    updateSelectizeInput(session, "move_sector", choices = choices, selected = isolate(input$move_sector), server = TRUE)
  })
  observeEvent(input$move, {
    req(input$move_sector)
    updated <- overrides()
    updated[[input$move_sector]] <- input$move_to
    # A sector moved back to its usual chart sector needs no override.
    default <- list_sectors(project())
    usual <- default$group[default$sector == input$move_sector]
    if (identical(usual, input$move_to)) updated <- updated[names(updated) != input$move_sector]
    overrides(updated)
  })
  observeEvent(input$reset_moves, overrides(character(0)))
  output$moves <- renderUI({
    moved <- overrides()
    if (!length(moved)) return(NULL)
    tagList(
      div(class = "names", style = "margin-top: 8px;",
          lapply(names(moved), function(s) div(sprintf("%s \u2192 %s", s, moved[[s]])))),
      actionLink("reset_moves", "Undo all moves")
    )
  })

  project <- reactive({
    switch(source(),
           upload = read_gcam_project(input$file$datapath),
           example = example_project(),
           start = read_gcam_project(start_path),
           NULL)
  })

  output$controls <- renderUI({
    req(project())
    scenarios <- list_scenarios(project())
    regions <- list_regions(project())
    tagList(
      selectInput("reference", "Reference scenario", scenarios, scenarios[1]),
      selectInput("scenario", "Comparison scenario", scenarios, scenarios[length(scenarios)]),
      selectInput("region", "Region", c("All regions", regions),
                  if (length(regions) == 1) regions else "All regions"),
      uiOutput("year_controls")
    )
  })

  wedges <- reactive({
    req(project(), input$reference, input$scenario, input$region)
    validate(need(input$reference != input$scenario, "Choose two different scenarios."))
    region <- if (input$region == "All regions") NULL else input$region
    moved <- overrides()
    compute_wedges(project(), input$reference, input$scenario, region = region,
                   credit_building_electricity = input$credit,
                   sector_overrides = if (length(moved)) moved else NULL)
  })

  output$year_controls <- renderUI({
    years <- unique(wedges()$wedges$year)
    # Keep the chosen years when the scenarios or region change.
    keep <- function(value, choices, fallback) if (!is.null(value) && value %in% choices) value else fallback
    tagList(
      # A wedge chart shows every year, so only the waterfall needs a target year.
      conditionalPanel("input.type == 'waterfall'",
        selectInput("year", "Target year", rev(years), keep(isolate(input$year), years, max(years)))),
      conditionalPanel("input.type != 'cumulative'",
        selectInput("base_year", "Base year", years[-length(years)],
                    keep(isolate(input$base_year), years[-length(years)], years[1]))),
      conditionalPanel("input.type == 'cumulative'",
        sliderInput("period", "Period", min = min(years), max = max(years), step = 1, sep = "",
                    value = keep_period(isolate(input$period), years)))
    )
  })

  # Colours: a palette, then any sector changed with its colour picker.
  colours <- reactiveVal(chart_palettes("default"))
  redraw_pickers <- reactiveVal(0)
  observeEvent(input$palette, {
    if (input$palette != "custom") {
      colours(chart_palettes(input$palette))
      redraw_pickers(redraw_pickers() + 1)
    }
  })
  observeEvent(input$colour_pick, {
    updated <- colours()
    updated[[input$colour_pick$sector]] <- input$colour_pick$value
    colours(updated)
    updateSelectInput(session, "palette", selected = "custom")
  })
  observeEvent(input$palette_file, {
    loaded <- tryCatch(read_palette(input$palette_file$datapath), error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      NULL
    })
    req(loaded)
    colours(loaded)
    updateSelectInput(session, "palette", selected = "custom")
    redraw_pickers(redraw_pickers() + 1)
  })
  output$pickers <- renderUI({
    redraw_pickers()
    current <- isolate(colours())
    lapply(names(current), function(sector) {
      div(class = "picker",
          tags$input(type = "color", value = current[[sector]],
                     onchange = sprintf("Shiny.setInputValue('colour_pick', {sector: '%s', value: this.value}, {priority: 'event'})",
                                        sector)),
          if (sector %in% names(sector_names)) sector_names[[sector]] else sector)
    })
  })
  output$save_palette <- downloadHandler(
    filename = "chart_colours.csv",
    content = function(file) save_palette(colours(), file)
  )

  output$names <- renderUI({
    w <- wedges()$wedges
    names <- c(unique(as.character(w$group)), unique(w$wedge))
    div(class = "names", lapply(unique(names), div))
  })

  style <- reactive({
    subtitle <- if (!isTRUE(input$show_subtitle)) FALSE else if (nzchar(trimws(input$subtitle))) input$subtitle else NULL
    list(colours = colours(),
         labels = parse_labels(input$labels),
         title = if (nzchar(trimws(input$title))) input$title else NULL,
         subtitle = subtitle,
         text_size = input$text_size,
         min_value = if (is.na(input$min_value)) 0.5 else input$min_value)
  })

  cumulative <- reactive({
    req(input$period)
    validate(need(input$period[1] < input$period[2], "Choose a period of at least two years."))
    cumulative_wedges(wedges(), input$period[1], input$period[2])
  })

  chart <- reactive({
    if (identical(input$type, "cumulative")) {
      return(do.call(plot_waterfall, c(list(cumulative()), style())))
    }
    req(input$base_year)
    if (identical(input$type, "wedge")) {
      return(do.call(plot_wedges, c(list(wedges(), base_year = as.numeric(input$base_year)), style())))
    }
    req(input$year)
    validate(need(as.numeric(input$base_year) < as.numeric(input$year),
                  "The base year must be before the target year."))
    do.call(plot_waterfall, c(list(wedges(), as.numeric(input$year), as.numeric(input$base_year)), style()))
  })

  # Export size, kept within sensible limits.
  size <- reactive({
    clamp <- function(x, lo, hi, default) if (is.null(x) || is.na(x)) default else min(max(x, lo), hi)
    list(width = clamp(input$width, 4, 30, 13), height = clamp(input$height, 3, 20, 7.5),
         dpi = clamp(input$dpi, 72, 600, 200))
  })

  output$status <- renderUI({
    if (is.null(project())) return(p("Upload a .dat project file, or use the illustrative example data, to begin."))
    w <- wedges()
    tagList(
      if (source() == "example") div(class = "note", "Illustrative example data: all numbers are invented and represent no real region or study."),
      div(class = "ok", sprintf("Wedges match the scenario difference (largest gap %.1e MtCO2e).", max(abs(w$checks$gap)))),
      lapply(w$notes, function(n) div(class = "note", n))
    )
  })

  # The preview is the exported chart itself, drawn 1200 pixels wide (at double
  # density for sharp screens), so it has the same proportions and text scale.
  output$chart <- renderImage({
    file <- tempfile(fileext = ".png")
    save_chart(chart(), file, width = size()$width, height = size()$height, dpi = 2400 / size()$width)
    list(src = file, width = 1200, height = round(1200 * size()$height / size()$width), alt = "Abatement chart")
  }, deleteFile = TRUE)
  table <- reactive(if (identical(input$type, "cumulative")) wedge_table(cumulative()) else wedge_table(wedges()))
  output$table <- renderTable(as.data.frame(table(), check.names = FALSE), digits = 1)
  output$checks <- renderTable(as.data.frame(wedges()$checks), digits = 3)

  output$chart_file <- downloadHandler(
    filename = function() {
      if (identical(input$type, "wedge")) {
        sprintf("wedges_%s_vs_%s.%s", input$reference, input$scenario, input$format)
      } else if (identical(input$type, "cumulative")) {
        sprintf("cumulative_%s_vs_%s_%d-%d.%s", input$reference, input$scenario,
                input$period[1], input$period[2], input$format)
      } else {
        sprintf("waterfall_%s_vs_%s_%s.%s", input$reference, input$scenario, input$year, input$format)
      }
    },
    content = function(file) {
      # save_chart picks the format from the extension, which the temporary file may lack.
      out <- paste0(tempfile(), ".", input$format)
      save_chart(chart(), out, width = size()$width, height = size()$height, dpi = size()$dpi)
      file.copy(out, file, overwrite = TRUE)
    }
  )
  output$csv <- downloadHandler(
    filename = function() {
      if (identical(input$type, "cumulative")) {
        sprintf("cumulative_wedges_%s_vs_%s_%d-%d.csv", input$reference, input$scenario, input$period[1], input$period[2])
      } else {
        sprintf("wedges_%s_vs_%s.csv", input$reference, input$scenario)
      }
    },
    content = function(file) utils::write.csv(table(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
