# Guatemala Sampling Locality Manager - Phase 1

library(shiny)
library(ggplot2)
library(leaflet)

accessible_points <- load_accessible_points()
initial_selected <- load_selected_sites()

ui <- fluidPage(
  titlePanel("Guatemala Sampling Locality Manager"),
  wellPanel(
    fluidRow(
      column(
        width = 6,
        checkboxInput(
          inputId = "show_accessible",
          label = "Show all accessible points on map",
          value = FALSE
        )
      ),
      column(
        width = 6,
        div(
          style = "text-align: right; padding-top: 6px; font-weight: 600;",
          textOutput("selected_count", inline = TRUE)
        )
      )
    )
  ),
  fluidRow(
    column(
      width = 6,
      h4("Environmental Space (PC1 vs. PC2)"),
      plotOutput(
        outputId = "pc_plot",
        height = "540px",
        dblclick = "pc_dblclick",
        brush = brushOpts(
          id = "pc_brush",
          resetOnNew = TRUE
        )
      ),
      helpText(
        "Drag a box and double-click to zoom; double-click without a box",
        "to reset zoom."
      )
    ),
    column(
      width = 6,
      h4("Geographic Space (Guatemala)"),
      leafletOutput(
        outputId = "site_map",
        height = "540px"
      )
    )
  )
)

server <- function(input, output, session) {
  selected_sites <- reactiveVal(initial_selected)
  pc_ranges <- reactiveValues(x = NULL, y = NULL)

  output$selected_count <- renderText({
    sprintf("Selected: %d", nrow(selected_sites()))
  })

  observeEvent(input$pc_dblclick, {
    brush <- input$pc_brush
    if (!is.null(brush)) {
      pc_ranges$x <- c(brush$xmin, brush$xmax)
      pc_ranges$y <- c(brush$ymin, brush$ymax)
    } else {
      pc_ranges$x <- NULL
      pc_ranges$y <- NULL
    }
  })

  output$pc_plot <- renderPlot({
    build_pc_plot(
      accessible_df = accessible_points,
      selected_df = selected_sites(),
      alpha = DEFAULT_ACCESSIBLE_ALPHA,
      xlim = pc_ranges$x,
      ylim = pc_ranges$y
    )
  })

  output$site_map <- renderLeaflet({
    build_base_map(
      accessible_df = accessible_points,
      selected_df = isolate(selected_sites())
    )
  })

  observeEvent(selected_sites(), {
    leafletProxy("site_map") |>
      clearGroup(GROUP_SELECTED) |>
      add_selected_markers(selected_sites())
  }, ignoreInit = TRUE)

  observeEvent(input$show_accessible, {
    proxy <- leafletProxy("site_map") |>
      clearGroup(GROUP_ACCESSIBLE)

    if (isTRUE(input$show_accessible)) {
      proxy |>
        add_accessible_markers(accessible_points) |>
        clearGroup(GROUP_SELECTED) |>
        add_selected_markers(selected_sites())
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui = ui, server = server)
