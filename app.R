# Guatemala Sampling Locality Manager - Phase 2

library(shiny)
library(ggplot2)
library(leaflet)

accessible_points <- load_accessible_points()
accessible_ids <- accessible_points$site_id
initial_selected <- load_selected_sites()
initial_n_priority <- clamp_n_priority(
  DEFAULT_N_PRIORITY,
  nrow(initial_selected)
)

ui <- fluidPage(
  titlePanel("Guatemala Sampling Locality Manager"),
  wellPanel(
    fluidRow(
      column(
        width = 3,
        numericInput(
          inputId = "n_priority",
          label = "Priority / Sampled rows (first N)",
          value = initial_n_priority,
          min = 0,
          max = nrow(initial_selected),
          step = 1
        )
      ),
      column(
        width = 3,
        sliderInput(
          inputId = "accessible_alpha",
          label = "Accessible points alpha",
          min = 0.05,
          max = 1.0,
          value = DEFAULT_ACCESSIBLE_ALPHA,
          step = 0.05
        )
      ),
      column(
        width = 3,
        div(
          style = "padding-top: 24px;",
          checkboxInput(
            inputId = "show_accessible",
            label = "Show all accessible points on map",
            value = FALSE
          )
        )
      ),
      column(
        width = 3,
        div(
          style = "text-align: right; padding-top: 12px;",
          div(
            style = "font-weight: 600; margin-bottom: 6px;",
            textOutput("selected_count", inline = TRUE)
          ),
          downloadButton(
            outputId = "download_csv",
            label = "Download CSV",
            class = "btn-sm btn-primary"
          )
        )
      )
    ),
    fluidRow(
      column(
        width = 5,
        fileInput(
          inputId = "upload_sites",
          label = "Upload additional sites (.csv)",
          accept = ".csv"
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
        click = "pc_click",
        dblclick = "pc_dblclick",
        hover = hoverOpts(
          id = "pc_hover",
          delay = 150,
          delayType = "throttle"
        ),
        brush = brushOpts(
          id = "pc_brush",
          resetOnNew = TRUE
        )
      ),
      helpText(
        "Single-click a point to select/deselect (rows 1:N are locked).",
        "Drag a box + double-click to zoom; double-click to reset."
      ),
      div(
        style = paste0(
          "background-color: #f8f9fa; border: 1px solid #dee2e6; ",
          "border-radius: 4px; padding: 8px 10px; font-family: monospace; ",
          "font-size: 12px;"
        ),
        textOutput("point_info", inline = TRUE)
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
  ),
  hr(),
  h4("Selected Sites & Promotion"),
  wellPanel(
    fluidRow(
      column(
        width = 5,
        selectInput(
          inputId = "promote_site_id",
          label = "Planned / Uploaded site to promote (rows > N)",
          choices = get_planned_site_ids(
            initial_selected,
            initial_n_priority
          )
        )
      ),
      column(
        width = 4,
        div(
          style = "padding-top: 25px;",
          actionButton(
            inputId = "promote_btn",
            label = "Mark as Sampled (Move Up)",
            class = "btn-warning"
          )
        )
      )
    )
  ),
  div(
    style = "max-height: 380px; overflow-y: auto; margin-bottom: 24px;",
    tableOutput("selected_table")
  )
)

server <- function(input, output, session) {
  selected_sites <- reactiveVal(initial_selected)
  n_priority_val <- reactiveVal(initial_n_priority)
  pc_ranges <- reactiveValues(x = NULL, y = NULL)
  active_point <- reactiveVal(NULL)

  observeEvent(input$n_priority, {
    n_priority_val(
      clamp_n_priority(input$n_priority, nrow(selected_sites()))
    )
  }, ignoreInit = TRUE)

  observeEvent(selected_sites(), {
    n_rows <- nrow(selected_sites())
    updateNumericInput(session, "n_priority", max = n_rows)
    if (n_priority_val() > n_rows) {
      n_priority_val(n_rows)
      updateNumericInput(session, "n_priority", value = n_rows)
    }
  }, ignoreInit = TRUE)

  observe({
    planned_ids <- get_planned_site_ids(
      selected_sites(),
      n_priority_val()
    )
    current <- isolate(input$promote_site_id)
    chosen <- if (!is.null(current) && current %in% planned_ids) {
      current
    } else if (length(planned_ids) > 0L) {
      planned_ids[1L]
    } else {
      character(0)
    }
    updateSelectInput(
      session,
      "promote_site_id",
      choices = planned_ids,
      selected = chosen
    )
  })

  observeEvent(input$upload_sites, {
    req(input$upload_sites$datapath)
    res <- tryCatch(
      append_uploaded_sites(
        path = input$upload_sites$datapath,
        selected_df = selected_sites(),
        accessible_df = accessible_points
      ),
      error = function(e) {
        showNotification(
          conditionMessage(e),
          type = "error",
          duration = 6
        )
        NULL
      }
    )
    if (is.null(res)) {
      return()
    }
    if (res$n_added > 0L) {
      selected_sites(res$data)
      msg <- if (res$n_skipped > 0L) {
        sprintf(
          "Added %d uploaded site(s) (%d duplicate skipped).",
          res$n_added,
          res$n_skipped
        )
      } else {
        sprintf("Added %d uploaded site(s).", res$n_added)
      }
      showNotification(msg, type = "message", duration = 4)
    } else {
      showNotification(
        "No new sites added (all uploaded site_id(s) already selected).",
        type = "warning",
        duration = 4
      )
    }
  })

  output$selected_count <- renderText({
    sprintf("Selected: %d", nrow(selected_sites()))
  })

  output$point_info <- renderText({
    format_point_info(active_point())
  })

  observeEvent(input$pc_hover, {
    pool <- build_clickable_pool(accessible_points, selected_sites())
    hit <- nearPoints(
      df = pool,
      coordinfo = input$pc_hover,
      xvar = "PC1",
      yvar = "PC2",
      threshold = 10,
      maxpoints = 1
    )
    if (nrow(hit) > 0L) {
      active_point(hit[1L, , drop = FALSE])
    }
  })

  observeEvent(input$pc_click, {
    pool <- build_clickable_pool(accessible_points, selected_sites())
    hit <- nearPoints(
      df = pool,
      coordinfo = input$pc_click,
      xvar = "PC1",
      yvar = "PC2",
      threshold = 8,
      maxpoints = 1
    )
    if (nrow(hit) == 0L) {
      return()
    }
    active_point(hit[1L, , drop = FALSE])
    res <- toggle_site_selection(
      selected_df = selected_sites(),
      accessible_df = accessible_points,
      site_id = hit$site_id[1L],
      n_priority = n_priority_val()
    )
    if (res$action == "locked") {
      showNotification(
        sprintf(
          "Site %s (row %d) is a locked Priority/Sampled site.",
          res$site_id,
          res$row_index
        ),
        type = "warning",
        duration = 3
      )
    } else if (res$action %in% c("added", "removed")) {
      selected_sites(res$data)
    }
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

  observeEvent(input$promote_btn, {
    res <- promote_site_to_priority(
      selected_df = selected_sites(),
      site_id = input$promote_site_id,
      n_priority = n_priority_val()
    )
    if (!isTRUE(res$promoted)) {
      showNotification(
        "No planned or uploaded site selected to promote.",
        type = "message",
        duration = 3
      )
      return()
    }
    selected_sites(res$data)
    n_priority_val(res$n_priority)
    updateNumericInput(
      session,
      "n_priority",
      value = res$n_priority,
      max = nrow(res$data)
    )
    showNotification(
      sprintf(
        "Promoted %s to Priority/Sampled (row %d).",
        res$site_id,
        res$n_priority
      ),
      type = "message",
      duration = 3
    )
  })

  output$pc_plot <- renderPlot({
    build_pc_plot(
      accessible_df = accessible_points,
      selected_df = selected_sites(),
      alpha = input$accessible_alpha,
      xlim = pc_ranges$x,
      ylim = pc_ranges$y,
      n_priority = n_priority_val()
    )
  })

  output$site_map <- renderLeaflet({
    build_base_map(
      accessible_df = accessible_points,
      selected_df = isolate(selected_sites()),
      n_priority = isolate(n_priority_val())
    )
  })

  observeEvent(list(selected_sites(), n_priority_val()), {
    leafletProxy("site_map") |>
      clearGroup(GROUP_SELECTED) |>
      add_selected_markers(
        selected_sites(),
        n_priority = n_priority_val(),
        accessible_ids = accessible_ids
      )
  }, ignoreInit = TRUE)

  observeEvent(input$show_accessible, {
    proxy <- leafletProxy("site_map") |>
      clearGroup(GROUP_ACCESSIBLE)

    if (isTRUE(input$show_accessible)) {
      proxy |>
        add_accessible_markers(accessible_points) |>
        clearGroup(GROUP_SELECTED) |>
        add_selected_markers(
          selected_sites(),
          n_priority = n_priority_val(),
          accessible_ids = accessible_ids
        )
    }
  }, ignoreInit = TRUE)

  output$selected_table <- renderTable(
    {
      build_selected_table(
        selected_sites(),
        n_priority = n_priority_val(),
        accessible_ids = accessible_ids
      )
    },
    striped = TRUE,
    hover = TRUE,
    bordered = TRUE,
    spacing = "xs",
    digits = 4
  )

  output$download_csv <- downloadHandler(
    filename = function() {
      sprintf("selected_sites_%s.csv", format(Sys.Date(), "%Y-%m-%d"))
    },
    content = function(file) {
      utils::write.csv(selected_sites(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
