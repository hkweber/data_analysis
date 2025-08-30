# File: interactive/R/mod_data_select.R
# Shiny module for series selection and dynamic cell/cycle pickers

library(shiny)
library(shinyWidgets)

# UI function for the data selection module
dataSelectUI <- function(id) {
  ns <- NS(id)
  tagList(
    pickerInput(ns("series"), "Series",
                choices  = names(series_cfg),
                selected = names(series_cfg)[1],
                multiple = TRUE,
                options = list(`actions-box` = TRUE, `selectedTextFormat` = "count > 1", size = 8)
    ),
    actionButton(ns("refresh"), "Refresh data", class = "btn-primary"),
    actionButton(ns("clear_cache"), "Clear cache", class = "btn-warning", style = "margin-left: 6px;"),
    hr(),
    # Outputs for dynamic UI (populated in server: cell and cycle selectors)
    uiOutput(ns("cell_ui")),
    uiOutput(ns("cycle_ui"))
  )
}

# Server function for the data selection module
dataSelectServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Cache-busting reactive value (incremented on clear)
    cache_bump <- reactiveVal(0L)
    
    # Clear cache observer: resets any cached data and forces reload
    observeEvent(input$clear_cache, {
      # Clear cached data environments (if used)
      if (exists(".tb_cache", inherits = TRUE)) {
        try(rm(list = ls(envir = .tb_cache), envir = .tb_cache), silent = TRUE)
      }
      if (exists(".meta_cache", inherits = TRUE)) {
        try(rm(list = ls(envir = .meta_cache), envir = .meta_cache), silent = TRUE)
      }
      cache_bump(cache_bump() + 1L)
      showNotification("Cleared cache and reloaded data.", type = "message")
    })
    
    # Reactive expression to load/update data when series or refresh changes (or cache cleared)
    data_info <- eventReactive(list(input$series, input$refresh, cache_bump()), {
      req(length(input$series) >= 1)
      # Use the Arrow helper to get all cycle-level data for selected series (no cell/cycle filter here)
      ce_all <- ce_by_cycle(series = input$series)   # full CE data for selected series
      # Prepare lists for UI choices:
      # Distinct cell labels (with series) and all cycles across series
      labs_df <- ce_all %>%
        distinct(series, label) %>%
        arrange(series, label) %>%
        mutate(cell_key = paste(series, label, sep = "||"))
      cycles_all <- sort(unique(ce_all$cycle))
      # Also prepare a color palette for cells (if needed globally)
      cols <- build_palette(sort(unique(labs_df$label)))  # reuse existing palette function
      # Return a list of data and choices
      list(ce = ce_all, labs = labs_df, cycles = cycles_all, cols = cols)
    }, ignoreNULL = FALSE)
    
    # Render UI for cell and cycle pickers based on loaded data
    output$cell_ui <- renderUI({
      labs <- data_info()$labs
      # Group choices by series name
      choices_split <- split(setNames(labs$cell_key, labs$label), labs$series)
      pickerInput(session$ns("cells"), "Cells",
                  choices  = choices_split,
                  selected = labs$cell_key,   # default select all cells
                  multiple = TRUE,
                  options = list(`actions-box` = TRUE, liveSearch = TRUE,
                                 `selectedTextFormat` = "count > 1", size = 10)
      )
    })
    output$cycle_ui <- renderUI({
      cycles <- data_info()$cycles
      pickerInput(session$ns("cycles"), "Cycles",
                  choices  = cycles,
                  selected = cycles,         # default select all cycles
                  multiple = TRUE,
                  options = list(`actions-box` = TRUE, `selectedTextFormat` = "count > 3")
      )
    })
    
    # Define reactive values for selected cells and cycles (with safe fallbacks)
    cells_sel <- reactive({
      # If no cell selected, use all cell keys (from labs)
      sel <- input$cells
      if (is.null(sel) || length(sel) == 0) {
        sel <- data_info()$labs$cell_key   # all cells by default
      }
      sel
    })
    cycles_sel <- reactive({
      sel <- input$cycles
      if (is.null(sel) || length(sel) == 0) {
        sel <- data_info()$cycles         # all cycles by default
      }
      # Ensure numeric sorted
      sort(as.integer(sel))
    })
    
    # Return reactive results that the main app can use
    return(list(
      ce_data    = reactive(data_info()$ce),   # full CE summary for selected series
      cols       = reactive(data_info()$cols), # color palette for labels
      cells_sel  = cells_sel,
      cycles_sel = cycles_sel
    ))
  })
}
