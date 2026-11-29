library(shiny)
library(ggplot2)
library(dplyr)
library(nortest)

source("functions.R", local = TRUE)

# Brand & WCAG 2.2 AA accessibility choices:
# - Header: Nursery Teal (#2F7F7B) with white text
# - Sidebar/panels: Blush (#E8A0B4) or light accessible tint (#F9E6EC) with Nursery Teal (#2F7F7B) text
#   (adjusting background lightness/contrast where needed to keep >= 4.5:1 contrast with #2F7F7B text)
# - Main body: Cream (#FFF8EE) with Nursery Teal (#2F7F7B) headings
# - Buttons: Sunshine (#F2B705) with dark/Nursery Teal text for high contrast
# - Plot status: Colour-blind-safe Okabe-Ito / high-contrast palette + distinct point shapes
#   so analysts never rely on colour alone (avoiding red/green).

ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  tags$head(
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Nunito:wght@400;600;700;800&display=swap"
    ),
    tags$style(HTML("
      body {
        background-color: #FFF8EE;
        color: #1F5754;
        font-family: 'Nunito', sans-serif;
      }
      h1, h2, h3, h4, label {
        color: #2F7F7B;
        font-weight: 700;
      }
      .app-header {
        background-color: #2F7F7B;
        color: #FFFFFF;
        padding: 16px 24px;
        margin-bottom: 18px;
        border-radius: 6px;
      }
      .app-header h1 {
        color: #FFFFFF;
        margin: 0;
        font-size: 28px;
      }
      .app-header p {
        color: #FFFFFF;
        margin: 4px 0 0 0;
        font-size: 14px;
      }
      .sidebar-panel-custom {
        background-color: #F9E6EC;
        border: 2px solid #E8A0B4;
        border-radius: 6px;
        padding: 16px;
        color: #2F7F7B;
      }
      .card-box {
        background-color: #FFF8EE;
        border: 1.5px solid #2F7F7B;
        border-radius: 6px;
        padding: 14px;
        margin-bottom: 16px;
      }
      .btn-sunshine, .btn-default.btn-sunshine, .btn.btn-sunshine {
        background-color: #F2B705;
        color: #1A3F3D;
        border: 1.5px solid #2F7F7B;
        font-weight: 700;
      }
      .btn-sunshine:hover {
        background-color: #DCA500;
        color: #1A3F3D;
      }
    "))
  ),
  
  div(
    class = "app-header",
    h1("Residue Explorer"),
    p("ThinTin Toy Traders — Lubricant Residue Quality & Investigation Dashboard")
  ),
  
  sidebarLayout(
    sidebarPanel(
      class = "sidebar-panel-custom",
      fileInput(
        "file",
        "Upload Residue CSV File",
        accept = c(".csv", "text/csv")
      ),
      uiOutput("product_ui"),
      uiOutput("date_range_ui"),
      hr(),
      h4("Investigation Limits"),
      numericInput("run_threshold", "Run Threshold (ug/part)", value = 70, min = 0, step = 1),
      numericInput("run_length", "Consecutive Run Length", value = 3, min = 1, step = 1),
      numericInput("single_threshold", "Single Result Threshold (ug/part)", value = 140, min = 0, step = 1),
      hr(),
      uiOutput("flagged_select_ui"),
      actionButton("remove_selected", "Remove Selected Flagged Points", class = "btn-sunshine"),
      br(), br(),
      actionButton("reset_removed", "Restore All Removed Points", class = "btn-sunshine")
    ),
    
    mainPanel(
      div(
        class = "card-box",
        h3("Summary Metrics (Active Data in Selected Date Range)"),
        fluidRow(
          column(6, strong("Zero-Residue Count (= 0): "), textOutput("zero_count", inline = TRUE)),
          column(6, strong("Anderson-Darling p-value (Positive > 0): "), textOutput("ad_pval", inline = TRUE))
        ),
        br(),
        strong("Removed File Rows for Current Product & Date Range: "),
        textOutput("removed_rows_text", inline = TRUE)
      ),
      
      div(
        class = "card-box",
        h3("Residue Over Time (Production Days Only)"),
        plotOutput("timeseries_plot", click = "plot_click"),
        br(),
        downloadButton("dl_timeseries", "Download Time-Series Plot (PNG)", class = "btn-sunshine"),
        hr(),
        h4("Clicked Point Details"),
        tableOutput("clicked_point_table")
      ),
      
      div(
        class = "card-box",
        h3("Positive Residue Density Plot (> 0 ug/part)"),
        plotOutput("density_plot"),
        br(),
        downloadButton("dl_density", "Download Density Plot (PNG)", class = "btn-sunshine")
      )
    )
  )
)

server <- function(input, output, session) {
  removed_rows <- reactiveVal(integer(0))
  
  raw_data <- reactive({
    req(input$file)
    df <- read.csv(input$file$datapath, stringsAsFactors = FALSE, check.names = FALSE)
    validate(need(ncol(df) >= 2, "Uploaded file must contain a date column and at least one product column."))
    
    date_col <- names(df)[1]
    parsed_dates <- as.Date(df[[date_col]])
    validate(need(!all(is.na(parsed_dates)), "Could not parse the first column as dates (expected YYYY-MM-DD)."))
    
    df[[date_col]] <- parsed_dates
    df$source_row <- seq_len(nrow(df))
    df
  })
  
  output$product_ui <- renderUI({
    df <- raw_data()
    products <- setdiff(names(df), c(names(df)[1], "source_row"))
    validate(need(length(products) > 0, "No product columns found in the dataset."))
    selectInput("product", "Select Product", choices = products, selected = products[1])
  })
  
  output$date_range_ui <- renderUI({
    df <- raw_data()
    dates <- df[[1]][!is.na(df[[1]])]
    req(length(dates) > 0)
    dateRangeInput(
      "date_range",
      "Select Date Range",
      start = min(dates),
      end = max(dates),
      min = min(dates),
      max = max(dates)
    )
  })
  
  observeEvent(list(input$file, input$product), {
    removed_rows(integer(0))
  }, ignoreInit = TRUE)
  
  production_data <- reactive({
    df <- raw_data()
    req(input$product, input$date_range)
    
    date_col <- names(df)[1]
    prod_col <- input$product
    vals <- suppressWarnings(as.numeric(df[[prod_col]]))
    
    filtered <- df %>%
      mutate(residue = vals) %>%
      filter(
        !is.na(.data[[date_col]]),
        .data[[date_col]] >= input$date_range[1],
        .data[[date_col]] <= input$date_range[2],
        !is.na(residue)
      ) %>%
      arrange(.data[[date_col]], source_row)
    
    validate(need(nrow(filtered) > 0, "No production records found for this product in the selected date range."))
    
    flags <- flag_points(
      values = filtered$residue,
      run_threshold = input$run_threshold,
      run_length = input$run_length,
      single_threshold = input$single_threshold
    )
    
    filtered %>%
      mutate(
        flagged = flags,
        status = ifelse(flagged, "Flagged for Investigation", "Within Spec")
      )
  })
  
  output$flagged_select_ui <- renderUI({
    df <- production_data()
    flagged_df <- df %>% filter(flagged)
    if (nrow(flagged_df) == 0) {
      return(helpText("No flagged points under current thresholds."))
    }
    choices <- setNames(
      flagged_df$source_row,
      paste0("Row ", flagged_df$source_row, " (", format(flagged_df[[1]], "%Y-%m-%d"), ": ", flagged_df$residue, " ug)")
    )
    checkboxGroupInput("flagged_to_remove", "Flagged Points (Select to Remove)", choices = choices)
  })
  
  observeEvent(input$remove_selected, {
    req(input$flagged_to_remove)
    to_rem <- as.integer(input$flagged_to_remove)
    removed_rows(unique(c(removed_rows(), to_rem)))
  })
  
  observeEvent(input$reset_removed, {
    removed_rows(integer(0))
  })
  
  active_data <- reactive({
    df <- production_data()
    df %>% filter(!(source_row %in% removed_rows()))
  })
  
  output$removed_rows_text <- renderText({
    df <- production_data()
    active_removed <- intersect(removed_rows(), df$source_row)
    if (length(active_removed) == 0) "None" else paste(sort(active_removed), collapse = ", ")
  })
  
  output$zero_count <- renderText({
    df <- active_data()
    sum(df$residue == 0)
  })
  
  output$ad_pval <- renderText({
    df <- active_data()
    pos_vals <- df$residue[df$residue > 0]
    if (length(pos_vals) < 8) {
      return("Need at least 8 positive values for Anderson-Darling test")
    }
    pval <- ad_pvalue(pos_vals)
    format.pval(pval, digits = 4)
  })
  
  build_timeseries_plot <- function() {
    df <- active_data()
    date_col <- names(df)[1]
    ggplot(df, aes(x = .data[[date_col]], y = residue)) +
      geom_line(color = "#2F7F7B", linewidth = 0.8) +
      geom_point(
        aes(color = status, shape = status),
        size = 3.2,
        stroke = 1.1
      ) +
      scale_color_manual(
        values = c(
          "Within Spec" = "#0072B2",
          "Flagged for Investigation" = "#D55E00"
        )
      ) +
      scale_shape_manual(
        values = c(
          "Within Spec" = 16,
          "Flagged for Investigation" = 17
        )
      ) +
      labs(
        title = paste("Product:", input$product, "| Date Range:", input$date_range[1], "to", input$date_range[2]),
        x = "Production Date",
        y = "Lubricant Residue (ug/part)",
        color = "Point Status",
        shape = "Point Status"
      ) +
      theme_minimal(base_family = "Nunito") +
      theme(
        plot.background = element_rect(fill = "#FFF8EE", color = NA),
        panel.background = element_rect(fill = "#FFF8EE", color = "#2F7F7B"),
        text = element_text(color = "#2F7F7B")
      )
  }
  
  output$timeseries_plot <- renderPlot({
    build_timeseries_plot()
  })
  
  output$clicked_point_table <- renderTable({
    req(input$plot_click)
    df <- active_data()
    date_col <- names(df)[1]
    near_pt <- nearPoints(
      df,
      input$plot_click,
      xvar = date_col,
      yvar = "residue",
      maxpoints = 1
    )
    validate(need(nrow(near_pt) > 0, "Click near a plotted data point to inspect its date and file row number."))
    
    data.frame(
      Date = format(near_pt[[date_col]], "%Y-%m-%d"),
      File_Row_Number = near_pt$source_row,
      Residue_ug = near_pt$residue,
      Status = near_pt$status,
      stringsAsFactors = FALSE
    )
  })
  
  build_density_plot <- function() {
    df <- active_data()
    pos_df <- df %>% filter(residue > 0)
    validate(need(nrow(pos_df) >= 2, "Need at least 2 positive residue values (> 0) for a density plot."))
    
    ggplot(pos_df, aes(x = residue)) +
      geom_density(fill = "#2F7F7B", color = "#1F5754", alpha = 0.45, linewidth = 0.9) +
      labs(
        title = paste("Positive Residue Density —", input$product),
        x = "Positive Residue (ug/part)",
        y = "Density"
      ) +
      theme_minimal(base_family = "Nunito") +
      theme(
        plot.background = element_rect(fill = "#FFF8EE", color = NA),
        panel.background = element_rect(fill = "#FFF8EE", color = "#2F7F7B"),
        text = element_text(color = "#2F7F7B")
      )
  }
  
  output$density_plot <- renderPlot({
    build_density_plot()
  })
  
  output$dl_timeseries <- downloadHandler(
    filename = function() {
      paste0("timeseries_", input$product, "_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = build_timeseries_plot(), width = 8, height = 4.5, dpi = 150, bg = "#FFF8EE")
    }
  )
  
  output$dl_density <- downloadHandler(
    filename = function() {
      paste0("density_", input$product, "_", Sys.Date(), ".png")
    },
    content = function(file) {
      ggsave(file, plot = build_density_plot(), width = 8, height = 4.5, dpi = 150, bg = "#FFF8EE")
    }
  )
}

shinyApp(ui = ui, server = server)