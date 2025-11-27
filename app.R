#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(fpp3)
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(gt)
library(purrr)
library(stringr) 
library(rsconnect)

################################ LOAD DATA

aus_wine <- read_csv(
  "data/AustralianWines.csv",
  na = "*",
  col_types = cols(Rose = col_number()),
  show_col_types = FALSE
) |>
  fill(Rose, .direction = "down") |>
  mutate(
    Month = mdy(str_replace(Month, "-", "-01-")) |> yearmonth()
  )

aus_wine_ts <- aus_wine |>
  pivot_longer(
    cols = -Month,
    names_to = "Varietal",
    values_to = "Sales"
  ) |>
  as_tsibble(index = Month, key = Varietal)

wine_varietals <- unique(aus_wine_ts$Varietal)
wine_date_range <- range(aus_wine_ts$Month)


################################ BUILD UI

app_theme <- bs_theme(
  version = 5,
  bootswatch = "cosmo"
)

ui <- fluidPage(
  theme = app_theme,
  navbarPage(
    title = "AP - Australian Wines Dashboard",
    
    #Tab 1 - Data & Seasonality
    tabPanel(
      title = "Data & Seasonality",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Filters"),
          checkboxGroupInput(
            "varietals",
            "Select varietals:",
            choices = wine_varietals,
            selected = c("sparkling", "Red", "Dry white")
          ),
          dateRangeInput(
            "date_range",
            "Date range:",
            start = as.Date(wine_date_range[1]),
            end   = as.Date(wine_date_range[2]),
            min   = as.Date(wine_date_range[1]),
            max   = as.Date(wine_date_range[2])
          ),
          dateInput(
            "train_end",
            "Period End:",
            value = as.Date(wine_date_range[2]) - years(3),
            min   = as.Date(wine_date_range[1]) + years(1),
            max   = as.Date(wine_date_range[2]) - years(1)
          ),
          numericInput(
            "h",
            "Forecast horizon (months):",
            value = 12,
            min   = 1,
            max   = 60,
            step  = 1
          ),
          checkboxInput(
            "free_y",
            "Free y-axis per facet",
            value = TRUE
          ),
          helpText("Shaded = validation window")
        ),
        mainPanel(
          width = 9,
          tabsetPanel(
            id = "data_view_tab",
            tabPanel(
              title = "Time Series view",
              br(),
              plotOutput("ts_plot", height = "550px")
            ),
            tabPanel(
              title = "Seasonal view",
              br(),
              plotOutput("seasonal_plot", height = "550px")
            )
          )
        )
      )
    ),
    
    #Tab 2 - Modeling
    tabPanel(
      title = "Modeling",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4("Detail settings"),
          selectInput(
            "spec_varietal",
            "Varietal for model specs:",
            choices = wine_varietals,
            selected = "sparkling"
          ),
          selectInput(
            "accuracy_varietal",
            "Varietal for accuracy table:",
            choices = wine_varietals,
            selected = "sparkling"
          )
        ),
        mainPanel(
          width = 9,
          fluidRow(
            column(
              width = 12,
              h4("Model specifications"),
              htmlOutput("model_spec_table")
            )
          ),
          hr(),
          fluidRow(
            column(
              width = 12,
              h4("Training & validation accuracy"),
              htmlOutput("accuracy_table")
            )
          ),
          hr(),
          fluidRow(
            column(
              width = 12,
              h4("Best model by varietal (MAPE)"),
              htmlOutput("best_model_table")
            )
          )
        )
      )
    ),
    
    #Tab 3 - Forecasts
    tabPanel(
      title = "Forecasts",
      sidebarLayout(
        sidebarPanel(
          width = 3,
          checkboxGroupInput(
            "models_to_plot",
            "Models to include:",
            choices = c("TSLM", "ETS", "ARIMA"),
            selected = c("TSLM", "ETS", "ARIMA")
          ),
          selectInput(
            "forecast_varietal",
            "Varietal forecast table:",
            choices = wine_varietals,
            selected = "sparkling"
          )
        ),
        mainPanel(
          width = 9,
          plotOutput("forecast_plot", height = "550px"),
          br(),
          htmlOutput("forecast_table")
        )
      )
    ),
    
    
    #Tab 4 - About
    tabPanel(
      title = "About",
      fluidRow(
        column(
          width = 8,
          h3("About this app"),
          h4("Data source"),
          p("Australian varietal wine sales from AustralianWines.csv"),
          h4("Modeling choices"),
          tags$ul(
            tags$li("Training/validation windows are defined by the selected training end date and overall date range"),
            tags$li("Three model families are fit per varietal on the training data:"),
            tags$ul(
              tags$li("TSLM: trend and seasonal components for sales"),
              tags$li("ETS: auto selected"),
              tags$li("ARIMA: auto selected seasonal ARIMA model.")
            ),
            tags$li("Forecasts are generated for selected horizon and scored against validation window")
          )
        )
      )
    )
  )
)

################################ SERVER LOGIC

server <- function(input, output, session) {
  
  filtered_ts <- reactive({
    req(input$varietals, input$date_range)
    
    aus_wine_ts |>
      filter(
        Varietal %in% input$varietals,
        Month >= yearmonth(input$date_range[1]),
        Month <= yearmonth(input$date_range[2])
      )
  })
  
  train_end_ym <- reactive({
    yearmonth(input$train_end)
  })
  
  train_data <- reactive({
    filtered_ts() |>
      filter(Month <= train_end_ym())
  })
  
  valid_data <- reactive({
    filtered_ts() |>
      filter(Month > train_end_ym())
  })
  
  valid_h <- reactive({
    vdat <- valid_data()
    if (nrow(vdat) == 0) {
      0L
    } else {
      as.integer(max(vdat$Month) - train_end_ym()) + 1L
    }
  })
  
  #Models and forecasts
  
  fitted_models <- reactive({
    req(nrow(train_data()) > 0)
    
    train_data() |>
      model(
        TSLM  = TSLM(Sales ~ trend() + season()),
        ETS   = ETS(Sales),
        ARIMA = ARIMA(Sales)
      )
  })
  
  forecasts_all <- reactive({
    req(fitted_models(), input$h)
    
    h_user <- as.integer(input$h)
    h_val  <- valid_h()
    h_use  <- max(h_user, h_val)
    
    fitted_models() |>
      forecast(h = h_use)
  })
  
  #Time Series view
  
  output$ts_plot <- renderPlot({
    req(nrow(filtered_ts()) > 0)
    
    train_end_date <- as.Date(train_end_ym())
    data_end_date  <- as.Date(yearmonth(input$date_range[2]))
    scales_opt     <- if (isTRUE(input$free_y)) "free_y" else "fixed"
    
    filtered_ts() |>
      autoplot(Sales) +
      annotate(
        "rect",
        xmin = train_end_date,
        xmax = data_end_date,
        ymin = -Inf,
        ymax = Inf,
        alpha = 0.2,
        fill  = "grey80"
      ) +
      geom_vline(
        xintercept = train_end_date,
        colour     = "red",
        linewidth  = 0.8
      ) +
      labs(
        title    = "Monthly Varietal Wine Sales",
        subtitle = "Training vs validation",
        y        = "Sales (thousands)",
        x        = "Month",
      ) +
      facet_wrap(~ Varietal, scales = scales_opt, ncol = 2) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        strip.text = element_text(face = "bold")
      )
  })
  
  #Seasonal view
  
  output$seasonal_plot <- renderPlot({
    req(nrow(filtered_ts()) > 0)
    
    scales_opt <- if (isTRUE(input$free_y)) "free_y" else "fixed"
    
    filtered_ts() |>
      gg_season(Sales, period = "year") +
      facet_wrap(~ Varietal, scales = scales_opt, ncol = 2) +
      labs(
        title    = "Seasonal Pattern",
        subtitle = "Yearly Sales",
        y        = "Sales (thousands)",
        x        = "Month"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        strip.text = element_text(face = "bold")
      )
  })
  
  #Model specs
  output$model_spec_table <- renderUI({
    req(fitted_models(), input$spec_varietal)
  
    m <- fitted_models() |>
      filter(Varietal == input$spec_varietal)
    
    spec_text <- capture.output({
      cat("Model specifications for", input$spec_varietal, "\n\n")
      report(m)
    })
    
    HTML(paste(spec_text, collapse = "<br/>"))
  })
  
  #Train vs Validation Accuracy
  
  output$accuracy_table <- renderUI({
    req(fitted_models(), input$accuracy_varietal)
    
    acc_train <- fitted_models() |>
      accuracy() |>
      mutate(Window = "Training")
    
    acc_val <- NULL
    if (nrow(valid_data()) > 0) {
      acc_val <- forecasts_all() |>
        accuracy(valid_data()) |>
        mutate(Window = "Validation")
    }
    
    acc_all <- bind_rows(acc_train, acc_val) |>
      filter(Varietal == input$accuracy_varietal) |>
      select(Window, .model, RMSE, MAE, MAPE) |>
      arrange(Window, .model)
    
    acc_all |>
      gt() |>
      tab_header(
        title = paste("Accuracy metrics for", input$accuracy_varietal)
      ) |>
      fmt_number(columns = c(RMSE, MAE, MAPE), decimals = 2) |>
      cols_label(
        Window = "Window",
        .model = "Model",
        RMSE   = "RMSE",
        MAE    = "MAE",
        MAPE   = "MAPE"
      ) |>
      as_raw_html() |>
      HTML()
  })
  
  
  #Best model by varietal
  
  output$best_model_table <- renderUI({
    req(fitted_models())
    
    if (nrow(valid_data()) == 0) {
      return(HTML("<em>No validation window exists</em>"))
    }
    
    acc_val <- forecasts_all() |>
      accuracy(valid_data()) |>
      select(Varietal, .model, RMSE, MAE, MAPE) |>
      group_by(Varietal) |>
      slice_min(order_by = MAPE, n = 1, with_ties = FALSE) |>
      ungroup()
    
    acc_val |>
      gt() |>
      tab_header(title = "Best model by varietal (MAPE)") |>
      fmt_number(columns = c(RMSE, MAE, MAPE), decimals = 2) |>
      cols_label(
        Varietal = "Varietal",
        .model   = "Best model",
        RMSE     = "RMSE",
        MAE      = "MAE",
        MAPE     = "MAPE"
      ) |>
      as_raw_html() |>
      HTML()
  })
  
  #Forecast plot
  
  output$forecast_plot <- renderPlot({
    req(forecasts_all(), input$models_to_plot)
    
    fc <- forecasts_all() |>
      filter(.model %in% input$models_to_plot)
    
    scales_opt <- if (isTRUE(input$free_y)) "free_y" else "fixed"
    
    autoplot(fc, filtered_ts()) +
      facet_wrap(~ Varietal, scales = scales_opt, ncol = 2) +
      labs(
        title    = "Varietal Forecast comparison",
        subtitle = "80% intervals",
        x        = "Month",
        y        = "Sales (thousands)",
        colour   = "Model"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        strip.text = element_text(face = "bold")
      )
  })
  
  
  #Forecast table
  
  output$forecast_table <- renderUI({
    req(forecasts_all(), input$models_to_plot, input$forecast_varietal)
    
    fc <- forecasts_all() |>
      filter(
        Varietal == input$forecast_varietal,
        .model %in% input$models_to_plot
      )
    
    fc_future <- fc |>
      filter(Month > train_end_ym()) |>
      arrange(Month)
    
    # If no validation or horizon too small
    if (nrow(fc_future) == 0) {
      return(HTML("<em>No future forecasts available for the current settings.</em>"))
    }
    
    # Make readable table
    fc_tbl <- fc_future |>
      as_tibble() |>
      select(.model, Month, .mean) |>
      mutate(
        Month = as.Date(Month)
      ) |>
      pivot_wider(
        names_from  = .model,
        values_from = .mean
      ) |>
      arrange(Month)
    
    fc_tbl |>
      gt() |>
      tab_header(
        title = paste("Forecast values for", input$forecast_varietal)
      ) |>
      fmt_date(columns = Month, date_style = 3) |>
      fmt_number(
        columns = where(is.numeric),
        decimals = 0
      ) |>
      cols_label(
        Month = "Month"
      ) |>
      as_raw_html() |>
      HTML()
  })
  
}


################################ RUN APPLICATION

shinyApp(ui = ui, server = server)

