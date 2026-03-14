
library(shiny)
library(dplyr)
library(ggplot2)
library(arrow)

# ---- Load data ----
# Adjust this path if your app.R is stored somewhere else
crime <- read_parquet("data/processed/crime.parquet")

# ---- Crime metric lookup ----
crime_metric_map <- c(
  "Violent Crime" = "violent_per_100k",
  "Homicide" = "homs_per_100k",
  "Rape" = "rape_per_100k",
  "Robbery" = "rob_per_100k",
  "Aggravated Assault" = "agg_ass_per_100k"
)

year_min <- min(crime$year, na.rm = TRUE)
year_max <- max(crime$year, na.rm = TRUE)

# ---- UI ----
ui <- fluidPage(
  titlePanel("Crime Trends Dashboard (R Shiny)"),

  sidebarLayout(
    sidebarPanel(
      selectInput(
        "crime_type",
        "Crime metric",
        choices = names(crime_metric_map),
        selected = "Violent Crime"
      ),

      sliderInput(
        "year_range",
        "Year range",
        min = year_min,
        max = year_max,
        value = c(year_min, year_max),
        step = 1,
        sep = ""
      )
    ),

    mainPanel(
      h4("Average rate in selected period"),
      textOutput("avg_rate"),

      br(),

      h4("Trend over time"),
      plotOutput("trend_plot"),

      br(),

      h4("Top 10 cities by average selected crime rate"),
      tableOutput("top_cities")
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {

  selected_col <- reactive({
    crime_metric_map[[input$crime_type]]
  })

  filtered_df <- reactive({
    req(input$year_range)
    crime %>%
      filter(year >= input$year_range[1], year <= input$year_range[2])
  })

  yearly_summary <- reactive({
    col <- selected_col()

    filtered_df() %>%
      group_by(year) %>%
      summarise(
        avg_rate = mean(.data[[col]], na.rm = TRUE),
        .groups = "drop"
      )
  })

  city_summary <- reactive({
    col <- selected_col()

    filtered_df() %>%
      group_by(department_name) %>%
      summarise(
        avg_rate = mean(.data[[col]], na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(avg_rate)) %>%
      slice_head(n = 10)
  })

  output$avg_rate <- renderText({
    col <- selected_col()

    avg_val <- filtered_df() %>%
      summarise(avg_rate = mean(.data[[col]], na.rm = TRUE)) %>%
      pull(avg_rate)

    paste0(round(avg_val, 1), " per 100,000 residents")
  })

  output$trend_plot <- renderPlot({
    ggplot(yearly_summary(), aes(x = year, y = avg_rate)) +
      geom_line(linewidth = 1) +
      geom_point() +
      labs(
        x = "Year",
        y = "Average rate per 100k",
        title = paste(input$crime_type, "Trend Over Time")
      ) +
      theme_minimal()
  })

  output$top_cities <- renderTable({
    city_summary() %>%
      rename(
        City = department_name,
        `Average Rate per 100k` = avg_rate
      )
  }, digits = 1)
}

shinyApp(ui = ui, server = server)