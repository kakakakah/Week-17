# dashboard/app.R
# Run from the project root: shiny::runApp("dashboard")
library(shiny)
library(ggplot2)

root <- if (dir.exists("outputs")) "." else ".."
load_csv <- function(...) {
  f <- file.path(root, ...)
  if (!file.exists(f)) stop("Missing file: ", f, ". Run 04_Analysis_Pipeline.R first.", call. = FALSE)
  read.csv(f, check.names = FALSE)
}
tab <- function(name) load_csv("outputs", "tables", name)

d       <- load_csv("data", "processed", "cleaned.csv")
daily   <- load_csv("data", "processed", "daily_counts.csv")
daily$date <- as.Date(daily$date)
types   <- tab("summary_by_complaint_type.csv")
borough <- tab("summary_by_borough.csv")
fc      <- tab("forecast_holdout.csv"); fc$date <- as.Date(fc$date)
fc_acc  <- tab("forecast_accuracy.csv")
reg     <- tab("regression_performance.csv")
cls     <- tab("classification_performance.csv")
tests   <- tab("inference_tests.csv")
ancova  <- tab("ancova_tests.csv")

kpi <- function(label, value) {
  column(3, wellPanel(h3(value), p(label)))
}
bar <- function(df, x, y, ylab) {
  ggplot(df, aes(reorder(.data[[x]], .data[[y]]), .data[[y]])) +
    geom_col(fill = "#3182BD") + coord_flip() +
    labs(x = NULL, y = ylab) + theme_minimal(base_size = 14)
}

ui <- fluidPage(
  titlePanel("NYC HPD 311 Service Requests, 2023"),
  fluidRow(
    kpi("Requests created", format(sum(daily$n_requests), big.mark = ",")),
    kpi("Closed within 7 days (sample of closed requests)",
        sprintf("%.1f%%", 100 * mean(d$closed_within_7d))),
    kpi("Median hours to close (sample)", sprintf("%.1f", median(d$hours_to_close))),
    kpi("Average requests per day", format(round(mean(daily$n_requests)), big.mark = ","))
  ),
  tabsetPanel(
    tabPanel("Performance",
      h4("Median hours to close by complaint type"), plotOutput("types"),
      h4("Percent closed within 7 days by borough"), plotOutput("borough")),
    tabPanel("Models",
      h4("Regression (log hours)"), tableOutput("reg"),
      h4("Classification (closed within 7 days, test set)"), tableOutput("cls"),
      h4("Borough tests"), tableOutput("tests"), tableOutput("ancova"),
      p("Borough differences are statistically clear but very small. These are associations, not causes.")),
    tabPanel("Forecast",
      plotOutput("forecast"), tableOutput("acc"),
      p("Holdout of the last 28 days. One year of data cannot show yearly seasonality.")),
    tabPanel("Recommendations",
      tags$ol(
        tags$li("Track the non-heat complaint types separately. Their median closure times are far longer than for heat/hot water, so an overall average hides them."),
        tags$li("Review open cases in slower categories before they pass 7 days. Start by piloting this and measuring the result."),
        tags$li("Use the daily forecast as a rough planning guide only, and update it as new data arrive."),
        tags$li("Do not promote mobile reporting on the basis of speed: all sampled mobile requests were heat/hot water.")),
      h4("Limitations"),
      p("2023 data only; still-open requests are excluded; repeat complaints may not be independent."))
  )
)

server <- function(input, output, session) {
  output$types   <- renderPlot(bar(types, "complaint_type", "median_hours", "Median hours"))
  output$borough <- renderPlot(bar(borough, "borough", "pct_closed_7d", "Closed within 7 days (%)"))
  output$reg     <- renderTable(reg, digits = 3)
  output$cls     <- renderTable(cls, digits = 3)
  output$tests   <- renderTable(tests[, c("test", "statistic", "effect", "effect_size")], digits = 3)
  output$ancova  <- renderTable(ancova[, c("check", "F_value", "partial_eta_sq")], digits = 3)
  output$acc     <- renderTable(fc_acc, digits = 1)
  output$forecast <- renderPlot({
    ggplot(fc, aes(date)) +
      geom_ribbon(aes(ymin = lower95, ymax = upper95), alpha = 0.15) +
      geom_line(aes(y = actual, colour = "Actual")) +
      geom_line(aes(y = holt_winters, colour = "Holt-Winters")) +
      geom_line(aes(y = seasonal_naive, colour = "Seasonal naive")) +
      labs(x = NULL, y = "Requests per day", colour = NULL) +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)
