#install.packages(c("shiny", "tidyquant", "plotly", "bslib"))

library(shiny)
library(tidyquant)
library(plotly)
library(bslib)

ui <-page_sidebar(
  title = "Optymalizator portfela",
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
  sidebar = sidebar(
    title = "Ustawienia danych",
    textInput("ticker", "Symbol aktywa:", value = "AAPL"),
    dateRangeInput("dates", "Zakres analizy:",
                   start = Sys.Date() - 365,
                   end = Sys.Date()),
    actionButton("go", "Pobierz i odśwież", class = "btn-primary")
  ),
  
  navset_card_underline(
    nav_panel("Wykres Cen", plotlyOutput("pricePlot")),
    nav_panel("Analiza Zwrotów",
              layout_column_wrap(
                width = 1/2,
                plotlyOutput("returnPlot"),
                plotlyOutput("histPlot")
              )),
    nav_panel("Podgląd Danych", tableOutput("dataTable"))
  )
)

server <- function(input, output) {
  
  data <- eventReactive(input$go, {
    req(input$ticker)
    df <- tq_get(input$ticker,
                 from = input$dates[1],
                 to = input$dates[2],
                 get = "stock.prices")
    if (nrow(df) == 0) {
      showNotification("Nie znaleziono danych dla tego symbolu", type = "error")
      return(NULL)
    }
    return(df)
  }, ignoreNULL = FALSE)
  
  returns_data <- reactive({
    req(data())
    data() %>%
      tq_transmute(select = adjusted,
                    mutate_fun = periodReturn,
                    period = "daily",
                    col_rename = "daily_return")
  })
  
  output$pricePlot <- renderPlotly({
    df <- data()
    if (is.null(df)) return(NULL)
    p <- ggplot(df, aes(x = date, y = adjusted)) +
      geom_line(color = "#2c3e50", size = 0.8) +
      labs(title = paste("cena skorygowana dla:", input$ticker),
           x = "Data", y = "Cena ($)") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$returnPlot <- renderPlotly({
    req(returns_data())
    p <- ggplot(returns_data(), aes(x = date, y = daily_return)) +
      geom_line(color = "#e74c3c") +
      labs(title = "Dzienne stopy zwrotu", y = "stopa zwrotu") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$histPlot <- renderPlotly({
    req(returns_data())
    p <- ggplot(returns_data(), aes(x = daily_return)) +
      geom_histogram(fill = "#3498db", bins = 50) +
      labs(title = "Rozkład stóp zwrotu", x = "Dzienna zmiana") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$dataTable <- renderTable({
    req(data())
    head(data(), 10)
  })
}

shinyApp(ui, server)


  