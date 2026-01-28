options(shiny.launch.browser = function(url) browseURL(url))

library(shiny)
library(ggplot2)
library(plotly)
library(reshape2)
library(patchwork)

# =========================
# EMBEDDED DATA
# =========================
covid_data <- data.frame(
  Month = factor(
    c("January", "February", "March", "April", "May", "June",
      "July", "August", "September", "October", "November", "December"),
    levels = c("January", "February", "March", "April", "May", "June",
               "July", "August", "September", "October", "November", "December")
  ),
  Confirmed_Cases = c(
    1640000, 2350000, 2870000, 3450000, 3680000, 3730000,
    3760000, 3910000, 4140000, 4570000, 5820000, 7200000
  ),
  Deaths = c(
    35000, 65000, 76000, 84000, 89000, 91000,
    91500, 92000, 94000, 96000, 100000, 112000
  )
)

# =========================
# UI
# =========================
ui <- fluidPage(
  titlePanel("COVID-19 Dashboard: Germany (2021)"),
  
  selectInput(
    "chart_type",
    "Choose Visualization:",
    choices = c("Line Chart", "Pie Chart", "Heatmap + Bar Chart")
  ),
  
  tabsetPanel(
    tabPanel("Confirmed Cases", uiOutput("cases_plot")),
    tabPanel("Deaths", uiOutput("deaths_plot")),
    tabPanel("Data Table", tableOutput("covid_table"))
  )
)

# =========================
# SERVER
# =========================
server <- function(input, output) {
  
  # -------- Confirmed Cases --------
  output$cases_plot <- renderUI({
    if (input$chart_type == "Line Chart") {
      plotlyOutput("cases_line")
    } else if (input$chart_type == "Pie Chart") {
      plotOutput("cases_pie")
    } else {
      plotOutput("cases_heatbar", height = "600px")
    }
  })
  
  output$cases_line <- renderPlotly({
    p <- ggplot(covid_data, aes(Month, Confirmed_Cases, group = 1)) +
      geom_line(color = "#1F4E79", linewidth = 1.2) +
      geom_point(color = "#1F4E79", size = 2.5) +
      theme_minimal(base_size = 13) +
      labs(title = "Confirmed COVID-19 Cases Over Time",
           y = "Cases", x = "Month")
    ggplotly(p)
  })
  
  output$cases_pie <- renderPlot({
    ggplot(covid_data, aes(x = "", y = Confirmed_Cases, fill = Month)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y") +
      scale_fill_brewer(palette = "Blues") +
      theme_void() +
      labs(title = "Confirmed COVID-19 Cases Distribution") +
      geom_text(
        aes(label = paste0(round(Confirmed_Cases / sum(Confirmed_Cases) * 100, 1), "%")),
        position = position_stack(vjust = 0.5),
        size = 3,
        color = "white"
      )
  })
  
  output$cases_heatbar <- renderPlot({
    df <- melt(covid_data, id.vars = "Month")
    
    p1 <- ggplot(df, aes(x = Month, y = variable, fill = value)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#F2F2F2", high = "#1F4E79") +
      theme_minimal(base_size = 13) +
      labs(title = "COVID-19 Heatmap: Cases & Deaths", x = "Month", y = "")
    
    p2 <- ggplot(df[df$variable == "Confirmed_Cases", ],
                 aes(x = Month, y = value)) +
      geom_bar(stat = "identity", fill = "#6BAED6") +
      theme_minimal(base_size = 13) +
      labs(title = "Monthly Confirmed Cases", y = "Cases", x = "Month")
    
    p1 / p2
  })
  
  # -------- Deaths --------
  output$deaths_plot <- renderUI({
    if (input$chart_type == "Line Chart") {
      plotlyOutput("deaths_line")
    } else if (input$chart_type == "Pie Chart") {
      plotOutput("deaths_pie")
    } else {
      plotOutput("deaths_heatbar", height = "600px")
    }
  })
  
  output$deaths_line <- renderPlotly({
    p <- ggplot(covid_data, aes(Month, Deaths, group = 1)) +
      geom_line(color = "#2C3E50", linewidth = 1.2) +
      geom_point(color = "#2C3E50", size = 2.5) +
      theme_minimal(base_size = 13) +
      labs(title = "COVID-19 Deaths Over Time",
           y = "Deaths", x = "Month")
    ggplotly(p)
  })
  
  output$deaths_pie <- renderPlot({
    ggplot(covid_data, aes(x = "", y = Deaths, fill = Month)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y") +
      scale_fill_brewer(palette = "Greys") +
      theme_void() +
      labs(title = "COVID-19 Deaths Distribution") +
      geom_text(
        aes(label = paste0(round(Deaths / sum(Deaths) * 100, 1), "%")),
        position = position_stack(vjust = 0.5),
        size = 3,
        color = "white"
      )
  })
  
  output$deaths_heatbar <- renderPlot({
    df <- melt(covid_data, id.vars = "Month")
    
    p1 <- ggplot(df, aes(x = Month, y = variable, fill = value)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "#ECECEC", high = "#2C3E50") +
      theme_minimal(base_size = 13) +
      labs(title = "COVID-19 Heatmap: Cases & Deaths", x = "Month", y = "")
    
    p2 <- ggplot(df[df$variable == "Deaths", ],
                 aes(x = Month, y = value)) +
      geom_bar(stat = "identity", fill = "#34495E") +
      theme_minimal(base_size = 13) +
      labs(title = "Monthly Deaths", y = "Deaths", x = "Month")
    
    p1 / p2
  })
  
  # -------- Table --------
  output$covid_table <- renderTable({
    covid_data
  })
}

shinyApp(ui, server)
