library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)

# --- Data Dummy ---
set.seed(123)
data <- data.frame(
  ID     = 1:30,
  Tinggi = rnorm(30, mean = 120, sd = 10),
  Berat  = rnorm(30, mean = 80, sd = 10),
  Gender = sample(c("Laki-Laki", "Perempuan"), 30, replace = TRUE)
)

# --- UI ---
ui <- dashboardPage(
  dashboardHeader(title = "Dashboard Tinggi & Berat"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Scatter Plot", tabName = "scatter", icon = icon("chart-scatter")),
      menuItem("Histogram", tabName = "hist", icon = icon("chart-bar")),
      menuItem("Boxplot", tabName = "box", icon = icon("box"))
    )
  ),
  
  dashboardBody(
    tabItems(
      # Scatterplot
      tabItem(tabName = "scatter",
              fluidRow(
                box(title = "Hubungan Tinggi dan Berat Badan",
                    status = "primary", solidHeader = TRUE, width = 12,
                    plotOutput("scatterPlot", height = 300))
              )
      ),
      # Histogram
      tabItem(tabName = "hist",
              fluidRow(
                box(title = "Distribusi Tinggi Badan", width = 6,
                    plotOutput("histTinggi", height = 250)),
                box(title = "Distribusi Berat Badan", width = 6,
                    plotOutput("histBerat", height = 250))
              )
      ),
      # Boxplot
      tabItem(tabName = "box",
              fluidRow(
                box(title = "Tinggi Badan per Gender", width = 12,
                    plotOutput("boxPlot", height = 300))
              )
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output) {
  
  output$scatterPlot <- renderPlot({
    ggplot(data, aes(x = Tinggi, y = Berat, color = Gender)) +
      geom_point(size = 3, alpha = 0.7) +
      labs(title = "Hubungan Tinggi dan Berat Badan",
           x = "Tinggi Badan (cm)",
           y = "Berat Badan (kg)") +
      theme_minimal()
  })
  
  output$histTinggi <- renderPlot({
    hist(data$Tinggi,
         main = "Distribusi Tinggi Badan",
         xlab = "Tinggi (cm)",
         col = "lightblue", border = "white")
  })
  
  output$histBerat <- renderPlot({
    hist(data$Berat,
         main = "Distribusi Berat Badan",
         xlab = "Berat (kg)",
         col = "lightgreen", border = "white")
  })
  
  output$boxPlot <- renderPlot({
    boxplot(Tinggi ~ Gender, data = data,
            main = "Tinggi Badan per Gender",
            col = c("lightblue", "lightpink"),
            ylab = "Tinggi (cm)")
  })
}

# --- Jalankan App ---
shinyApp(ui, server)
