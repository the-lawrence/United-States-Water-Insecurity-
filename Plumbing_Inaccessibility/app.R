
library(shiny)
library(tidyverse)
library(DT)
library(viridis)

# Load the data
tuesdata <- tidytuesdayR::tt_load(2025, week = 4)
water_insecurity_2022 <- tuesdata$water_insecurity_2022
water_insecurity_2023 <- tuesdata$water_insecurity_2023

# Combine the data for analysis
water_data <- bind_rows(
  water_insecurity_2022 %>% mutate(year = 2022),
  water_insecurity_2023 %>% mutate(year = 2023)
)

# Define UI
ui <- fluidPage(
  titlePanel("Water Insecurity: Percent Lacking Plumbing by Region"),
  sidebarLayout(
    sidebarPanel(
      selectInput("year", "Select Year:",
                  choices = unique(water_data$year),
                  selected = max(unique(water_data$year))),
      selectInput("sort_order", "Sort Bars By:",
                  choices = c("Highest to Lowest", "Lowest to Highest"),
                  selected = "Highest to Lowest"),
      checkboxInput("show_summary", "Show Summary Statistics", value = TRUE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Chart of Water Insecurity", plotOutput("bar_chart", height = "10000px", width = "100%")
), 
        tabPanel("Summary Statistics of Water Insecurity", DTOutput("summary_table"))

      )
    )
  )
)

# Define server logic
server <- function(input, output) {
  
  # Filter data based on user input
  filtered_data <- reactive({
    water_data %>%
      filter(year == input$year)
  })
  
  # Sort data based on user input
  sorted_data <- reactive({
    data <- filtered_data()
    if (input$sort_order == "Highest to Lowest") {
      data %>% arrange(desc(percent_lacking_plumbing))
    } else {
      data %>% arrange(percent_lacking_plumbing)
    }
  })
  
  # Render bar chart
  output$bar_chart <- renderPlot({
    ggplot(sorted_data(), aes(x = reorder(name, percent_lacking_plumbing), y = percent_lacking_plumbing, fill = name)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Percent Lacking Plumbing by Region",
        x = "Region",
        y = "Percent Lacking Plumbing (%)"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none") +
      coord_flip()  
    
})
  
  # Render summary table
  output$summary_table <- renderDT({
    if (input$show_summary) {
      summary_stats <- filtered_data() %>%
        summarise(
          Mean = mean(percent_lacking_plumbing, na.rm = TRUE),
          Median = median(percent_lacking_plumbing, na.rm = TRUE),
          SD = sd(percent_lacking_plumbing, na.rm = TRUE),
          Min = min(percent_lacking_plumbing, na.rm = TRUE),
          Max = max(percent_lacking_plumbing, na.rm = TRUE),
          Total_Areas = n()
        )
      datatable(summary_stats, rownames = FALSE)
    }
  })
  
  
}

# Run the app
shinyApp(ui = ui, server = server)
