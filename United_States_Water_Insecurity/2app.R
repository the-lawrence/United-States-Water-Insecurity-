#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#



library(shiny)
library(tidyverse)
library(DT)


water_data <- bind_rows(
  water_insecurity_2022 %>% mutate(year = 2022),
  water_insecurity_2023 %>% mutate(year = 2023)
)

# Define UI
ui <- fluidPage(
  titlePanel("Water Insecurity: Percent Lacking Plumbing"),
  sidebarLayout(
    sidebarPanel(
      selectInput("year", "Select Year:",
                  choices = unique(water_data$year),
                  selected = max(unique(water_data$year))),
      selectInput("region", "Select Region:",
                  choices = unique(water_data$name),
                  selected = NULL),
      checkboxInput("show_summary", "Show Summary Statistics", value = TRUE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Histogram", plotOutput("histogram")),
        tabPanel("Summary", DTOutput("summary_table"))
      )
    )
  )
)

# Define server logic
server <- function(input, output) {
  
  filtered_data <- reactive({
    data <- water_data %>% filter(year == input$year)
    if (!is.null(input$region)) {
      data <- data %>% filter(name == input$region)
    }
    data
  })
  
  output$histogram <- renderPlot({
    filtered_data() %>%
      ggplot(aes(x = name, y = percent_lacking_plumbing)) +
      geom_bar(stat = "identity") +
      labs(
        title = "Percent Lacking Plumbing by Region",
        x = "Region",
        y = "Percent Lacking Plumbing (%)"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  
  output$summary_table <- renderDT({
    if (input$show_summary) {
      summary_stats <- filtered_data() %>%
        summarise(
          Mean = mean(percent_lacking_plumbing, na.rm = TRUE),
          Median = median(percent_lacking_plumbing, na.rm = TRUE),
          SD = sd(percent_lacking_plumbing, na.rm = TRUE),
          Min = min(percent_lacking_plumbing, na.rm = TRUE),
          Max = max(percent_lacking_plumbing, na.rm = TRUE),
        )
      datatable(summary_stats, rownames = FALSE)
    }
  })
}

# Run the app
shinyApp(ui = ui, server = server)



----
  
#  tabPanel("Plumbing Inaccessibility", plotOutput("histogram" , width = "10000px", height = "1000px")) ,

 #### })

#output$histogram <- renderPlot({
  #filtered_data() %>%
  #  ggplot(aes(x = name, y = percent_lacking_plumbing)) +
   # geom_bar(stat = "identity") +
   # labs(
    #  title = "Percent Lacking Plumbing by Region",
    #  x = "Region",
     # y = "Percent Lacking Plumbing (%)"
  #  ) +
   # theme_minimal() +
  #  theme(axis.text.x = element_text(angle = 45, hjust = 1))
