library(tidyverse)
library(shiny)
library(dplyr)
library(ggplot2)
library(readr)

prizes_clean <- read_csv("../cleaned_prizes.csv")
glimpse(prizes_clean)

# UI
ui <- fluidPage(
  titlePanel("Prize Awards Explorer"),
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        inputId = "year_range",
        label = "Select Year Range:",
        min = min(prizes_clean$prize_year, na.rm = TRUE),
        max = max(prizes_clean$prize_year, na.rm = TRUE),
        value = c(min(prizes_clean$prize_year, na.rm = TRUE),
                  max(prizes_clean$prize_year, na.rm = TRUE)),
        step = 1,
        sep = ""
      )
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Prizes by Year", plotOutput("plot1")),
        tabPanel("Gender Distribution", plotOutput("plot2")),
        tabPanel("Gender by Prize Type", plotOutput("plot3")),
        tabPanel("Top Institutions", plotOutput("plot4")),
        tabPanel("Genre Trends", plotOutput("plot5")),
        tabPanel("Education Level", plotOutput("plot6"))
      )
    )
  )
)

# Server
server <- function(input, output) {

  filtered_data <- reactive({
    prizes_clean %>%
      filter(prize_year >= input$year_range[1],
             prize_year <= input$year_range[2])
  })
  
  
  
  output$plot1 <- renderPlot({
    ggplot(filtered_data(), aes(x = prize_year)) +
      geom_bar(fill = "steelblue") +
      labs(
        title = "Number of Prizes by Year",
        x = "Year", y = "Count of Prizes"
      ) +
      theme_minimal()
  })
  

  
  output$plot2 <- renderPlot({
    ggplot(filtered_data(), aes(x = gender, fill = gender)) +
      geom_bar() +
      labs(
        title = "Gender Distribution of Winners",
        x = "Gender", y = "Count"
      ) +
      theme_minimal()
  })
  

  
  output$plot3 <- renderPlot({
    ggplot(filtered_data(), aes(x = prize_name, fill = gender)) +
      geom_bar(position = "fill") +
      labs(
        title = "Gender Proportion by Prize Type",
        x = "Prize Type", y = "Proportion"
      ) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      theme_minimal()
  })

  
  
  output$plot4 <- renderPlot({
    top_institutions <- prizes_clean %>%
      filter(!is.na(prize_institution)) %>%
      count(prize_institution, sort = TRUE) %>%
      slice_head(n = 10)
    
    ggplot(top_institutions, aes(x = reorder(prize_institution, n), y = n)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(
        title = "Top 10 Institutions by Prize Count",
        x = "Institution", y = "Number of Prizes"
      ) +
      theme_minimal()
  })
  

  
  output$plot5 <- renderPlot({
    prizes_clean %>%
      filter(!is.na(prize_genre)) %>%
      count(prize_year, prize_genre) %>%
      ggplot(aes(x = prize_year, y = n, color = prize_genre)) +
      geom_line(size = 1) +
      labs(
        title = "Trends of Prize Genres Over Time",
        x = "Year", y = "Number of Prizes",
        color = "Genre"
      ) +
      theme_minimal()
  })
  


  output$plot6 <- renderPlot({
    prizes_clean %>%
      filter(!is.na(highest_degree)) %>%
      count(highest_degree, sort = TRUE) %>%
      slice_head(n = 10) %>%
      ggplot(aes(x = reorder(highest_degree, n), y = n)) +
      geom_col(fill = "purple") +
      coord_flip() +
      labs(
        title = "Top 10 Highest Education Levels among Winners",
        x = "Education Level", y = "Count"
      ) +
      theme_minimal()
  })
}


shinyApp(ui = ui, server = server)
