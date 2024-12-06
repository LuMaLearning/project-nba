library(shiny)
library(dplyr)
library(ggplot2)
library(knitr)

source(
  purl("project.qmd", output = tempfile(), quiet = TRUE)
)

ui <- fluidPage(
  titlePanel("NBA Seasons App"),
  sidebarLayout(
    sidebarPanel(
      textInput(
        inputId = "season", 
        label = "Enter an NBA season:"
      ),
      selectInput(
        inputId = "team", 
        label = "Select an NBA team:",
        choices = c("Select a season first"),
        selected = NULL
      ),
      actionButton("show_stats", "Show Season Stats"),
      uiOutput("stats")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          title = "NBA League-Wide Stats",
          plotOutput("season_stats_plot")
        ),
        tabPanel(
          title = "Team Stats",
          textOutput("team_selected")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$season, {
    if (input$season != "") {
      filtered_teams <- nba_data |>
        filter(grepl(paste0(input$season, "$"), as.character(season_id))) |>
        pull(team_abbreviation_home) |>
        unique()
      
      updateSelectInput(session, "team", 
                        choices = filtered_teams,
                        selected = filtered_teams[1])
    }
  })
  
  filtered_averages <- eventReactive(input$show_stats, {
    if (input$season != "") {
      filter_and_average_fg3(nba_data, input$season)
    }
  })
  
  output$season_stats_plot <- renderPlot({
    averages <- filtered_averages()
    
    if (!is.null(averages)) {
      ggplot(averages, aes(x = reorder(team_abbreviation_home, average_fg3_pct_home), 
                           y = average_fg3_pct_home)) +
        geom_bar(stat = "identity", fill = "blue") +
        labs(
          title = paste("Average 3-Point Percentage for Teams in", input$season, "Season"),
          x = "Team",
          y = "Average 3-Point Percentage"
        ) +
        theme_minimal() +
        coord_flip()
    }
  })
  
  team_text <- eventReactive(input$show_stats, {
    paste("You selected the team:", input$team)
  })
  
  output$team_selected <- renderText({
    team_text()
  })
}

shinyApp(ui = ui, server = server)
