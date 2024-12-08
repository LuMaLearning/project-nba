library(shiny)
library(dplyr)
library(ggplot2)
library(knitr)

# import data and functions from project.qmd file
source(
  purl("project.qmd", output = tempfile(), quiet = TRUE)
)

# Define UI for the app
ui <- fluidPage(
  titlePanel("NBA Season Summary"),
  sidebarLayout(
    sidebarPanel(
      # Text input to enter NBA season (calendar year)
      textInput(
        inputId = "season",
        label = "Enter an NBA season:"
      ),
      
      # Select input to choose a team based on the selected season
      selectInput(
        inputId = "team",
        label = "Select an NBA team:",
        choices = c("Select a season first"), # Default when no season selected
        selected = NULL # No team selected initially
      ),
      
      # Action button to show stats for the selected season
      actionButton("show_stats", "Show Season Stats"),
      
      # UI output for displaying stats
      uiOutput("stats")
    ),
    mainPanel(
      tabsetPanel(
        # Tab to display a plot of league-wide season stats
        tabPanel(
          title = "League-Wide Stats",
          plotOutput("season_stats_plot") # League stats output
        ),
        
        # Tab to display team information
        tabPanel(
          title = "Team Stats",
          fluidRow(
            column(
              width = 4,
              tableOutput("top_5_points") # Table for PPG
            ),
            column(
              width = 4,
              tableOutput("top_5_rebounds") # Table for RPG
            ),
            column(
              width = 4,
              tableOutput("top_5_assists") # Table for APG
            )
          )
        )
      )
    )
  )
)

# Define app server function
server <- function(input, output, session) {
  # Update team options based on selected season
  observeEvent(input$season, {
    # Only proceed if a season has been entered in input
    if (input$season != "") {
      # Filter data based on the selected season and extract unique team abbreviations
      filtered_teams <- nba_data |>
        filter(grepl(paste0(input$season, "$"), as.character(season_id))) |>
        pull(team_abbreviation_home) |>
        unique() |>
        sort()
      
      # Update selectInput with the filtered list of teams for the season
      updateSelectInput(session, "team",
                        choices = filtered_teams, # Set available teams
                        selected = filtered_teams[1]
      ) # First team listed is default
    }
  })
  
  # reactive expression to filter and average the 3-point percentages based on the selected season
  filtered_averages <- eventReactive(input$show_stats, {
    # continue only if season has been entered
    if (input$season != "") {
      filter_and_average_fg3(nba_data, input$season) # call 3p% function with season input
    }
  })
  
  # Reactive for top 5 points per game
  top_5_points <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_ppg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # Reactive for top 5 rebounds per game
  top_5_rebounds <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_rpg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # Reactive for top 5 assists per game
  top_5_assists <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_apg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # Render table for points per game
  output$top_5_points <- renderTable(
    {
      points <- top_5_points()
      
      if (!is.null(points)) {
        colnames(points) <- c("Player Name", "Points/g")
        points
      }
    },
    rownames = TRUE
  )
  
  # Render table for rebounds per game
  output$top_5_rebounds <- renderTable(
    {
      rebounds <- top_5_rebounds()
      
      if (!is.null(rebounds)) {
        colnames(rebounds) <- c("Player Name", "Rebounds/g")
        rebounds
      }
    },
    rownames = TRUE
  )
  
  # Render table for assists per game
  output$top_5_assists <- renderTable(
    {
      assists <- top_5_assists()
      
      if (!is.null(assists)) {
        colnames(assists) <- c("Player Name", "Assists/g")
        assists
      }
    },
    rownames = TRUE
  )
  
  # Render 3p% plot
  output$season_stats_plot <- renderPlot({
    averages <- filtered_averages() # Get filtered and averaged data
    
    if (!is.null(averages)) {
      # Highest 3p% teams on top
      ggplot(averages, aes(
        x = reorder(team_abbreviation_home, average_fg3_pct_home),
        y = average_fg3_pct_home
      )) +
        geom_bar(stat = "identity", fill = "steelblue") + # Bar chart
        labs(
          title = paste("Average 3-Point Percentage for Teams in", input$season, "Season"),
          x = "Team",
          y = "Average 3-Point Percentage"
        ) +
        theme_minimal() +
        coord_flip()
    }
  })
}

shinyApp(ui = ui, server = server)
