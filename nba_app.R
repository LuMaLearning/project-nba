library(shiny)
library(dplyr)
library(ggplot2)
library(knitr)

# import data and functions from project.qmd file
source(
  purl("project.qmd", output = tempfile(), quiet = TRUE)
)

# define UI for the app
ui = fluidPage(
  titlePanel("NBA Season Summary"),
  
  sidebarLayout(
    sidebarPanel(
      # text input to enter NBA season (calendar year)
      textInput(
        inputId = "season", 
        label = "Enter an NBA season:"
      ),
      
      # select input to choose a team based on the selected season
      selectInput(
        inputId = "team", 
        label = "Select an NBA team:",
        choices = c("Select a season first"),  # default when no season selected
        selected = NULL  # no team selected initially
      ),
      
      # action button to show stats for the selected season
      actionButton("show_stats", "Show Season Stats"),
      
      # UI output for displaying stats
      uiOutput("stats")
    ),
    
    mainPanel(
      tabsetPanel(
        # tab to display a plot of league-wide season stats
        tabPanel(
          title = "League-Wide Stats",
          plotOutput("season_stats_plot")  # league stats output
        ),
        
        # tab to display team information
        tabPanel(
          title = "Team Stats",
          tableOutput("top_5_players") # Output table for top 5 players
        )
      )
    )
  )
)

# define app server function
server = function(input, output, session) {
  
  # update team options based on selected season
  observeEvent(input$season, {
    # only proceed if a season has been entered in input
    if (input$season != "") {
      
      # filter data based on the selected season and extract unique team abbreviations
      filtered_teams = nba_data |>
        filter(grepl(paste0(input$season, "$"), as.character(season_id))) |>
        pull(team_abbreviation_home) |>
        unique() |>
        sort()
      
      # update selectInput with the filtered list of teams for the season
      updateSelectInput(session, "team", 
                        choices = filtered_teams,  # set available teams
                        selected = filtered_teams[1])  # first team listed is default
    }
  })
  
  # reactive expression to filter and average the 3-point percentages based on the selected season
  filtered_averages = eventReactive(input$show_stats, {
    # continue only if season has been entered
    if (input$season != "") {
      filter_and_average_fg3(nba_data, input$season)  # call 3p% function with season input
    }
  })
  
  # reactive to generate top 5 players by PPG for the selected team and season
  top_5_players <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_ppg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # render 3p% plot
  output$season_stats_plot = renderPlot({
    averages = filtered_averages()  # get filtered and averaged data
    
    if (!is.null(averages)) {
      # highest 3p% teams on top
      ggplot(averages, aes(x = reorder(team_abbreviation_home, average_fg3_pct_home), 
                           y = average_fg3_pct_home)) +
        geom_bar(stat = "identity", fill = "steelblue") +  # bar chart
        labs(
          title = paste("Average 3-Point Percentage for Teams in", input$season, "Season"),
          x = "Team",
          y = "Average 3-Point Percentage"
        ) +
        theme_minimal() + 
        coord_flip()
    }
  })
  
  # render the top 5 ppg table
  output$top_5_players <- renderTable({
    players <- top_5_players()
    
    if (!is.null(players)) {
      colnames(players) <- c("Player Name", "Points per Game")
      players
    }
  }, rownames = TRUE)
}


shinyApp(ui = ui, server = server)