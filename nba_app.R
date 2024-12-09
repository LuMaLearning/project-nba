library(shiny)
library(dplyr)
library(ggplot2)
library(knitr)

# import data and functions from project.qmd file
source(
  purl("project.qmd", output = tempfile(), quiet = TRUE)
)

# define UI for the app
ui <- fluidPage(

  titlePanel("NBA Season Summary"),
  sidebarLayout(
    sidebarPanel(
      # dropdown menu to select NBA season
      selectInput(
        inputId = "season",
        label = "Select an NBA season:",
        choices = as.character(1946:2022), # seasons from 1946 to 2023
        selected = "2023", # default selection
        label = "Enter the starting year of an NBA season:"
      ),
      
      # select input to choose a team based on the selected season
      selectInput(
        inputId = "team",
        label = "Select an NBA team:",
        choices = c("Select a season first"), # default when no season selected
        selected = NULL # no team selected initially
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
   
          radioButtons(
            inputId = "league_graph",
            label = "Select a statistic to graph:",
            choices = c("Offense/Defense","3-Point"),
            selected = "Offense/Defense",
            inline = TRUE
          ),
          plotOutput("season_stats_plot") # league stats output
        ),
        
        # tab to display team information
        tabPanel(
          title = "Team Stats",
          fluidRow(
            column(
              width = 4,
              h4("Top 5 Players by PPG"),
              tableOutput("top_5_points") # table for PPG
            ),
            column(
              width = 4,
              h4("Top 5 Players by RPG"),
              tableOutput("top_5_rebounds") # table for RPG
            ),
            column(
              width = 4,
              h4("Top 5 Players by APG"),
              tableOutput("top_5_assists") # table for APG
            )
          ),
          plotOutput("team_3p_time_series"), # plot for fg% time series
          
          # html to format top 5 table
          tags$style(HTML(
            "table {
               width: 100%;
               margin-top: 10px;
               border-collapse: collapse;
             }
             th {
               background-color: #f2f2f2;
               font-weight: bold;
               text-align: left;
               padding: 8px;
             }
             td {
               padding: 8px;
               border: 1px solid #ddd;
             }
             tr:nth-child(even) {
               background-color: #f9f9f9;
             }
             tr:hover {
               background-color: #f1f1f1;
             }"
          ))
        )
      )
    )
  )
)

# define app server function
server <- function(input, output, session) {
  # update team options based on selected season
  observeEvent(input$season, {
    # only proceed if a season has been entered in input
    if (input$season != "") {
      # filter data based on the selected season and extract unique team abbreviations
      filtered_teams <- nba_data |>
        filter(grepl(paste0(input$season, "$"), as.character(season_id))) |>
        pull(team_abbreviation_home) |>
        unique() |>
        sort()
      
      # update selectInput with the filtered list of teams for the season
      updateSelectInput(session, "team",
                        choices = filtered_teams, # set available teams
                        selected = filtered_teams[1]
      ) # first team listed is default
    }
  })
  
  # reactive expression to filter and average the 3-point percentages based on the selected season
  filtered_averages <- eventReactive(input$show_stats, {
    # continue only if season has been entered
    if (input$season != "") {
      filter_and_average_fg3(nba_data, input$season) # call 3p% function with season input
    }
  })
  
  # reactive for top 5 points per game
  top_5_points <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_ppg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # reactive for top 5 rebounds per game
  top_5_rebounds <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_rpg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # reactive for top 5 assists per game
  top_5_assists <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      get_top5_apg_for_team_and_season(player_data_transformed, input$team, input$season)
    }
  })
  
  # reactive for team games dataset
  team_games <- eventReactive(input$show_stats, {
    if (input$season != "" && input$team != "") {
      team_fgp_per_game(nba_data, input$season, input$team) # Call custom function
    }
  })
  
  # render table for points per game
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
  
  # render table for rebounds per game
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
  
  # render table for assists per game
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
  
  # render 3p% plot
  output$season_stats_plot <- renderPlot({
    averages <- filtered_averages() # get filtered and averaged data
    
    if (input$league_graph=="Offense/Defense"){
      graph_team_rating(team_rating(nba_data,input$season))
    } else{
      if (!is.null(averages)) {
        # highest 3p% teams on top
        ggplot(averages, aes(
          x = reorder(team_abbreviation_home, average_fg3_pct_home),
          y = average_fg3_pct_home
        )) +
          geom_bar(stat = "identity", fill = "steelblue") + # bar plot
          labs(
            title = paste("Average 3-Point Percentage for Teams in", input$season, "Season"),
            x = "Team",
            y = "Average 3-Point Percentage"
          ) +
          theme_minimal() +
          coord_flip()
      }
    }  
  } |> bindEvent(input$show_stats))
  
  # render time series plot for team field goal percentage
  output$team_3p_time_series <- renderPlot({
    games_data <- team_games()
    
    if (!is.null(games_data) && nrow(games_data) > 0) {
      ggplot(games_data, aes(x = as.Date(game_date), y = fg_pct)) + 
        geom_bar(stat = "identity", fill = "blue", width = 0.8) +
        labs(
          title = paste("Game-to-Game Field Goal Percentage for", input$team, "in", input$season, "Season"),
          x = "Date",
          y = "Field Goal Percentage"
        ) +
        theme_minimal()
    }
  })
}

shinyApp(ui = ui, server = server)