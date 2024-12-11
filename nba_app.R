library(shiny)
library(dplyr)
library(stringr)
library(ggplot2)
library(knitr)
library(bslib)

# import data and functions from project.qmd file
source(
  purl("project.qmd", output = tempfile(), quiet = TRUE)
)

make_link_column = function(df) {
  function(i) {
    layout_columns(
      actionLink(inputId = paste0("game", df$game_id[i]),
                 label = if (df$season_type[i] != 'Playoffs') {
                   p(df$game_name[i])
                 } else {
                   p(paste0("Game ", i, df$game_name[i]))
                 })
    )
  }
}

# define UI for the app
ui <- fluidPage(

  titlePanel("NBA Season Summary"),
  sidebarLayout(
    sidebarPanel(
      # dropdown menu to select NBA season
      selectInput(
        inputId = "season",
        label = "Select an NBA season:",
        choices = as.character(2000:2022), # seasons from 1946 to 2023
        selected = "2023", # default selection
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
        ),
        
        # tab displaying team schedule
        tabPanel(
          title = "Team Schedule and Game Statistics",
          uiOutput("current_szn"),
          fluidRow(
            column(
              width = 12,
              h4("Preseason"),
              uiOutput("pre")
            )
          ),
          fluidRow(
            column(
              width = 6,
              h4("Regular Season"),
              uiOutput("regular")
            ),
            column(
              width = 6,
              h4("Playoffs"),
              uiOutput("playoffs")
            )
          )
        )
      )
    )
  ),
  # Place the logo and use manual CSS for alignment
  tags$div(
    style = "
      position: absolute; 
      left: 80px; 
      bottom: 200px; 
      width: 20%; 
      text-align: center; 
      padding-top: 5px;",
    imageOutput("team_logo")
  )
)

display_schedule_gamestats = function(input, output, session) {
  if (input$season != "" && input$team != "") {
      req(input$season, input$team)
      
      games = reactiveValues(
        observers = list()
      )
      
      purrr::walk(games$observers, ~ .x$destroy())
      output$links = NULL
      
      df = get_games_for_seasonteam(nba_data, input$season, input$team)
      
      pre = df$by.sub$`Pre Season`
      reg = df$by.sub$`Regular Season`
      plof = df$by.sub$Playoffs
      all_df = df$all
      
      pregame_links = {
        if (is.null(pre)) {
          p("No games found for the pre-season.")
        } else {
          purrr::map(seq_len(nrow(pre)), make_link_column(pre))
        }
      }
      
      regular_links = {
        if (is.null(reg)) {
          p("No games found for the regular season.")
        } else {
          purrr::map(seq_len(nrow(reg)), make_link_column(reg))
        }
      }
      
      playoffs_links = {
        if (is.null(plof) || length(names(plof)) == 0) {
          p("No games found for the playoffs.")
        } else {
          teams = names(plof)
          print(teams)
          purrr::map(seq_len(length(teams)), \(team_i) {
            df.playoff = plof[[teams[team_i]]]
            list(
              h6(teams[team_i]),
              purrr::map(seq_len(nrow(df.playoff)), make_link_column(df.playoff))
            )
          })
        }
      }
      
      yr = as.integer(input$season)
      output$regular = renderUI(regular_links)
      output$pre = renderUI(pregame_links)
      output$playoffs = renderUI(playoffs_links)
      output$current_szn = renderUI(
        list(h2(paste0("The ", yr, '-', yr + 1, " Season for  ", input$team)))
      )
      
      
      games$observers = purrr::map(
        seq_len(nrow(all_df)), 
        function(i) {
          label = paste0("game", all_df$game_id[i])
          
          observeEvent(input[[label]], {
            tables = summarize_game_stat(all_df, all_df$game_id[i])
            final.score = tables$final
            teams = colnames(tables$final)
            output$table = renderTable(tables$stats)
            output$final = renderTable(tables$final)
            
            showModal(modalDialog(
              title = all_df$game_name[i],
              div(
                style = "display: flex; justify-content: center; 
                           align-items: center; text-align: center;",
                tableOutput("final")
              ),
              tableOutput("table"),
              easyClose = TRUE,
              footer = NULL
            ))
          }, ignoreInit = TRUE)
        }
      )
    }
  }


# define app server function
server <- function(input, output, session) {
  observeEvent(input$team, display_schedule_gamestats(input, output, session))
  
  # update team options based on selected season
  observeEvent(input$season, {
    # only proceed if a season has been entered in input
    display_schedule_gamestats(input, output, session)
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
  
  
  # Create a reactive value to control when the logo is displayed
  logo_path <- reactiveVal(NULL)
  
  # Update the logo path when the "Show Season Stats" button is clicked
  observeEvent(input$show_stats, {
    if (!is.null(input$team)) {
      # Dynamically construct the file path for the selected team
      path <- file.path("finalized_logos", paste0(input$team, ".gif"))
      logo_path(path)  # Update the reactive value
    } else {
      # Set a default or empty value if no team is selected
      logo_path(NULL)
    }
  })
  
  # Render the image based on the reactive logo path
  output$team_logo <- renderImage({
    req(logo_path())  # Ensure the logo path is set before rendering
    
    list(
      src = logo_path(),
      contentType = "image/gif",
      alt = paste(input$team, "logo")
    )
  }, deleteFile = FALSE)
  
  
  
  
  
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
  
  # render league-wide plot
  output$season_stats_plot <- renderPlot({
    averages <- filtered_averages() # get filtered and averaged data
    
    if (input$league_graph=="Offense/Defense"){
      graph_team_rating(team_rating(nba_data,as.numeric(input$season)))
    } else if(input$league_graph=="3-Point"){
      graph_three_rating(three_pointer_stat(nba_data,as.numeric(input$season)))
    }  
  } ) |> bindEvent(c(input$show_stats,input$league_graph))
  
  # render time series plot for team field goal percentage
  output$team_3p_time_series <- renderPlot({
    games_data <- team_games()
    
    if (!is.null(games_data) && nrow(games_data) > 0) {
      ggplot(games_data, aes(x = as.Date(game_date), y = fg_pct)) + 
        geom_line(color = "blue", size = 1) +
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