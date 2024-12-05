library(shiny)

shinyApp(
  ui = fluidPage(
    titlePanel("NBA Seasons"),
    sidebarLayout(
      sidebarPanel(
        textInput(
          inputId = "season", 
          label = "Enter an NBA season:"
        ),
        selectInput(
          inputId = "team", 
          label = "Select an NBA team:",
          choices = c("1", "2", "3", "4"),
          selected = "1"
        ),
        actionButton("show_stats", "Show Season Stats"),
        uiOutput("stats")
      ),
      mainPanel(
        tabsetPanel(
          tabPanel(
            title = "NBA League Stats",
            textOutput("season_selected")
          ),
          tabPanel(
            title = "Team Stats",
            textOutput("team_selected")
          )
        )
      )
    )
  ),
  server = function(input, output, session) {
    season_text <- eventReactive(input$show_stats, {
      if (input$season != "") {
        paste("You entered the season:", input$season)
      } else {
        "No season entered."
      }
    })
    
    team_text <- eventReactive(input$show_stats, {
      paste("You selected the team:", input$team)
    })
    
    output$season_selected <- renderText({
      season_text()
    })
    
    output$team_selected <- renderText({
      team_text()
    })
  }
)
