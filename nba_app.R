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
          label = "Select an NBA season:",
          choices = c("1", "2", "3", "4"),
          selected = "1"
        ),
        actionButton("show_stats", "Show Season Stats"),
        uiOutput("stats")
      ),
      mainPanel(
        textOutput("team_selected"),
        textOutput("season_selected")
      )
    )
  ),
  server = function(input, output, session) {
    output$team_selected <- renderText({
      paste("You selected the team:", input$team)
    })
    
    output$season_selected <- renderText({
      if (input$season != "") {
        paste("You entered the season:", input$season)
      } else {
        "No season entered."
      }
    })
  }
)
