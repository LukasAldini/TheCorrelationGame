## The Correlation Game 
## Author: Lukas Aldini 

## Load packages 
library(shiny)
library(ggplot2)
library(shinythemes)
library(dplyr)
library(cowplot)

## Function to generate correlated data
generate_correlated_data <- function(correlation, n) { ## Function with 'correlation' and 'n' as inputs
  
  alpha <- correlation ## 'alpha' is the correlation value
  beta <- sqrt(1 - correlation^2) ## 'beta' ensures the correct scaling for correlation
  
  x1 <- runif(n) ## Generate 'n' random values for 'x1'
  
  x2 <- alpha * x1 + beta * runif(n) ## Generate 'x2' as a combination of 'x1' and noise (noise to make "relaistic" data)
  
  return(data.frame(x1, x2)) ## Return the data frame with 'x1' and 'x2'
}

## Note: The code generates two correlated variables, x1 and x2, with a specified correlation. 
## It creates x1 as random values and then generates x2 by combining x1 with noise. The result is returned as a data frame.

## Define UI
ui <- fluidPage(
  theme = shinytheme("flatly"),  ## Set the theme to spacelab
  titlePanel("Correlation Game by Lukas Aldini"),
  
  tabsetPanel(
    tabPanel( ## ADD PLAYER TAB with explanation of the game
      "Add Player",
      h4("How to Play:"),
      p("Hi and welcome to the Correlation Game ! The aim of the game is to learn about correlations and then test this in a guessing-game. To do this, you must first add one or more players using the 'Add Player' button and then you can start!"),
      p("In the 'Learn About Correlation' tab, you will first get a short overview about correlation. Then, you can look at the graph in the 'Scatter Plot & Guess' tab and give your guess for the shown correlation. In the 'Solution' tab, you can see how close you were to the correct value. You can also play this with friends to see who is closer."),
      p("In the 'Sandbox' tab, you can play with different correlations and observations to see live how these values affect a simulated correlation."),
      textInput("newPlayer", "Enter new player name:"),
      actionButton("addPlayer", "Add Player"), ## Button for player
      uiOutput("playerSelectUI")
    ),
    tabPanel(
      "Learn About Correlation", ## New Tab for the "Learn About Correlatiob"
      h4("Introduction to Correlation"),
      p("Correlation is a statistical measure that expresses the extent to which two variables are linearly related. It is a value between -1 and 1, where:"),
      tags$ul(
        tags$li("1 indicates a perfect positive linear relationship."), ## for graph 1
        tags$li("0 indicates no linear relationship."), ## for graph 2
        tags$li("-1 indicates a perfect negative linear relationship.") ## for graph 3
      ),
      p("Correlation values closer to 1 or -1 indicate stronger relationships, while values closer to 0 indicate weaker or no relationship."), ## Text to explain a "0" corr
      h4("Examples"),
      plotOutput("examplePlot")
    ),
    tabPanel(
      "Scatter Plot & Guess", ## SCATTER & GUESS TAB 
      plotOutput("scatterPlot"), 
      numericInput("playerGuess", "Enter your correlation guess:", value = 0, min = -1, max = 1, step = 0.01), ## Guess num. input
      actionButton("submitGuess", "Submit Guess"), ## Button to submit guess
      textOutput("guessOutput") ## Guess
    ),
    tabPanel(
      "Solution", ## SOLUTION TAB 
      h4("True correlation value"),
      verbatimTextOutput("correlationOutput"), ## Correlation
      h4("Player's guess"),
      verbatimTextOutput("differenceOutput"), # Difference
      textOutput("feedbackOutput"), ## Feedback 
      textOutput("interpretationOutput"), ## output for interpretation
      tableOutput("rankingOutput") ## Output for ranking table
    ),
    tabPanel(
      "Sandbox", ## SANDBOX TAB 
      sliderInput("sandboxCorrelation", "Correlation Coefficient:", min = -1, max = 1, value = 0, step = 0.01), ## Slider input
      numericInput("sandboxN", "Number of Observations:", value = 100, min = 10, step = 1), ## Num of observed. (value range)
      plotOutput("sandboxPlot")
    )
  )
)

## Define server
server <- function(input, output, session) {
  
  ## Reactive value to store the list of players (from the Add-Players-Tab)
  players <- reactiveVal(c()) 
  
  ## Reactive value to store the guesses (from the Scatter & Guess Tab)
  guesses <- reactiveVal(data.frame(Player = character(), Guess = numeric(), Difference = numeric(), stringsAsFactors = FALSE)) ## Needed for the ranking 
  
  ## Observe the add player button
  observeEvent(input$addPlayer, {
    new_player <- input$newPlayer
    if (new_player != "" && !(new_player %in% players())) { ## Check if new player is [ a) not empty & b) not already existing) if so, add the input-name ]
      players(c(players(), new_player))
      updateTextInput(session, "newPlayer", value = "")
    }
  })
  
  ## Generate the player selection UI
  output$playerSelectUI <- renderUI({
    selectInput("currentPlayerSelect", "Select Player:", choices = players()) ## Chose player from list (genereted by the add player button input)
  })
  
  ## See the current player
  output$currentPlayer <- renderText({
    paste("Currently playing:", input$currentPlayerSelect) ## Display the chosen player
  })
  
  ## Generate the correlated data
  correlation <- runif(1, -1, 1)
  df <- generate_correlated_data(correlation = correlation, n = 100) ## Genereate a dataset with values from -1 to 1 with n=100
  
  ## Output scatter plot
  output$scatterPlot <- renderPlot({
    ggplot(df, aes(x = x1, y = x2)) +
      geom_point(color = "blue", size = 3, alpha = 0.6) +  ## Bigger points
      labs(x = "X1", y = "X2", title = "Scatter Plot of X1 and X2") +  ## Labels for the plot
      theme_minimal() +  ## Standard theme
      theme(
        plot.background = element_rect(fill = "white"),  ## Background coloring
        panel.grid.major = element_line(color = "gray", linetype = "dotted"),  ## add a grid
        panel.grid.minor = element_blank()  ## leave small grids blank
      )
  })
  
  ## Show the correlation
  output$correlationOutput <- renderPrint({
    correlation
  })
  
  ## Observe the submit guess button & calc the diff. [needed for the ranking system]
  observeEvent(input$submitGuess, {
    if (!is.null(input$currentPlayerSelect)) {
      new_guess <- data.frame(Player = input$currentPlayerSelect, 
                              Guess = input$playerGuess, ## Guess = input by player
                              Difference = abs(correlation - input$playerGuess)) ## Calc. the diff
      guesses(rbind(guesses(), new_guess))
    }
  })
  
  ## See the player's guess (what was typed in "enter guess")
  output$guessOutput <- renderText({
    paste(input$currentPlayerSelect, "guessed", input$playerGuess) ## Paste what was guessed by the guess input (from player)
  })
  
  ## Calculate the difference and show feedback
  output$differenceOutput <- renderPrint({
    difference <- abs(correlation - input$playerGuess) ## Again diff calculation. 
    paste("The player's guess was:", input$playerGuess) ## Sentence to show the players guess 
  })
  
  ## Feedback based on the difference (if else to have right and wrong)
  output$feedbackOutput <- renderText({
    difference <- abs(correlation - input$playerGuess)
    if (difference < 0.1) {
      "Great Guess!" ## What should be said if the guess is < 0.1 away from the true value
    } else {
      paste("You were off by", round(difference, 2)) ## What should be said if the guess is >0,1 away from the true value
    }
  })
  
  ## Interpretation of the correlation coefficient via text output
  output$interpretationOutput <- renderText({
    dir <- ifelse(correlation > 0, "positive", "negative") ## pos or neg correlation
    mag <- abs(correlation)
    magnitude <- if (mag < 0.3) { ## Intervall to tell if the corr is "weak","moderate" or "strong"
      "weak"
    } else if (mag < 0.7) {
      "moderate"
    } else {
      "strong"
    }
    
    paste("The correlation coefficient is", round(correlation, 2),
          "which indicates a", dir, "correlation of", magnitude, "magnitude.") ## Paste pos/neg and the strength of the corr in a sentence
  })
  
  ## Generate examples plot in Learn About Correlation tab [Graphs genearated by GPT]
  output$examplePlot <- renderPlot({
    ## Perfect positive correlation example
    df_positive <- data.frame(x1 = 1:5, x2 = 1:5) ## X and Y go from 1 to 5 twhich shows a positive correlation "more x = more y"
    ## Perfect negative correlation example
    df_negative <- data.frame(x1 = 1:5, x2 = 5:1) ## Y goes from 5 to 1 which shows a negative correlation "more x less y" 
    ## No correlation example
    df_no_correlation <- data.frame(x1 = 1:5, x2 = c(1, 2, 1, 2, 1)) ## The fact that the points are at 1,2,1,2 is intended to represent "randomness", as no linear correlation is visible through the points 
    
    ## Plotting all examples
    p1 <- ggplot(df_positive, aes(x = x1, y = x2)) +
      geom_point(color = "darkgreen", size = 3) +
      labs(x = "X1", y = "X2", title = "Perfect Positive Correlation") +
      theme_minimal()
    
    p2 <- ggplot(df_negative, aes(x = x1, y = x2)) +
      geom_point(color = "darkred", size = 3) +
      labs(x = "X1", y = "X2", title = "Perfect Negative Correlation") +
      theme_minimal()
    
    p3 <- ggplot(df_no_correlation, aes(x = x1, y = x2)) +
      geom_point(color = "darkorange", size = 3) +
      labs(x = "X1", y = "X2", title = "No Correlation") +
      theme_minimal()
    
    ## Arrange plots in a grid
    plot_grid(p1, p2, p3, ncol = 1)
  })
  
  ## Generate and render scatter plot in Sandbox tab
  observeEvent({
    input$sandboxCorrelation ## Take the sandbox corr as input 
    input$sandboxN
  }, {
    df_sandbox <- generate_correlated_data(correlation = input$sandboxCorrelation, n = input$sandboxN)
    output$sandboxPlot <- renderPlot({
      ggplot(df_sandbox, aes(x = x1, y = x2)) +
        geom_point(color = "darkblue", size = 3, alpha = 0.6) +  ## Points of the plot
        labs(x = "X1", y = "X2", title = "Live-Sandbox Scatter Plot") +  ## Label
        theme_minimal() +  ## Use minimal theme
        theme(
          plot.background = element_rect(fill = "white"),  ## Set background color
          panel.grid.major = element_line(color = "gray", linetype = "dotted"),  ## Add big grid lines
          panel.grid.minor = element_blank()  ## Remove minor grid lines
        )
    })
  })
  
  ## Render the ranking table
  output$rankingOutput <- renderTable({
    guesses() %>%
      arrange(Difference) %>%
      mutate(Rank = row_number()) %>%
      select(Rank, Player, Guess, Difference) %>%
      head(3) ## Show top 3 closest guesses (changed from 10 to 3 since 10 is too much)
  })
}

## Run the app 
shinyApp(ui = ui, server = server)
