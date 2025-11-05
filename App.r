library(shiny)
library(dplyr)
library(ggplot2)
library(tidyr)
library(stringr)

# --- Read CSV ---
projections <- read.csv("mlb_projections.csv")

# --- Default scoring settings ---
default_scoring <- list(
  HR = 4, RBI = 1, R = 1, SB = 2, K_bat = -1, BB_bat = 1,
  K_pitch = -1, BB_pitch = -1, HR_allowed = -1, H_allowed = -0.1,
  Saves = 5, Hlds = 3, ERA = -2, WHIP = -1
)

# --- UI ---
ui <- fluidPage(
  titlePanel("MLB Projections with Custom Scoring"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("rest_games", "Games Remaining:", 50, min = 0, max = 162),
      sliderInput("bat_factor", "Batting Factor", 0.5, 1.5, 1, 0.05),
      sliderInput("pitch_factor", "Pitching Factor", 0.5, 1.5, 1, 0.05),
      hr(),
      h4("Points Per Stat (Editable)"),
      numericInput("pts_HR", "HR points:", default_scoring$HR),
      numericInput("pts_RBI", "RBI points:", default_scoring$RBI),
      numericInput("pts_R", "R points:", default_scoring$R),
      numericInput("pts_SB", "SB points:", default_scoring$SB),
      numericInput("pts_K_bat", "K (batting) points:", default_scoring$K_bat),
      numericInput("pts_BB_bat", "BB (batting) points:", default_scoring$BB_bat),
      numericInput("pts_K_pitch", "K (pitching) points:", default_scoring$K_pitch),
      numericInput("pts_BB_pitch", "BB (pitching) points:", default_scoring$BB_pitch),
      numericInput("pts_HR_allowed", "HR allowed points:", default_scoring$HR_allowed),
      numericInput("pts_H_allowed", "H allowed points:", default_scoring$H_allowed),
      numericInput("pts_Saves", "Saves points:", default_scoring$Saves),
      numericInput("pts_Hlds", "Holds points:", default_scoring$Hlds),
      numericInput("pts_ERA", "ERA points:", default_scoring$ERA),
      numericInput("pts_WHIP", "WHIP points:", default_scoring$WHIP),
      hr(),
      selectInput("position_filter", "Filter by Position:", choices = c("All", unique(unlist(str_split(projections$positions, ",")))), selected = "All")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Table", tableOutput("projTable")),
        tabPanel("Points Table", tableOutput("pointsTable")),
        tabPanel("Plots", plotOutput("projPlot"))
      )
    )
  )
)

# --- Server ---
server <- function(input, output) {
  
  reactive_proj <- reactive({
    df <- projections
    
    # Filter by position
    if(input$position_filter != "All") {
      df <- df %>% filter(str_detect(positions, input$position_filter))
    }
    
    # Adjust for batting / pitching factors
    df <- df %>%
      mutate(
        adj_H = H * input$bat_factor,
        adj_1B = `1B` * input$bat_factor,
        adj_2B = `2B` * input$bat_factor,
        adj_3B = `3B` * input$bat_factor,
        adj_HR = HR * input$bat_factor,
        adj_R = R * input$bat_factor,
        adj_RBI = RBI * input$bat_factor,
        adj_SB = SB * input$bat_factor,
        adj_CS = CS * input$bat_factor,
        adj_K_bat = K_bat * input$bat_factor,
        adj_BB_bat = BB * input$bat_factor,
        
        adj_K_pitch = K_pitch * input$pitch_factor,
        adj_BB_pitch = BB_pitch * input$pitch_factor,
        adj_H_allowed = H_allowed * input$pitch_factor,
        adj_HR_allowed = HR_allowed * input$pitch_factor,
        adj_Hlds = Hlds * input$pitch_factor,
        adj_Saves = Saves * input$pitch_factor,
        adj_ERA = ERA * input$pitch_factor,
        adj_WHIP = WHIP * input$pitch_factor
      )
    
    # Adjust for remaining season
    df <- df %>%
      mutate(
        rest_H = adj_H / G * input$rest_games,
        rest_HR = adj_HR / G * input$rest_games,
        rest_RBI = adj_RBI / G * input$rest_games,
        rest_R = adj_R / G * input$rest_games,
        rest_SB = adj_SB / G * input$rest_games,
        rest_K_bat = adj_K_bat / G * input$rest_games,
        rest_BB_bat = adj_BB_bat / G * input$rest_games,
        rest_K_pitch = adj_K_pitch / G * input$rest_games,
        rest_BB_pitch = adj_BB_pitch / G * input$rest_games,
        rest_H_allowed = adj_H_allowed / G * input$rest_games,
        rest_HR_allowed = adj_HR_allowed / G * input$rest_games,
        rest_Hlds = adj_Hlds / G * input$rest_games,
        rest_Saves = adj_Saves / G * input$rest_games,
        rest_ERA = adj_ERA / G * input$rest_games,
        rest_WHIP = adj_WHIP / G * input$rest_games
      )
    
    df
  })
  
  reactive_points <- reactive({
    df <- reactive_proj()
    
    # Compute points using user inputs
    df <- df %>%
      mutate(
        points = rest_HR * input$pts_HR +
                 rest_RBI * input$pts_RBI +
                 rest_R * input$pts_R +
                 rest_SB * input$pts_SB +
                 rest_K_bat * input$pts_K_bat +
                 rest_BB_bat * input$pts_BB_bat +
                 rest_K_pitch * input$pts_K_pitch +
                 rest_BB_pitch * input$pts_BB_pitch +
                 rest_HR_allowed * input$pts_HR_allowed +
                 rest_H_allowed * input$pts_H_allowed +
                 rest_Hlds * input$pts_Hlds +
                 rest_Saves * input$pts_Saves +
                 rest_ERA * input$pts_ERA +
                 rest_WHIP * input$pts_WHIP
      )
    df
  })
  
  # Table output
  output$projTable <- renderTable({
    reactive_proj() %>%
      select(player, positions, rest_H, rest_HR, rest_RBI, rest_R, rest_SB, rest_K_bat, rest_BB_bat,
             rest_K_pitch, rest_BB_pitch, rest_HR_allowed, rest_H_allowed, rest_Hlds, rest_Saves,
             rest_ERA, rest_WHIP)
  })
  
  # Points table
  output$pointsTable <- renderTable({
    reactive_points() %>%
      select(player, positions, points) %>%
      arrange(desc(points))
  })
  
  # Plot top 15 players by points
  output$projPlot <- renderPlot({
    df <- reactive_points() %>%
      arrange(desc(points)) %>%
      head(15)
    
    ggplot(df, aes(x = reorder(player, points), y = points, fill = positions)) +
      geom_bar(stat = "identity") +
      coord_flip() +
      labs(x = "Player", y = "Projected Points", title = "Top 15 Players") +
      theme_minimal()
  })
  
}

# --- Run App ---
shinyApp(ui = ui, server = server)
