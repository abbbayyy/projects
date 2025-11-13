library(shiny)
library(ggplot2)
library(caret)
library(DT)
library(plotly)

df <- read.csv("spotify_song_data.csv")

# Clean column names
colnames(df) <- make.names(colnames(df), unique = TRUE)

# Normalize Popularity to range 0-1
df$Popularity <- scales::rescale(df$Popularity, to = c(0, 1))

model <- glm(Popularity ~ Danceability + Energy + Beats.Per.Minute..BPM. + Loudness..dB. + Valence,
             data = df, 
             family = binomial)

# UI layout
ui <- fluidPage(
  titlePanel("Hit Song Predictor"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Enter Song Features"),
      
      sliderInput("danceability", "Danceability:", min = 0, max = 1, value = 0.5),
      sliderInput("energy", "Energy:", min = 0, max = 1, value = 0.5),
      sliderInput("loudness", "Loudness:", min = -60, max = 0, value = -20),
      sliderInput("tempo", "Tempo (BPM):", min = 50, max = 200, value = 120),
      sliderInput("valence", "Valence (Happiness):", min = 0, max = 1, value = 0.5),
      
      checkboxInput("include_energy", "Include Energy in Model", value = TRUE),
      
      actionButton("predict", "Predict Hit Probability", class = "btn-primary")
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel("Prediction and Plot", 
                 h3("Prediction Result"),
                 verbatimTextOutput("prediction"),
                 hr(),
                 h3("Top 10 Similar Songs"),
                 plotlyOutput("feature_plot")),  
        
        tabPanel("Song Data", 
                 h3("Song Data Table"),
                 DTOutput("table"))
      )
    )
  )
)

# Server Logic
server <- function(input, output) {
  
  observeEvent(input$predict, {
    
    user_input <- data.frame(
      Danceability = input$danceability,
      Energy = if (input$include_energy) input$energy else mean(df$Energy, na.rm = TRUE),
      Loudness..dB. = input$loudness,
      Beats.Per.Minute..BPM. = input$tempo,
      Valence = input$valence
    )
    
    # Make a prediction
    prediction <- predict(model, user_input, type = "response")
    output$prediction <- renderText({
      paste("Probability of being a hit song:", round(prediction * 100, 2), "%")
    })
    
    # Calculate similarity (Euclidean distance)
    df$distance <- sqrt(
      (df$Danceability - user_input$Danceability)^2 +
        (df$Energy - user_input$Energy)^2 +
        (df$Loudness..dB. - user_input$Loudness..dB.)^2 +
        (df$Beats.Per.Minute..BPM. - user_input$Beats.Per.Minute..BPM.)^2 +
        (df$Valence - user_input$Valence)^2
    )
    
    # Get the 10 closest songs
    top_songs <- df[order(df$distance), ][1:10, ]
    
    # Create the interactive plot
    output$feature_plot <- renderPlotly({
      plot_ly(
        data = top_songs,
        x = ~Danceability, 
        y = ~Popularity,  
        type = 'scatter', 
        mode = 'markers',
        marker = list(
          color = ~Energy,  # Color represents Energy level
          size = 10,        # Fixed size for all points
          opacity = 0.7
        ),
        hoverinfo = 'text',
        text = ~paste(
          "Title: ", Title, "<br>Artist: ", Artist, 
          "<br>Popularity: ", round(Popularity * 100, 2), "%",
          "<br>Energy: ", round(Energy, 2),
          "<br>BPM: ", Beats.Per.Minute..BPM.
        )
      ) %>%
        layout(
          title = "Top 10 Similar Songs",
          xaxis = list(title = "Danceability"),
          yaxis = list(title = "Popularity"),
          legend = list(title = list(text = 'Energy'))
        )
    })
  })
  

  output$table <- renderDT({
    datatable(df, options = list(pageLength = 5))
  })
}

# Run the app
shinyApp(ui = ui, server = server)
