#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(ggplot2)
library (dplyr)

#Load data
spotify_songs <- read.csv("data/spotify_songs.csv")

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Spotify Popularity"),
    
    # App description / where the data came from
    h3("About My App"),
    p("My app uses Spotify song data from 2020 to see what music genres were most popular and to see if popular songs sound different than songs that aren't popular."),
    p("Data: ",
      a("TidyTuesday Spotify Songs", 
        href = "https://github.com/rfordatascience/tidytuesday/tree/main/data/2020/2020-01-21")), 
   
    # Sidebar with controls  
    sidebarLayout(
        sidebarPanel(
            selectInput("group", "Compare by:",
                        choices = c("Genre", "Sub-Genre")),
            checkboxGroupInput("genres", "Genres to show:",
                               choices = c("pop", "latin", "rap", "rock", "r&b", "edm"),
                               selected = c("pop", "edm")),
            selectInput("feature", "Song feature:",
                        choices = c("danceability", "energy", "valence", "acousticness", "speechiness", "loudness", "tempo"))
        ),

        # Show all three plots
        mainPanel(
           plotOutput("genrePlot"),
           plotOutput("popHist"),
           plotOutput("featurePlot")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

#I modeled these plots off of the homework from module 3

# Plot 1: Average popularity by genre or sub-genre
output$genrePlot <- renderPlot({
    if (input$group == "Genre") {
      spotify_songs$group <- spotify_songs$playlist_genre
    } else {
      spotify_songs$group <- spotify_songs$playlist_subgenre
    }
    
    avg_data <- spotify_songs %>%
      group_by(group) %>%
      summarise(avg_pop = mean(track_popularity))
    
    ggplot(avg_data, aes(x = reorder(group, avg_pop), y = avg_pop)) +
      geom_col(fill = "pink", color = "maroon") +
      coord_flip() +
      ggtitle("Average Popularity") +
      labs(x = input$group, y = "Average popularity (0-100)") +
      theme(axis.text = element_text(size = 12),
            axis.title = element_text(size = 14),
            plot.title = element_text(size = 18, face = "bold"))
  })
  
# Plot 2: Histogram of popularity for the checked genres
output$popHist <- renderPlot({
    chosen <- spotify_songs %>%
      filter(playlist_genre %in% input$genres)
    
    ggplot(chosen, aes(x = track_popularity, fill = playlist_genre)) +
      geom_histogram(binwidth = 5, color = "pink", alpha = 0.8) +
      scale_x_continuous(breaks = seq(0, 100, 10)) +
      scale_fill_brewer(palette = "PuRd") +
      ggtitle("Popularity Distribution by Genre") +
      labs(x = "Popularity (0-100)", y = "Number of songs", fill = "Genre") +
      theme(axis.text = element_text(size = 12),
            axis.title = element_text(size = 14),
            plot.title = element_text(size = 18, face = "bold"))
  })


#I modeled this plot off of the homework from module 4

# Plot 3: Do popular songs sound different than songs that aren't popular?

output$featurePlot <- renderPlot({
  spotify_songs$popular <- ifelse(spotify_songs$track_popularity >= 70,
                                  "Popular (70+)", "Not popular")
  spotify_songs$feature_value <- spotify_songs[[input$feature]]
  
  spotify_songs %>%
    ggplot(aes(x = popular, y = feature_value, fill = popular)) +
    geom_boxplot(linewidth = 1.3,
                 outlier.alpha = 1/15,
                 outlier.size = 5) +
    scale_fill_manual(values = c("pink", "maroon")) +
    xlab("Song Popularity") +
    ylab(input$feature) +
    ggtitle(paste0(input$feature, " - Popular vs Not Popular Songs")) +
    theme(axis.text = element_text(size = 12),
          axis.title = element_text(size = 16),
          plot.title = element_text(size = 18, face = "bold"),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 1.2),
          legend.position = "none")
})

}

# Run the application 
shinyApp(ui = ui, server = server)
