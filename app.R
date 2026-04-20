#The name of the R document is named to app.R
library(shiny)
library(mongolite)
library(ggplot2)
library(plotly)
library(dplyr)
library(wordcloud2)

MongoURL <- "mongodb+srv://s1388153:123abc@tutorial0.h9rhyeo.mongodb.net/?appName=tutorial0"
DB_NAME <- "project"
COLLECTION_PRED <- "predictions"

get_predictions <- function() {
  conn <- mongo(collection = COLLECTION_PRED, db = DB_NAME, url = MongoURL)
  data <- conn$find(fields = '{"video_id":1, "comment":1, "predicted_label":1, "_id":0}')
  conn$disconnect()
  data
}

#Here is the beginning of building UI
ui <- fluidPage(
  titlePanel("YouTube Comments Analysis – EV / ICE Sentiment"),
  sidebarLayout(
    sidebarPanel(
      selectInput("label", "Filter by Predicted Label",
                  choices = c("All", "ev", "ice", "neutral", "ev_c", "ev_f"),
                  selected = "All"),
      sliderInput("topN", "Show Top N Videos", min = 5, max = 30, value = 10),
      hr(),
      helpText("Data from ~98k comments.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Distribution", 
                 plotlyOutput("barPlot"), 
                 plotlyOutput("piePlot")),
        tabPanel("Word Cloud", 
                 wordcloud2Output("wordcloud"))
      )
    )
  )
)

#Here is the beginning of building the server
server <- function(input, output, session) {
  
  full_data <- reactive({
    get_predictions()
  })
  
  filtered_data <- reactive({
    df <- full_data()
    if (input$label != "All") {
      df <- df %>% filter(predicted_label == input$label)
    }
    df
  })
  
  #Here is the bar chart
  output$barPlot <- renderPlotly({
    counts <- full_data() %>%
      group_by(predicted_label) %>%
      summarise(count = n()) %>%
      arrange(desc(count))
    p <- ggplot(counts, aes(x = reorder(predicted_label, -count), y = count, fill = predicted_label)) +
      geom_bar(stat = "identity") +
      labs(title = "Number of Comments per Predicted Label", x = "Label", y = "Count") +
      theme_minimal() + theme(legend.position = "none")
    ggplotly(p)
  })
  
  #Here is the pie chart
  output$piePlot <- renderPlotly({
    counts <- full_data() %>%
      group_by(predicted_label) %>%
      summarise(count = n())
    plot_ly(counts, labels = ~predicted_label, values = ~count, type = "pie",
            textinfo = "label+percent", hoverinfo = "label+value") %>%
      layout(title = "Proportion of Each Label")
  })
  
  #Here is the word cloud
  output$wordcloud <- renderWordcloud2({
    df <- filtered_data()
    if (nrow(df) == 0) return(NULL)
    stopwords <- c("the","and","to","of","a","in","is","it","you","that","this","for","on","with","be","i","are","as","at","or","was","by","have","from","but","not","they","we","your","my","so","just","can","like","if","will","all","get","about","out","has","had","some","would","could","there","their","what","when","where","who","which","how","then","than","into","upon","these","those","after","before","up","down","very","only","really","very","too","also","even","such","car","cars","its","cant","dont","see","pay","ive")
    words <- df$comment %>%
      tolower() %>%
      gsub("[^a-z ]", "", .) %>%
      strsplit(" ") %>%
      unlist()
    words <- words[!words %in% stopwords & nchar(words) > 2]
    word_freq <- as.data.frame(table(words))
    word_freq <- word_freq[order(-word_freq$Freq), ]
    word_freq <- head(word_freq, 100)
    wordcloud2(word_freq, size = 0.8, shape = "circle")
  })
  
}

shinyApp(ui, server)