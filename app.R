library(shiny)

source("prepare_data.R", local = TRUE)
source("model.R", local = TRUE)

ui <- fluidPage(
  titlePanel("Would They Recommend It?"),
  
  textAreaInput(
    "review", "Enter a clothing review",
    placeholder = "The dress is pretty, but the zipper feels cheap.",
    rows = 4
  ),
  
  sliderInput(
    "cutoff", "Recommendation cutoff",
    min = 0.05, max = 0.95, value = 0.50, step = 0.05
  ),
  helpText("The model predicts ‘Recommend’ if the score is at or above this cutoff."),
  
  sliderInput(
    "alpha", "Word-count smoothing (alpha)",
    min = 0.1, max = 10, value = 1, step = 0.1
  ),
  helpText("Increasing smoothing makes the model rely less on words that rarely appear in the training reviews."),
  
  textOutput("prediction"),
  
  tags$hr(),
  tags$h2("About the data and model"),
  
  tags$p(
    "This app uses a sample of 8,000 reviews from Kaggle's Women's
    E-Commerce Clothing Reviews dataset. It uses the review text to
    predict whether the shopper recommended the item."
  ),
  
  tags$p(
    "Multinomial Naive Bayes learns which words appear more often in
    each recommendation group. All reviews of the same item stayed
    together in either the training or test set, which let us evaluate
    the model on reviews of items it hadn't seen during training."
  ),
  
  tags$p(
    "At the default settings, the model correctly classified 87.8% of
    the 1,569 test reviews. Always predicting Recommend gave 80.4% accuracy."
  )
)

server <- function(input, output, session) {
  output$prediction <- renderText({
    current_model <- fit_model(alpha = input$alpha)
    score <- predict_review(input$review, current_model)
    
    validate(need(
      !is.na(score),
      "Enter a review to see a prediction."
    ))
    
    label <- if (score >= input$cutoff) {
      "Recommend"
    } else {
      "Do not recommend"
    }
    
    sprintf("Prediction: %s (model score: %.1f%%)", label, 100 * score)
  })
}

shinyApp(ui, server)