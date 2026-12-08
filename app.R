library(shiny)

source("analysis.R", local = TRUE)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #fff9fb; }
    h2, h3 { color: #713f58; }
    .well { background-color: #f7e8ef; }
    #error { font-size: 20px; font-weight: bold; }
  "))),
  titlePanel("What Predicts Diamond Prices?"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("degree", "Polynomial degree", min = 1, max = 3, value = 1),
      p("Degree 1 fits a straight line for carat. Degrees 2 and 3 allow it to curve."),
      checkboxInput("quality", "Include cut, color, and clarity", value = FALSE),
      tags$hr(),
      h3("Validation RMSE"),
      textOutput("error"),
      p("Lower error means the predictions were closer to the actual prices.")
    ),
    mainPanel(
      h3("Actual vs. predicted prices"),
      p("Points closer to the dashed line represent more accurate predictions."),
      plotOutput("predictions"),
      h3("Data and method"),
      p("I used the Kaggle Diamonds dataset to predict price in US dollars.
         I split the data into 80% for training and 20% for validation.
         The regression model fits coefficients by minimizing squared errors
         on the training data. Every setting uses the same validation diamonds.")
    )
  )
)

server <- function(input, output) {
  predicted <- reactive({
    carat_terms <- c("carat", "I(carat^2)", "I(carat^3)")
    terms <- carat_terms[seq_len(input$degree)]
    
    if (input$quality) {
      terms <- c(terms, "cut", "color", "clarity")
    }
    
    model <- lm(reformulate(terms, response = "price"), data = train)
    predict(model, newdata = validation)
  })
  
  output$error <- renderText({
    error <- rmse(validation$price, predicted())
    paste0("$", formatC(error, format = "f", digits = 0, big.mark = ","))
  })
  
  output$predictions <- renderPlot({
    limits <- range(c(validation$price, predicted()))
    plot(
      validation$price, predicted(),
      xlim = limits, ylim = limits,
      xlab = "Actual price (USD)", ylab = "Predicted price (USD)",
      pch = 19, cex = 0.6,
      col = adjustcolor("#984d76", alpha.f = 0.2)
    )
    abline(0, 1, lty = 2, lwd = 2)
  })
}

shinyApp(ui, server)