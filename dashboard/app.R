# dashboard/app.R
library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(here)

# Load data (must use relative paths for Shiny)
data <- read.csv("../data/processed/cleaned_data.csv")

ui <- fluidPage(
  titlePanel("Higher Education: Student Risk Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      h3("Key Performance Indicators"),
      p("Total Students in Dataset:"), verbatimTextOutput("total_students"),
      p("Percentage of At-Risk Students (Grade 0-2):"), verbatimTextOutput("risk_pct"),
      
      hr(),
      h3("Predict a Student's Risk"),
      sliderInput("hours", "Study Hours Category (1=Low, 5=High):", min = 1, max = 5, value = 3),
      sliderInput("absences", "Absence Category (1=Low, 5=High):", min = 1, max = 5, value = 2),
      actionButton("predict_btn", "Calculate Risk"),
      br(), br(),
      verbatimTextOutput("prediction_text")
    ),
    
    mainPanel(
      h3("Grade Distribution by Risk Status"),
      plotOutput("grade_plot"),
      h3("Model Insights"),
      p("Based on our logistic regression model, higher absence categories significantly increase the odds of a student being at risk, while higher study hours decrease the odds.")
    )
  )
)

server <- function(input, output) {
  # KPIs
  output$total_students <- renderText({ nrow(data) })
  output$risk_pct <- renderText({ 
    paste0(round(mean(data$at_risk == 1) * 100, 1), "%") 
  })
  
  # Plot
  output$grade_plot <- renderPlot({
    ggplot(data, aes(x = factor(final_grade), fill = factor(at_risk, levels = c(0, 1)))) +
      geom_bar() +
      scale_fill_manual(values = c("0" = "#2ecc71", "1" = "#e74c3c"),
                        breaks = c("0", "1"),
                        labels = c("Safe (Grades 3-7)", "At Risk (Grades 0-2)"),
                        name = "Status") +
      theme_minimal() +
      labs(x = "Final Grade Category", y = "Number of Students")
  })
  
  # Prediction logic
  observeEvent(input$predict_btn, {
    # Retrain model inside the app for immediate prediction
    # In production, you would save the model object, but for this project, a quick fit is fine.
    model <- glm(at_risk ~ x15 + x4, data = data, family = binomial)
    
    new_data <- data.frame(x15 = input$hours, x4 = input$absences)
    prob <- predict(model, new_data, type = "response")
    
    risk_label <- ifelse(prob > 0.5, "HIGH RISK", "LOW RISK")
    output$prediction_text <- renderText({
      paste0("Predicted Probability of Being At Risk: ", round(prob * 100, 1), "%\n",
             "Classification: ", risk_label)
    })
  })
}

shinyApp(ui = ui, server = server)