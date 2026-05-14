
# R packages
library(shiny)
library(tidyverse)
theme_set(theme_minimal())

# data preps
df <- read_csv("anxiety_depression_data.csv")

df <- df %>%
  mutate(
    Gender = as.factor(Gender),
    Education_Level = as.factor(Education_Level),
    Employment_Status = as.factor(Employment_Status),
    Family_History_Mental_Illness = as.factor(Family_History_Mental_Illness),
    Chronic_Illnesses = as.factor(Chronic_Illnesses),
    Medication_Use = as.factor(Medication_Use),
    Therapy = as.factor(Therapy),
    Meditation = as.factor(Meditation),
    Substance_Use = as.factor(Substance_Use)
  ) 

df <- df %>%
  mutate(
    Age_Group = case_when(
      Age < 18 ~ "Under 18",
      Age >= 18 & Age <= 24 ~ "18–24",
      Age >= 25 & Age <= 34 ~ "25–34",
      Age >= 35 & Age <= 44 ~ "35–44",
      Age >= 45 & Age <= 54 ~ "45–54",
      Age >= 55 ~ "55+"
    )
  ) 

df_long <- df %>%
  pivot_longer(
    cols = c(Anxiety_Score, Depression_Score, Stress_Level),
    names_to = "Outcome",
    values_to = "Score"
  )

# ui
ui <- fluidPage(
  
  titlePanel("Mental Health Score Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      
      selectInput(
        "age",
        "Select Age Group:",
        choices = unique(df$Age_Group)
      ),
      
      selectInput(
        "outcome",
        "Select Outcome:",
        choices = unique(df_long$Outcome)
      )
      
    ),
    
    mainPanel(
      plotOutput("plot")
    )
  )
)

# SERVER
server <- function(input, output, session) {
  
  output$plot <- renderPlot({
    
    filtered_data <- df_long %>%
      filter(
        Age_Group == input$age,
        Outcome == input$outcome
      )
    
    ggplot(filtered_data, aes(x = Score)) +
      geom_histogram(bins = 10) +
      labs(
        title = paste(input$outcome, "for Age Group", input$age),
        x = "Score",
        y = "Count"
      )
  })
}

# RUN APP
shinyApp(ui, server)
