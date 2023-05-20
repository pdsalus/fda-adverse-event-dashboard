if (!require("shiny")) {
  install.packages("shiny")
  library("shiny")
}

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}


setwd("/Users/piotr/Documents/GitHub/PM3")
source("Programmiercode/functions.R")

# Define UI
ui <- fluidPage(
  titlePanel("Drug Reaction Overview"),
  sidebarLayout(
    sidebarPanel(
      selectInput("drug", "Select Drug:",
                  choices = unique(drug_t_name$drugname),
                  selected = NULL),
      selectInput("sequence", "Select Drug Sequences:",
                  choices = unique(drug_t_seq$drug_seq),
                  multiple = TRUE,
                  selected = NULL),
      sliderInput("age", "Age Range:",
                  min = 0, max = 100, value = c(0, 100)),
      checkboxGroupInput("gender", "Gender:",
                         choices = c("Male", "Female", "Other"),
                         selected = c("Male", "Female", "Other"))
    ),
    mainPanel(
      tableOutput("top_pt_table"),
      tableOutput("drug_seq_table")
    )
  )
)

# Define server
server <- function(input, output) {
  data_med <- medicine_data(input$drug)
  
  # Table for top 10 "pt" values
  output$top_pt_table <- renderTable({
    data_med() %>%
      count(pt, sort = TRUE) %>%
      head(10)
  })
  
  # Table for different drug sequences
  output$drug_seq_table <- renderTable({
    data_med() %>%
      distinct(drug_seq)
  })
}

# Run the app
shinyApp(ui, server)
