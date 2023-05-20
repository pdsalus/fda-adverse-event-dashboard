if (!require("shiny")) {
  install.packages("shiny")
  library("shiny")
}

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}


setwd("/Users/piotr/Documents/GitHub/PM3/Programmiercode")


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
      tableOutput("overview_table")
    )
  )
)

# Define server
server <- function(input, output) {
  source("MainCode.R")
  data_med <- medicine_data(input$drug) %>% slice(1:10000)
  output$overview_table <- renderTable({
    # Filter data based on user input
    filtered_data <- data_med[
      data_med$drugname == input$drug
    ]
    filtered_data
  })
}

# Run the app
shinyApp(ui, server)


