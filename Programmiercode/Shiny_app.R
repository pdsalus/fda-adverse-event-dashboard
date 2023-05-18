install.packages("shiny")

library(shiny)

source("functions.R")

# Define the UI
ui <- fluidPage(
  titlePanel("Filter App"),
  sidebarLayout(
    sidebarPanel(
      selectizeInput(
        inputId = "filter",
        label = "Select a value:",
        choices = unique(df$column_name),
        multiple = TRUE
      )
    ),
    mainPanel(
      # Output elements or plots
    )
  )
)

# Define the server logic
server <- function(input, output) {
  # Other server logic...
  
  # Use the filtered values for further operations
  filteredData <- reactive({
    df[df$column_name %in% input$filter, ]
  })
  
  # Display the filtered data or perform other operations
  output$filteredOutput <- renderTable({
    filteredData()
  })
}

# Run the app
shinyApp(ui = ui, server = server)
