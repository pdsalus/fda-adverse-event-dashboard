if (!require("shiny")) {
  install.packages("shiny")
  library("shiny")
}

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}


setwd("/Users/piotr/Documents/GitHub/PM3")

# laden der daten
Drug_data_table <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds")
Demographic_data_table <- readRDS("Lagerung aufbereitete Daten/Demographic_data_table.rds")
Therapy_data_table <- readRDS("Lagerung aufbereitete Daten/Therapy_data_table.rds")
Indication_data_table <- readRDS("Lagerung aufbereitete Daten/Indication_data_table.rds")
Reaction_data_table <- readRDS("Lagerung aufbereitete Daten/Reaction_data_table.rds")
Outcome_data_table <- readRDS("Lagerung aufbereitete Daten/Outcome_data_table.rds")
Report_Sources_data_table <- readRDS("Lagerung aufbereitete Daten/Report_Sources_data_table.rds")


# Define UI
ui <- fluidPage(
  titlePanel("Drug Reaction Overview"),
  sidebarLayout(
    sidebarPanel(
      selectInput("drug", "Select Drug:",
                  choices = unique(Drug_data_table$drugname),
                  selected = NULL),
      sliderInput("age", "Age Range:",
                  min = 0, max = 100, value = c(0, 120)),
      checkboxGroupInput("gender", "Gender:",
                         choices = c("Male", "Female", "Other"),
                         selected = c("M", "F", "UNK"))
    ),
    mainPanel(
      tableOutput("top_pt_table"),
      tableOutput("drug_seq_table")
    )
  )
)

# Define server
server <- function(input, output) {
  source("Programmiercode/Funktionen.R")
  data_med_filterd <- medicine_data(input$drug, input$age, input$gender)
  
  # Table for top 10 "pt" values
  output$top_pt_table <- renderTable({
    top_indications(input$drug, data_med_filterd)
  })
  
  # Table for different drug sequences
  output$drug_seq_table <- renderTable({
    count_reports_per_quarter(input$drug, data_med_filterd)
  })
  
  output$t_per_seqence <- renderTable({
    count_reports_per_sequence(input$drug, data_med_filterd)
  })
}

# Run the app
shinyApp(ui, server)
