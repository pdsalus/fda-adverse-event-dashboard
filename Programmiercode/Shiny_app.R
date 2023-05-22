#Import all libraries----
if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}

if (!require("rvest")) {
  install.packages("rvest")
  library("rvest")
}

if (!require("data.table")) {
  install.packages("data.table")
  library("data.table")
}

if (!require("shiny")) {
  install.packages("shiny")
  library("shiny")
}

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}

if (!require("ggplot2")) {
  install.packages("ggplot2")
  library("ggplot2")
}

#Set path to the main folder----
# setwd("/Users/piotr/Documents/GitHub/PM3")
setwd("C:/Users/Colly/OneDrive - ZHAW/Documents/GitHub/PM3")

# Load all data in----
Drug_data_table <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds")
Demographic_data_table <- readRDS("Lagerung aufbereitete Daten/Demographic_data_table.rds")
Therapy_data_table <- readRDS("Lagerung aufbereitete Daten/Therapy_data_table.rds")
Indication_data_table <- readRDS("Lagerung aufbereitete Daten/Indication_data_table.rds")
Reaction_data_table <- readRDS("Lagerung aufbereitete Daten/Reaction_data_table.rds")
Outcome_data_table <- readRDS("Lagerung aufbereitete Daten/Outcome_data_table.rds")
Report_Sources_data_table <- readRDS("Lagerung aufbereitete Daten/Report_Sources_data_table.rds")

# Import the data frame funkion for the filter----
source("Programmiercode/Funktionen.R")
drunam_filter <-drug_names_table()

# Define UI----
ui <- fluidPage(
  titlePanel("Überblick zu den Arzneimittel"),
  sidebarLayout(
    sidebarPanel(
      selectInput("drug", "Auswahl des Arneimittel:",
                  choices = c("", unique(drunam_filter$drugname)),
                  selected = NULL),
      sliderInput("age", "Altersspanne:",
                  min = 0, max = 120, value = c(0, 120)),
      checkboxGroupInput("gender", "Geschlecht:",
                         choices = c("Männlich", "Weiblich", "Unbekannt"),
                         selected = c("M", "F", "UNK")),
      actionButton("showButton", "Visualisierungen starten")
    ),
    mainPanel(
      h4("Top 10 Reaktionen"),
      tableOutput("top_reactions"),
      h4("Top 10 Indikationen"),
      tableOutput("top_indications"),
      h4("Anzahl der Meldungen pro Quartal"),
      tableOutput("count_reports_quarter"),
      h4("Anzahl der Meldungen pro Sequenz"),
      tableOutput("count_reports_sequence"),
      h4("Verteilungsveranschaulichung der Therapiedauer"),
      plotOutput("therapy_dur"),
      h4("Visualisuerung der Ergebnisverteilung"),
      plotOutput("plot_out_dist"),
      h4("Grafische Darstellung der Laenderverteilung"),
      plotOutput("plot_occ_count"),
      h4("Altersspezifische Verteilung der haeufigsten Ereignisse"),
      plotOutput("plot_age_out")
    )
  )
)

#elimineir die input$drug weil zu viele male drinnen

# Define server----
server <- function(input, output) {
  observeEvent(input$showButton, {
    source("Programmiercode/Funktionen.R")
    data_med_filterd <- medicine_data(input$drug, input$age, input$gender)
  
    # Table for top_reactions
    output$top_reactions <- renderTable({
      top_reactions(data_med_filterd, Reaction_data_table)
    })
  
    # Table for top_indications
    output$top_indications <- renderTable({
      top_indications(data_med_filterd)
    })
    
    # Table count_reports_quarter
    output$count_reports_quarter <- renderTable({
      count_reports_per_quarter(data_med_filterd)
    })
    
    # Table count_reports_sequence
    output$count_reports_sequence <- renderTable({
      count_reports_per_sequence(data_med_filterd)
    })
    
    # Plot therapy_dur
    output$therapy_dur <- renderPlot({
      plot_therapy_duration(input$drug, data_med_filterd, Therapy_data_table)
    })
    
    # Plot plot_out_dist
    output$plot_out_dist <- renderPlot({
      plot_outcome_distribution(input$drug, data_med_filterd, Therapy_data_table, Outcome_data_table)
    })
    
    # Plot plot_occurrence_countries
    output$plot_occ_count <- renderPlot({
      plot_occurrence_countries(input$drug, data_med_filterd)
    })
    
    # Plot plot_age_outcome
    output$plot_age_out <- renderPlot({
      plot_age_outcome(input$drug, data_med_filterd, Outcome_data_table)
    })
    
  })
}
# Run the app----
shinyApp(ui, server)
