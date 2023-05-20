if (!require("shiny")) {
  install.packages("shiny")
  library("shiny")
}

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}


setwd("/Users/piotr/Documents/GitHub/PM3")
#source("Programmiercode/MainCode.R")
#data_med <- medicine_data() %>% slice(1:10000)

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
  # Filter data based on user input
  filtered_data <- reactive({
    data_med[data_med$drugname == input$drug, ]
  })
  
  # Table for top 10 "pt" values
  output$top_pt_table <- renderTable({
    filtered_data() %>%
      count(pt, sort = TRUE) %>%
      head(10)
  })
  
  # Table for different drug sequences
  output$drug_seq_table <- renderTable({
    filtered_data() %>%
      distinct(drug_seq)
  })
}

# Run the app
shinyApp(ui, server)










######### secundere codes 

if (!require("tidyverse")) {
  install.packages("tidyverse")
  library("tidyverse")
}


setwd("/Users/piotr/Documents/GitHub/PM3")

#full_drug <- readRDS("Drug_data_table.rds")
drug_names_table <- function(){
  drug_t_name <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds") %>%
    select(drugname) %>%
    distinct() %>%
    arrange() %>%
    slice(1:500)
}


drug_t_seq <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds") %>%
  select(drug_seq) %>%
  distinct() %>%
  arrange() %>%
  slice(1:500)


medicine_data <- function() {
  # Pfade zu den RDS-Dateien
  file_paths <- c(
    "Demographic_data_table.rds",
    "Drug_data_table.rds",
    "Therapy_data_table.rds",
    "Indication_data_table.rds",
    "Reaction_data_table.rds",
    "Outcome_data_table.rds",
    "Report_Sources_data_table.rds"
  )
  
  # Liste zur Speicherung der geladenen Tabellen initialisieren
  loaded_tables <- list()
  
  # RDS-Dateien laden
  for (path in file_paths) {
    table_name <- str_remove(path, "\\.rds$")
    file_path <- file.path("Lagerung aufbereitete Daten", path)
    table <- readRDS(file_path)
    loaded_tables[[table_name]] <- table
  }
  
  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- loaded_tables$Drug_data_table %>% slice(1:50)
  
  # Verbindung der Drug_data_table und Demographic_data_table über primaryid
  merged_data <- left_join(drug_data_filtered, loaded_tables$Demographic_data_table, by = "primaryid")
  
  # Weitere Left Joins durchführen
  merged_data <- left_join(merged_data, loaded_tables$Reaction_data_table, by = "primaryid")
  merged_data <- left_join(merged_data, loaded_tables$Report_Sources_data_table, by = "primaryid")
  merged_data <- left_join(merged_data, loaded_tables$Outcome_data_table, by = "primaryid")
  
  # Rückgabe der verbundenen Daten
  return(merged_data)
}


data <- medicine_data()