# Bibliothek
library(tidyverse)
library(rvest)
library(data.table)


# Funktion zum Laden aller Tabellen ----
load_tables <- function() {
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
  
  # Rückgabe der geladenen Tabellen
  return(loaded_tables)
}


# Funktion für die Medikamentenansicht ----
medicine_data <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- loaded_tables$Drug_data_table %>% filter(drugname == drug_name)
  
  # Sequenzen hinzufügen bzw. Erweiterung der drug_data_filtered
  drug_table_expanded <- loaded_tables$Drug_data_table[loaded_tables$Drug_data_table$primaryid %in% drug_data_filtered$primaryid, ]
  
  # Verbindung der Drug_data_table und Demographic_data_table über primaryid
  merged_data <- left_join(drug_table_expanded, loaded_tables$Demographic_data_table, by = c("primaryid", "caseid", "Year", "Quarter"))
  
  # Entfernen von Duplikaten basierend auf der Spalte "primaryid" in der outcome_table
  outcome_table <- loaded_tables$Outcome_data_table
  outcome_table <- outcome_table[!duplicated(outcome_table$primaryid, fromLast = TRUE), ]
  
  # Left Join für Outcome_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, outcome_table, by = c("primaryid", "caseid", "Year", "Quarter"))
  
  # Left Join für Therapy_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, loaded_tables$Therapy_data_table, by = c("primaryid", "caseid", "drug_seq" = "dsg_drug_seq", "Year", "Quarter"))
  
  # Left Join für Indication_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, loaded_tables$Indication_data_table, by = c("primaryid", "caseid", "drug_seq" = "indi_drug_seq", "Year", "Quarter"))
  
  # Rückgabe der verbundenen Daten
  return(merged_data)
}


# Funktion der Top 10 Reaktionen für ein Medikament ----
top_reactions <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, drugname, Year, Quarter)
  
  # Verbindung der Drug_data_table und Reaction_data_table über primaryid
  merged_data <- left_join(drug_data_filtered, loaded_tables$Reaction_data_table, by = c("primaryid", "caseid", "Year", "Quarter"), multiple = "all")
  
  # Leere Werte in der Spalte "drug_rec_act" mit NA-Werten ersetzen
  merged_data$drug_rec_act[merged_data$drug_rec_act == ""] <- NA
  
  # Gruppieren nach der Reaktionsbezeichnung und Summieren der Vorkommen
  grouped_data <- merged_data %>% 
    filter(!is.na(drug_rec_act)) %>%  # Ignorieren von NA-Werten
    group_by(drug_rec_act) %>% 
    summarize(count = n()) %>% 
    ungroup()
  
  # Sortieren nach der Anzahl der Vorkommen absteigend und Auswahl der Top 10
  top_10_reactions <- grouped_data %>% 
    arrange(desc(count)) %>% 
    top_n(10)
  
  # Rückgabe der Top 10 Reaktionen
  return(top_10_reactions)
}


# Funktion der Top 10 Indikationen für ein Medikament ----
top_indications <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der Therapy_data_table nach dem Medikamentennamen
  drug_data_filtered <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, drug_seq, Year, Quarter)
  
  # Verbindung der Therapy_data_table und Indication_data_table über primaryid, caseid, Year, Quarter und drug_seq
  merged_data <- left_join(drug_data_filtered, loaded_tables$Indication_data_table, 
                           by = c("primaryid", "caseid", "drug_seq" = "indi_drug_seq", "Year", "Quarter"), multiple = "all")
  
  # Gruppieren nach der Indikationsbezeichnung und Summieren der Vorkommen
  grouped_data <- merged_data %>%
    filter(!is.na(indi_pt)) %>%  # Ignorieren von NA-Werten
    group_by(indi_pt) %>% 
    summarize(count = n()) %>% 
    ungroup()
  
  # Sortieren nach der Anzahl der Vorkommen absteigend und Auswahl der Top 10
  top_10_indications <- grouped_data %>% 
    arrange(desc(count)) %>% 
    top_n(10)
  
  # Rückgabe der Top 10 Indikationen
  return(top_10_indications)
}

# Funktion zur Anzahl der Meldungen pro Quartal für ein Medikament ----
count_reports_per_quarter <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der drug_data_table nach dem Medikamentennamen und Auswahl der relevanten Spalten
  filtered_data <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, drugname, Year, Quarter)
  
  # Gruppieren nach Jahr und Quartal und Zählen der Meldungen
  counts <- filtered_data[, .(count = .N), by = .(Year, Quarter)]
  
  # Rückgabe der Ergebnisse
  return(counts)
}


# Funktion zur Gesamtanzahl der Meldungen pro Sequenz ----
count_reports_per_sequence <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der drug_data_table nach dem Medikamentennamen
  filtered_data <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid,caseid, drug_seq, drugname, Year, Quarter)
  
  # Sequenzen hinzufügen bzw. Erweiterung der filtered_data
  drug_table_expanded <- loaded_tables$Drug_data_table %>% 
    filter(primaryid %in% filtered_data$primaryid) %>% 
    select(primaryid,caseid, drug_seq, drugname, Year, Quarter)
  
  filtered_data <- left_join(filtered_data, drug_table_expanded, by = "primaryid", multiple = "all")
  
  # Gruppieren nach Sequenz und Zählen der Meldungen
  counts <- filtered_data %>% 
    group_by(primaryid) %>% 
    summarise(count = n()) %>% 
    ungroup()
  
  # Rückgabe der Ergebnisse
  return(counts)
}



# Aufruf ----
data <- medicine_data("XELJANZ")
top_10_reaction <- top_reactions("XELJANZ")
top_10_indications <- top_indications("XELJANZ")
result <- count_reports_per_quarter("XELJANZ")
result <- count_reports_per_sequence("XELJANZ")