# Bibliothek
library(tidyverse)
library(rvest)
library(data.table)

# laden der daten
#Drug_data_table <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds")
#Demographic_data_table <- readRDS("Lagerung aufbereitete Daten/Demographic_data_table.rds")
#Therapy_data_table <- readRDS("Lagerung aufbereitete Daten/Therapy_data_table.rds")
#Indication_data_table <- readRDS("Lagerung aufbereitete Daten/Indication_data_table.rds")
#Reaction_data_table <- readRDS("Lagerung aufbereitete Daten/Reaction_data_table.rds")
#Outcome_data_table <- readRDS("Lagerung aufbereitete Daten/Outcome_data_table.rds")
#Report_Sources_data_table <- readRDS("Lagerung aufbereitete Daten/Report_Sources_data_table.rds")

#### vieleicht nur behalten
drug_names_table <- function(){
  drug_t_name <- readRDS("Lagerung aufbereitete Daten/Drug_data_table.rds") %>%
    select(drugname) %>%
    distinct() %>%
    arrange() %>%
    slice(1:50)
  return(drug_t_name)
}

# Funktion für die Medikamentenansicht ----
medicine_data <- function(drug_name, agee, gender) {

  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- Drug_data_table %>% filter(drugname == drug_name) %>% slice(1:100) # für test zwecke
  
  # Sequenzen hinzufügen bzw. Erweiterung der drug_data_filtered
  drug_table_expanded <- Drug_data_table[Drug_data_table$primaryid %in% drug_data_filtered$primaryid, ]
  
  # Verbindung der Drug_data_table und Demographic_data_table über primaryid
  merged_data <- left_join(drug_table_expanded, Demographic_data_table, by = c("primaryid", "caseid", "Year", "Quarter"))
  
  merged_data <- merged_data %>%
    filter(age >= agee[1] & age <= agee[2],
           sex %in% gender)
  
  
  # Entfernen von Duplikaten basierend auf der Spalte "primaryid" in der outcome_table
  outcome_table <- Outcome_data_table
  outcome_table <- outcome_table[!duplicated(outcome_table$primaryid, fromLast = TRUE), ]
  
  # Left Join für Outcome_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, outcome_table, by = c("primaryid", "caseid", "Year", "Quarter"))
  
  # Left Join für Therapy_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, Therapy_data_table, by = c("primaryid", "caseid", "drug_seq" = "dsg_drug_seq", "Year", "Quarter"))
  
  # Left Join für Indication_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, Indication_data_table, by = c("primaryid", "caseid", "drug_seq" = "indi_drug_seq", "Year", "Quarter"))
  
  # Rückgabe der verbundenen Daten
  return(merged_data)
}


# Funktion der Top 10 Reaktionen für ein Medikament ----
top_reactions <- function(drug_name, medicine_dat, Rea_data_table) {
  
  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- medicine_dat %>%
    select(primaryid, caseid, drugname, Year, Quarter)
  
  # Verbindung der Drug_data_table und Reaction_data_table über primaryid
  merged_data <- left_join(drug_data_filtered, Rea_data_table, by = c("primaryid", "caseid", "Year", "Quarter"), multiple = "all") #Reactipns have to be put in to the app, is as r_data_tabe 
  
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
top_indications <- function(drug_name, medicine_dat) {
 
  # Gruppieren nach der Indikationsbezeichnung und Summieren der Vorkommen
  grouped_data <- medicine_dat %>%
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
count_reports_per_quarter <- function(drug_name, medicine_dat) {
  
  # Filtern der drug_data_table nach dem Medikamentennamen und Auswahl der relevanten Spalten
  filtered_data <- medicine_dat %>%
    select(primaryid, caseid, drugname, Year, Quarter)
  
  # Gruppieren nach Jahr und Quartal und Zählen der Meldungen
  counts <- filtered_data[, .(count = .N), by = .(Year, Quarter)]
  
  # Rückgabe der Ergebnisse
  return(counts)
}


# Funktion zur Gesamtanzahl der Meldungen pro Sequenz ---- # fix es ssind die seqenzen nicht im ganzen angeschaut :/
count_reports_per_sequence <- function(drug_name, medicine_dat) {
  
  # Filtern der drug_data_table nach dem Medikamentennamen
  filtered_data <- medicine_dat %>%
    select(primaryid,caseid, drug_seq, drugname, Year, Quarter)
  
  # Gruppieren nach Sequenz und Zählen der Meldungen
  counts <- filtered_data %>% 
    group_by(primaryid) %>% 
    summarise(count = n()) %>% 
    ungroup()
  
  # Rückgabe der Ergebnisse
  return(counts)
}



# Aufruf ----
#data <- medicine_data("XELJANZ", c(0, 120), c("F", "M"))
#top_10_indications <- top_indications("XELJANZ", data)
#top_10_reaction <- top_reactions("XELJANZ", data, Reaction_data_table)
#result <- count_reports_per_quarter("XELJANZ", data)
#result <- count_reports_per_sequence("XELJANZ", data)
