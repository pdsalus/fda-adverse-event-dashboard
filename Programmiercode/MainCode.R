### Einlesen der Bibliotken ----

# Installation der Bibliotheken, falls erforderlich
# install.packages("")
# install.packages("")
# install.packages("stringr")

library(data.table)
library(stringr)
library(dplyr)

### Funktion zum Einlesen der Enitäts-Daten ----

# Funktion zum Einlesen der Daten für eine bestimmte Entität
read_entity_data <- function(entity, path, years, num_files) {
  
  # Dateien für angegebene Jahre und Quartale finden
  files <- list.files(path, pattern = paste0(entity, "\\d{2}Q[1234]\\.txt$"), full.names = TRUE)
  target_files <- files[grepl(paste(years, collapse = "|"), files)]
  
  # Liste zur Speicherung der Daten initialisieren
  data_list <- list()
  
  # Schleife zum Einlesen der Dateien
  counter <- 0
  for (file in target_files) {
    # Jahr und Quartal extrahieren
    year_quarter <- str_extract(file, "\\d{2}Q[1234]")
    
    # Datei einlesen
    data <- fread(file, sep = "$")
    
    # Jahr und Quartal als Spalten hinzufügen
    data[, Year := substr(year_quarter, 1, 2)]
    data[, Quarter := substr(year_quarter, 3, 4)]
    
    # Daten zur Liste hinzufügen
    data_list <- c(data_list, list(data))
    
    # Zähler erhöhen
    counter <- counter + 1
    
    # Stop-Bedingung: Nach dem angegebenen Element abbrechen
    if (counter >= num_files) {
      break
    }
  }
  
  return(data_list)
}


### Funktion für die Zusammenführung Quartale in ein Data Table ----

expand_and_fill_columns <- function(data) {
  # Alle eindeutigen Spaltennamen aus den Data.Tables extrahieren
  all_columns <- unique(unlist(lapply(data, names)))
  
  # Data.Tables erweitern und fehlende Werte mit NA befüllen
  for (i in seq_along(data)) {
    missing_columns <- setdiff(all_columns, names(data[[i]]))
    for (col in missing_columns) {
      data[[i]][, (col) := NA]
    }
    
    # Zeichenstring "NA" in NA-Werte umwandeln
    data[[i]][data[[i]] == "NA"] <- NA
  }
  
  # Data.Tables zusammenführen
  merged_data <- rbindlist(data)
  return(merged_data)
}


### Funktion für die Abspeicherung ----

#save_data <- function(data, filename) {
#  saveRDS(data, file = filename)
#}
# Speicherpfad angeben
#save_path <- "C:/Users/Colly/OneDrive - ZHAW/Documents/GitHub/PM3/Lagerung aufbereitete Daten/"


#### Pfad zur Abholung der txt-File ----

# Pfad zu den Dateien angeben
path <- "C:/Users/Colly/Downloads/faers_data/ASCII"


#### Auswahl der Jahre ----

# Jahre angeben
years <- 21:23


#### Ausführung der Funktion read_enitity_data ----

# Daten für verschiedene Entitäten einlesen
#Drug_data <- read_entity_data("DRUG", path, years, 9)
#Demo_data <- read_entity_data("DEMO", path, years, 9)
#Indi_data <- read_entity_data("INDI", path, years, 9)
#Reac_data <- read_entity_data("REAC", path, years, 9)
#Outc_data <- read_entity_data("OUTC", path, years, 9)
#Rpsr_data <- read_entity_data("RPSR", path, years, 9)
#Ther_data <- read_entity_data("THER", path, years, 9)


#### Ausführung der Funktion expand_and_fill_columns ----

# Data.Tables erweitern und zusammenführen
#Drug_data_table <- expand_and_fill_columns(Drug_data)
#Demo_data_table <- expand_and_fill_columns(Demo_data)
#Indi_data_table <- expand_and_fill_columns(Indi_data)
#Reac_data_table <- expand_and_fill_columns(Reac_data)
#Outc_data_table <- expand_and_fill_columns(Outc_data)
#Rpsr_data_table <- expand_and_fill_columns(Rpsr_data)
#Ther_data_table <- expand_and_fill_columns(Ther_data)


#### Ausführung der Funktion save_data ----

# Dateinamen für die gespeicherten Data.Tables festlegen
#drug_filename <- paste0(save_path, "Drug_data_table.rds")
#demo_filename <- paste0(save_path, "Demo_data_table.rds")
#indi_filename <- paste0(save_path, "Indi_data_table.rds")
#reac_filename <- paste0(save_path, "Reac_data_table.rds")
#outc_filename <- paste0(save_path, "Outc_data_table.rds")
#rpsr_filename <- paste0(save_path, "Rpsr_data_table.rds")

# Data.Tables speichern
#save_data(Drug_data_table, drug_filename)
#save_data(Demo_data_table, demo_filename)
#save_data(Indi_data_table, indi_filename)
#save_data(Reac_data_table, reac_filename)
#save_data(Outc_data_table, outc_filename)
#save_data(Rpsr_data_table, rpsr_filename)


#### Abspeicherung der Data Table ----

# Data.Tables speichern
#setwd("C:/Users/Colly/OneDrive - ZHAW/Documents/GitHub/PM3/Lagerung aufbereitete Daten/")
#saveRDS(Demo_data_table, "Demographic_data_table.rds")
#saveRDS(Drug_data_table, "Drug_data_table.rds")
#saveRDS(Ther_data_table, "Therapy_data_table.rds")
#saveRDS(Indi_data_table, "Indication_data_table.rds")
#saveRDS(Reac_data_table, "Reaction_data_table.rds")
#saveRDS(Outc_data_table, "Outcome_data_table.rds")
#saveRDS(Rpsr_data_table, "Report_Sources_data_table.rds")

### Funktion für eine Medikamentenansicht ----

medicine_data <- function(drug_name) {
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
  drug_data_filtered <- loaded_tables$Drug_data_table %>% filter(drugname == drug_name)
  
  # Verbindung der Drug_data_table und Demographic_data_table über primaryid
  merged_data <- left_join(drug_data_filtered, loaded_tables$Demographic_data_table, by = c("primaryid", "caseid", "Year", "Quarter"))
  
  # Entfernen von Duplikaten basierend auf der Spalte "primaryid" in der outcome_table
  outcome_table <- loaded_tables$Outcome_data_table
  outcome_table <- outcome_table[!duplicated(outcome_table$primaryid, fromLast = TRUE), ]
  
  # Left Join für Outcome_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, outcome_table, by = c("primaryid", "caseid", "Year", "Quarter"), all.x = TRUE)
  
  # Left Join für Therapy_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, loaded_tables$Therapy_data_table, by = c("primaryid", "drug_seq" = "dsg_drug_seq"))
  
  # Left Join für Indication_data_table durchführen und Spalten angeben
  merged_data <- left_join(merged_data, loaded_tables$Indication_data_table, by = c("primaryid", "drug_seq" = "indi_drug_seq"), all.x = TRUE)
  
  # Rückgabe der verbundenen Daten
  return(merged_data)
}

data <- medicine_data("XELJANZ")


