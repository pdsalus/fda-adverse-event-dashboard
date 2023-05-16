library(data.table)
library(stringr)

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

save_data <- function(data, filename) {
  saveRDS(data, file = filename)
}

# Pfad zu den Dateien angeben
path <- "C:/Users/Colly/Downloads/faers_data/ASCII"

# Speicherpfad angeben
save_path <- "C:/Users/Colly/OneDrive - ZHAW/Documents/GitHub/PM3/Lagerung aufbereitete Daten/"

# Jahre angeben
years <- 21:23

# Daten für verschiedene Entitäten einlesen
Drug_data <- read_entity_data("DRUG", path, years, 9)
Demo_data <- read_entity_data("DEMO", path, years, 9)
Indi_data <- read_entity_data("INDI", path, years, 9)
Reac_data <- read_entity_data("REAC", path, years, 9)
Outc_data <- read_entity_data("OUTC", path, years, 9)
Rpsr_data <- read_entity_data("RPSR", path, years, 9)

# Data.Tables erweitern und zusammenführen
Drug_data_table <- expand_and_fill_columns(Drug_data)
Demo_data_table <- expand_and_fill_columns(Demo_data)
Indi_data_table <- expand_and_fill_columns(Indi_data)
Reac_data_table <- expand_and_fill_columns(Reac_data)
Outc_data_table <- expand_and_fill_columns(Outc_data)
Rpsr_data_table <- expand_and_fill_columns(Rpsr_data)

# Dateinamen für die gespeicherten Data.Tables festlegen
drug_filename <- paste0(save_path, "Drug_data_table.rds")
demo_filename <- paste0(save_path, "Demo_data_table.rds")
indi_filename <- paste0(save_path, "Indi_data_table.rds")
reac_filename <- paste0(save_path, "Reac_data_table.rds")
outc_filename <- paste0(save_path, "Outc_data_table.rds")
rpsr_filename <- paste0(save_path, "Rpsr_data_table.rds")

# Data.Tables speichern
save_data(Drug_data_table, drug_filename)
save_data(Demo_data_table, demo_filename)
save_data(Indi_data_table, indi_filename)
save_data(Reac_data_table, reac_filename)
save_data(Outc_data_table, outc_filename)
save_data(Rpsr_data_table, rpsr_filename)

