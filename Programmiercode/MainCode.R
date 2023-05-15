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

# Pfad zu den Dateien angeben
path <- "C:/Users/Colly/Downloads/faers_data/ASCII"

# Jahre angeben
years <- 21:23

# Daten für verschiedene Entitäten einlesen
Drug_data <- read_entity_data("DRUG", path, years, 9)
Demo_data <- read_entity_data("DEMO", path, years, 9)
Indi_data <- read_entity_data("INDI", path, years, 9)
Reac_data <- read_entity_data("REAC", path, years, 9)
Outc_data <- read_entity_data("OUTC", path, years, 9)
Rpsr_data <- read_entity_data("RPSR", path, years, 9)


