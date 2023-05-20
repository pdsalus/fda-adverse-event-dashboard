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

data <- medicine_data("XELJANZ")
