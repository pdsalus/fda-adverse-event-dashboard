# Bibliothek
library(tidyverse)
library(rvest)
library(data.table)
library(ggplot2)

# Funktion zum Laden aller Tabellen ----
load_tables <- function() {
  # Pfade zu den RDS-Dateien
  file_paths <- c(
    "Demographic_data_table.rds",
    "Drug_data_table.rds"
    #"Therapy_data_table.rds",
    #"Indication_data_table.rds",
    #"Reaction_data_table.rds",
    #"Outcome_data_table.rds"
    #"Report_Sources_data_table.rds"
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


# Funktion zur Erstellung des Therapielängen-Histogramms pro Medikament ----
plot_therapy_duration <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der Drug_data_table nach dem Medikamentennamen
  filtered_data <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, drug_seq, drugname, Year, Quarter)
  
  # Verbindung von Drug_data_table und Therapy_data_table über primaryid, caseid, Year und Quarter
  merged_data <- left_join(filtered_data, loaded_tables$Therapy_data_table,
                           by = c("primaryid", "caseid", "Year", "Quarter"), multiple = "all")
  
  # Filtern der relevanten Spalten für Therapielänge
  therapy_duration <- merged_data[
    !is.na(dur) & !is.na(dur_cod),
    .(Dauer = ifelse(dur_cod == "YR", dur * 365,
                     ifelse(dur_cod == "MON", dur * 30,
                            ifelse(dur_cod == "WK", dur * 7,
                                   ifelse(dur_cod == "DAY", dur,
                                          ifelse(dur_cod == "HR", dur / 24,
                                                 ifelse(dur_cod == "MIN", dur / (24 * 60),
                                                        ifelse(dur_cod == "SEC", dur / (24 * 60 * 60), NA))))))))]
  
  # Erstellung des Histogramms
  ggplot(data = therapy_duration, aes(x = Dauer)) +
    geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
    labs(x = "Therapiedauer (Tage)", y = "Anzahl", title = paste("Verteilung der Therapiedauer für", drug_name),
         caption = "Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
         Beobachtungszeitraum: 2020 - 2023 Q1") +
    theme_minimal() +
    theme(plot.title = element_text(size = 16, face = "bold"),
          axis.title = element_text(size = 14),
          axis.text = element_text(size = 12))
}

# Beispielaufruf für das Medikament "XELJANZ"
plot_therapy_duration("XELJANZ")



# Funktion zur Erstellung des Balkendiagramms zur Verteilung des Outcomes pro Medikament ----
plot_outcome_distribution <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der relevanten Spalten aus den Tabellen
  filtered_data <- loaded_tables$Drug_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, drug_seq, drugname, Year, Quarter)
  
  outcome_data <- loaded_tables$Outcome_data_table %>% 
    select(primaryid, caseid, outc_cod) %>% 
    distinct()
  
  therapy_data <- loaded_tables$Therapy_data_table %>% 
    select(primaryid, caseid, end_dt) %>% 
    distinct()
  
  # Verbindung von Drug_data_table, Outcome_data_table und Therapy_data_table über primaryid und caseid
  merged_data <- left_join(filtered_data, outcome_data, by = c("primaryid", "caseid"), multiple = "all")
  merged_data <- left_join(merged_data, therapy_data, by = c("primaryid", "caseid"), multiple = "all")
  
  # Filtern der abgeschlossenen Therapien
  merged_data <- merged_data[!is.na(end_dt)]
  
  # Zählen der Outcomes
  outcome_counts <- merged_data %>% 
    count(outc_cod) %>% 
    rename(Outcome = outc_cod, Count = n)
  
  # Farbpalette für die Ausgänge definieren
  outcome_colors <- c("darkred", "darkorange", "lightpink", "lightblue", "steelblue","lightgreen", "darkgreen")
  
  # Erstellung des Balkendiagramms mit verschiedenen Farben für die Ausgänge
  ggplot(data = outcome_counts, aes(x = Outcome, y = Count, fill = Outcome)) +
    geom_bar(stat = "identity") +
    scale_fill_manual(values = outcome_colors, name = "Ausgang", labels = c("DE - Tod", "LT - Lebensbedrohlich", "HO - Krankenhausaufenthalt", "DS - Behinderung", "CA - Angeborene Anomalie", "RI - Verhinderung von bleibenden Beeinträchtigungen", "OT - Sonstige schwere Schäden")) +  # Verwendung der definierten Farbpalette und Festlegung der Legendenbeschriftungen
    labs(x = "Ausgang", y = "Anzahl",
         title = paste("Verteilung der Ausgänge für", drug_name),
         caption = "Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
         Beobachtungszeitraum: 2020 - 2023 Q1") +
    theme_minimal() +
    theme(legend.title = element_blank(),
          legend.text = element_text(size = 12),
          legend.position = "bottom")
}

# Beispielaufruf für das Medikament "XELJANZ"
plot_outcome_distribution("XELJANZ")

# Funktion zur Erstellung eines Länderplots für ein bestimmtes Medikament ----
plot_occurrence_countries <- function(drug_name) {
  # Tabellen laden
  loaded_tables <- load_tables()
  
  # Filtern der Demographic_data_table nach dem Medikamentennamen
  filtered_data <- loaded_tables$Demographic_data_table %>% 
    filter(drugname == drug_name) %>% 
    select(primaryid, caseid, occr_country)
  
  # Aufsummieren der Anzahl der Vorkommen pro Land
  country_counts <- filtered_data %>% 
    count(occr_country) %>% 
    rename(Land = occr_country, Anzahl = n)
  
  # Sortieren der Länder nach der Anzahl der Vorkommen
  country_counts <- country_counts[order(country_counts$Anzahl, decreasing = TRUE), ]
  
  # Erstellung des Balkendiagramms
  ggplot(data = country_counts, aes(x = reorder(Land, Anzahl), y = Anzahl)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    labs(x = "Land", y = "Anzahl", 
         title = paste("Länderverteilung für", drug_name),
         caption = "Die Daten stammen von U.S. Department of Health and Human Services Food and Drug Administration 
                    und beinhalten die Jahre 2020 bis 2023 bis zum ersten Quartal.") +
    theme_minimal() +
    theme(plot.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title = element_text(size = 14))
}

# Beispielaufruf für das Medikament "XELJANZ"
plot_occurrence_countries("XELJANZ")


