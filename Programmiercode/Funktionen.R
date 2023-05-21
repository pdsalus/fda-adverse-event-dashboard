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
    #slice(1:50)
  return(drug_t_name)
}

# Funktion für die Medikamentenansicht ----
medicine_data <- function(drug_name, agee, gender) {

  # Filtern der Drug_data_table nach dem Medikamentennamen
  drug_data_filtered <- Drug_data_table %>% filter(drugname == drug_name) %>% slice(1:100000) # für test zwecke
  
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


####---- Funktionen teil 2
# Funktion zur Erstellung des Therapielängen-Histogramms pro Medikament ----
plot_therapy_duration <- function(drug_name, medicine_dat, ther_data_table) {
  
  ther_data_table <- rename(ther_data_table, duration = dur)
  ther_data_table <- rename(ther_data_table, duration_code = dur_cod)
  # Verbindung von Drug_data_table und Therapy_data_table über primaryid, caseid, Year und Quarter
  merged_data <- left_join(medicine_dat, ther_data_table,
                           by = c("primaryid", "caseid", "Year", "Quarter"), multiple = "all")
  
  # Filtern der relevanten Spalten für Therapielänge
  therapy_duration <- merged_data[
    !is.na(duration) & !is.na(duration_code),
    .(Dauer = ifelse(duration_code == "YR", duration * 365,
                     ifelse(duration_code == "MON", duration * 30,
                            ifelse(duration_code == "WK", duration * 7,
                                   ifelse(duration_code == "DAY", duration,
                                          ifelse(duration_code == "HR", duration / 24,
                                                 ifelse(duration_code == "MIN", duration / (24 * 60),
                                                        ifelse(duration_code == "SEC", duration / (24 * 60 * 60), NA))))))))]
  
  # Erstellung des Histogramms
  ggplot(data = therapy_duration, aes(x = Dauer)) +
    geom_histogram(binwidth = 1, fill = "steelblue", color = "black") +
    scale_y_log10() +
    labs(x = "Therapiedauer (Tage)", y = "Anzahl", title = paste("Verteilung der Therapiedauer für", drug_name),
         caption = "Verwendung: Logarithmische Skala auf der y-Achse 
         Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
         Beobachtungszeitraum: 2021 Q1 - 2023 Q1") +
    theme_minimal() +
    theme(plot.title = element_text(size = 16, face = "bold"),
          axis.title = element_text(size = 14),
          axis.text = element_text(size = 12))
}

# Beispielaufruf für das Medikament "XELJANZ"
#plot_therapy_duration("XELJANZ")

# Funktion zur Erstellung des Balkendiagramms zur Verteilung des Outcomes pro Medikament ----
plot_outcome_distribution <- function(drug_name, medicine_dat, ther_data_table, Out_data_table) {
  
  outcome_data <- Out_data_table %>% 
    select(primaryid, caseid, outc_cod) %>% 
    distinct() %>%
    rename(Outcome = outc_cod)
  
  therapy_data <- ther_data_table %>%
    select(primaryid, caseid, end_dt) %>%
    distinct() %>%
    rename(end_date_time = end_dt)
  
  # Verbindung von Drug_data_table, Outcome_data_table und Therapy_data_table über primaryid und caseid
  merged_data <- left_join(medicine_dat, outcome_data, by = c("primaryid", "caseid"), multiple = "all")
  merged_data <- left_join(merged_data, therapy_data, by = c("primaryid", "caseid"), multiple = "all")
  
  # Filtern der abgeschlossenen Therapien
  merged_data <- merged_data[!is.na(end_date_time)]
  
  # Zählen der Outcomes
  outcome_counts <- merged_data %>% 
    count(Outcome) %>% 
    rename(Count = n)
  
  # Farbpalette für die Ausgänge definieren
  outcome_colors <- c("darkred", "darkorange", "lightpink", "lightblue", "steelblue","lightgreen", "darkgreen")
  
  # Erstellung des Balkendiagramms mit verschiedenen Farben für die Ausgänge
  ggplot(data = outcome_counts, aes(x = Outcome, y = Count, fill = Outcome)) +
    geom_bar(stat = "identity") +
    scale_fill_manual(values = outcome_colors, name = "Ausgang", labels = c("CA - Angeborene Anomalie", "DE - Tod", "DS - Behinderung", "HO - Krankenhausaufenthalt", "LT - Lebensbedrohlich",  "OT - Sonstige schwere Schäden", "RI - Verhinderung von bleibenden Beeinträchtigungen")) +  # Verwendung der definierten Farbpalette und Festlegung der Legendenbeschriftungen
    labs(x = "Ausgang", y = "Anzahl",
         title = paste("Verteilung der Ausgänge für", drug_name),
         caption = "Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
         Beobachtungszeitraum: 2021 Q1 - 2023 Q1") +
    theme_minimal() +
    theme(legend.title = element_blank(),
          legend.text = element_text(size = 12),
          legend.position = "bottom")
}

# Beispielaufruf für das Medikament "XELJANZ"
#plot_outcome_distribution("XELJANZ")

# Funktion zur Erstellung eines Länderplots für ein bestimmtes Medikament ----
plot_occurrence_countries <- function(drug_name, medicine_dat) {

  # Filtern der Drug_data_table nach dem Medikamentennamen
  filtered_data <- medicine_dat %>% 
    mutate(occr_country = ifelse(occr_country == "", NA, occr_country)) %>%
    select(occr_country)
  
  # Aufsummieren der Anzahl der Vorkommen pro Land
  country_counts <- filtered_data %>% 
    count(occr_country) %>% 
    rename(Land = occr_country, Anzahl = n) %>%
    na.omit() # Entfernen von NA-Werten
  
  # Sortieren der Länder nach der Anzahl der Vorkommen
  country_counts <- country_counts[order(country_counts$Anzahl, decreasing = TRUE), ]
  
  # Erstellung des Balkendiagramms mit logarithmischer Skala
  ggplot(data = country_counts, aes(x = reorder(Land, Anzahl), y = Anzahl)) +
    geom_bar(stat = "identity", fill = rainbow(nrow(country_counts))) +
    scale_y_log10() +
    labs(x = "Land", y = "Anzahl", 
         title = paste("Länderverteilung für", drug_name),
         caption = "Verwendung: Logarithmische Skala auf der y-Achse 
         Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
         Beobachtungszeitraum: 2021 Q1 - 2023 Q1") +
    theme_minimal() +
    theme(plot.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title = element_text(size = 14))
}

# Beispielaufruf für das Medikament "XELJANZ"
#plot_occurrence_countries("XELJANZ")

# Funktion zur Erstellung eines Alters-Outcome-Plots für ein bestimmtes Medikament ----
plot_age_outcome <- function(drug_name, medicine_dat, Out_data_table) {
  
  # Filtern der relevanten Spalten aus den Tabellen
  outcome_data <- Out_data_table %>% 
    select(primaryid, caseid, outc_cod) %>%
    rename(Outcome = outc_cod)
  
  # Verbindung von Demographic_data_table, Outcome_data_table und Drug_data_table über primaryid und caseid
  merged_data <- left_join(medicine_dat, outcome_data, by = c("primaryid", "caseid"), multiple = "all")
  
  # Gruppieren der Daten nach Alter und Outcome und Zählen der Vorkommen
  age_outcome_counts <- merged_data %>% 
    group_by(age, Outcome) %>% 
    summarise(count = n()) %>% 
    ungroup() %>%
    group_by(age) %>%
    slice_max(count)
  
  # Erstellung des Alters-Outcome-Plots
  ggplot(data = age_outcome_counts, aes(x = age, y = count, fill = Outcome)) +
    geom_bar(stat = "identity", position = "dodge") +
    labs(x = "Alter", y = "Anzahl", 
         title = paste("Häufigstes Outcome pro Alter für", drug_name),
         caption = "Datenquelle: U.S. Department of Health and Human Services, Food and Drug Administration (FDA)
                    Beobachtungszeitraum: 2021 Q1 - 2023 Q1") +
    theme_minimal() +
    theme(plot.title = element_text(size = 16, face = "bold"),
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title = element_text(size = 14)) +
    scale_fill_manual(values = c("darkred", "darkorange", "lightpink", "lightblue", "steelblue", "lightgreen", "darkgreen"),
                      labels = c("DE - Tod", "LT - Lebensbedrohlich", "HO - Krankenhausaufenthalt",
                                 "DS - Behinderung", "CA - Angeborene Anomalie",
                                 "RI - Verhinderung von bleibenden Beeinträchtigungen",
                                 "OT - Sonstige schwere Schäden"),
                      name = "Ausgang") +
    coord_cartesian(xlim = c(0, 100), ylim = c(0, 2000))
}

# Beispielaufruf für das Medikament "XELJANZ"
#plot_age_outcome("XELJANZ")