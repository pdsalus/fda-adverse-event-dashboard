#### Bibliotheken ----

if (!require("rstudioapi")) {
  install.packages("rstudioapi")
  library("rstudioapi")
}

if (!require("rvest")) {
  install.packages("rvest")
  library("rvest")
}

if (!require("stringr")) {
  install.packages("stringr")
  library("stringr")
}

if (!require("utils")) {
  install.packages("utils")
  library("utils")
}

#### Pfad für den Abspeicherungsort ----

# ACHTUNG zu gross für github

# Kristina
#setwd("C:/Users/Colly/OneDrive - ZHAW/Documents/GitHub/PM3/Lagerung Rohdaten")
#setwd("C:/Users/Colly/Downloads")

#Piotr
#setwd("/Users/piotr/Documents/GitHub/PM3")

#### Herunterladen, Entpacken  & Organisieren ----

# URL der Webseite
url <- "https://fis.fda.gov/extensions/FPD-QDE-FAERS/FPD-QDE-FAERS.html"

# Daten ab dem Jahr 2015 und neuer
start_year <- 2015

# Funktion zum Herunterladen und Entpacken der Daten für ein bestimmtes Jahr
download_and_extract_data <- function(year) {
  # URL für das spezifische Jahr
  year_url <- paste0(url, "?year=", year)
  
  # Daten herunterladen und speichern
  webpage <- read_html(year_url)
  links <- html_elements(webpage, "a")
  file_links <- html_attr(links, "href")
  data_links <- file_links[str_which(file_links, "zip") > 0]
  
  for (link in data_links) {
    if (grepl("^[^#].*zip$", link)) {
      filename <- basename(link)
      download.file(link, destfile = filename, mode = "wb", timeout = 300)
      
      # ZIP-Datei entpacken
      unzip(filename, exdir = ".")
      
      # Verzeichnisnamen für das aktuelle Quartal generieren
      quarter <- str_extract(filename, "\\d{4}Q\\d")
      current_quarter <- paste0("faers_ascii_", quarter)
      
      # Verzeichnis erstellen (falls noch nicht vorhanden)
      if (!dir.exists(current_quarter)) {
        dir.create(current_quarter)
      }
      
      # Liste der entpackten TXT-Dateien
      txt_files <- list.files(".", pattern = "\\.txt$", full.names = TRUE)
      
      # Dateien verschieben
      for (txt_file in txt_files) {
        new_filename <- file.path(current_quarter, basename(txt_file))
        file.rename(txt_file, new_filename)
      }
    }
  }
}

# Daten für jedes Jahr ab 2015 herunterladen, entpacken und ablegen
for (year in start_year:as.integer(format(Sys.Date(), "%Y"))) {
  download_and_extract_data(year)
}

# Überflüssige Verzeichnisse löschen
unlink("ASCII", recursive = TRUE)
unlink("Deleted", recursive = TRUE)