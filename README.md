# Praktikum 3: Adverse Event Reporting

Das vorliegende Projekt wird im Rahmen des Moduls "Data Processing with R (DS.PM2)" für die Klasse DS21t für das Frühlingssemester 2023 an der ZHAW School of Engineering entwickelt. Es umfasst die Erstellung einer interaktiven Shiny App zur Analyse von Arzneimittelreaktionen, basierend auf Datensätzen des U.S. Department of Health and Human Services, Food and Drug Administration (FDA) für den Zeitraum von 2021 (1. Quartal) bis 2023 (1. Quartal).

## Beschreibung

Das vorliegende GitHub-Projekt befasst sich mit der Entwicklung einer interaktiven Shiny App, die es den Benutzern ermöglicht, eine Übersicht über mögliche Reaktionen und unerwünschte Ereignisse für bestimmte Arzneimittel zu erhalten. Die App bietet eine benutzerfreundliche Oberfläche, über die die Anwenderin oder der Anwender aus einer Liste das interessierende Medikament auswählen kann.

Um die Performanz zu optimieren, kann die Liste der Medikamente für vergleichbare Anwendungen beschränkt werden. Nach der Auswahl des Medikaments werden dem Benutzer alle beobachteten Sequenzen von Medikamenten angezeigt, in denen das ausgewählte Medikament vorkommt. Dabei erhält der Nutzer die Möglichkeit, bestimmte Sequenzen ein- oder auszuschließen. Zudem kann der Benutzer den Altersbereich und das Geschlecht zur weiteren Einschränkung angeben.

Beim Start der Shiny-App werden die Daten jeder Tabelle der letzten zwei Jahre eingelesen, wobei die im Abschnitt 1d) implementierte Funktion verwendet wird. Falls erforderlich, kann diese Funktion erweitert oder weitere Funktionen hinzugefügt werden.

Die App stellt dem Benutzer folgende Statistiken zur Verfügung: Die Anzahl der Meldungen zum Medikament nach Quartal, die Gesamtzahl der Meldungen pro Sequenz, ein Histogramm zur Verteilung der Therapielänge, die Top 10 der Indikationen, die Top 10 der Reaktionen sowie ein Balkendiagramm zur Verteilung des Outcomes (unter Ausschluss von Therapien, die nicht abgeschlossen sind).

Ein weiterer wichtiger Aspekt der App ist die Analyse von Arzneimitteleinnahmen in Bezug auf Altersgruppen und Outcomes. Hierbei werden Alters-Outcome-Diagramme verwendet, um die Verteilung der Arzneimitteleinnahme in verschiedenen Altersgruppen zu visualisieren und potenzielle Zusammenhänge mit bestimmten Outcomes zu identifizieren

Zusätzlich dazu bietet die App eine Veranschaulichung zum geografischen Vorkommen eines bestimmten Medikaments. Die Benutzer können das Vorkommen des Medikaments in verschiedenen Ländern erkunden und mögliche regionale Unterschiede in den gemeldeten Reaktionen analysieren.

Dieses Projekt bietet eine wertvolle Ressource für die Untersuchung und Erforschung von Arzneimittelreaktionen und ermöglicht es den Benutzern, fundierte Entscheidungen im Bereich der Medikamentenverwendung zu treffen.

Die verwendeten Datensätze stammen vom U.S. Department of Health and Human Services, Food and Drug Administration (FDA). Aufgrund der Datenmenge konzentrieren wir uns in diesem Projekt auf die Datensätze von 2021 ab dem ersten Quartal bis zum ersten Quartal 2023.

## Anforderungen

### 1. Benutzeroberfläche:

- Erstellung einer benutzerfreundlichen Oberfläche mit klarer Navigation und intuitiven Interaktionsmöglichkeiten.
- Möglichkeit für den Benutzer, ein Medikament aus einer Liste auszuwählen.
- Einschränkung der Medikamentenauswahl, entweder auf häufige Medikamente oder Medikamente für vergleichbare Anwendungen, um die Performanz zu optimieren.
- Anzeige von beobachteten Medikamenten-Sequenzen, in denen das ausgewählte Medikament vorkommt.
- Möglichkeit für den Benutzer, bestimmte Sequenzen anzukreuzen oder abzuwählen.
- Einschränkung der Ergebnisse nach Altersbereich und Geschlecht.

### 2. Datenverarbeitung:

- Einlesen der Daten jeder Tabelle der letzten zwei Jahre (2021 Q1 bis 2023 Q1) aus den FDA-Datensätzen.
- Verwendung der implementierten Funktion zur Datenverarbeitung, um die Auswahl der Medikamente zu ermöglichen.
- Bereitstellung von Funktionen zur Filterung und Aggregation der Daten für die verschiedenen Statistiken und Analysen.

Die Datensätze wurden von den Teammitgliedern mithilfe des Skripts "DataDownload.R" heruntergeladen und auf einem eigenen Server abgespeichert. Aufgrund der enormen Datenmenge sind die Rohdatensätze nicht auf GitHub verfügbar.

### 3. Statistiken und Analysen:

- Anzeige der Anzahl der Meldungen zum Medikament nach Quartal.
- Berechnung der Gesamtzahl der Meldungen pro Sequenz.
- Erstellung eines Histogramms zur Verteilung der Therapielänge.
- arstellung der Top 10 Indikationen und Top 10 Reaktionen.
- Generierung eines Balkendiagramms zur Verteilung des Outcomes (ohne unvollständige Therapien).
- Erweiterung um Visualisierung des geografischen Vorkommens des ausgewählten Medikaments & 
Alters-Outcome-Diagramme

### Technische Anforderungen:
- Verwendung der Programmiersprache R und des Shiny-Frameworks zur Entwicklung der App.
- Verwendung von geeigneten R-Paketen zur Datenverarbeitung, Visualisierung und statistischen Analysen (z. B. dplyr, ggplot2).
- Integration der Datenquellen von U.S. Department of Health and Human Services, Food and Drug Administration (FDA).
- Versionskontrolle und gemeinsame Entwicklung des Projekts über ein GitHub-Repository.
Bereitstellung einer detaillierten.

## Abhängigkeit

- R: Die Programmiersprache, in der die Shiny App entwickelt wird.
- Shiny: Ein R-Paket, das die Erstellung interaktiver Webanwendungen ermöglicht.
- dplyr: Ein R-Paket für die Datenmanipulation und -transformation.
- ggplot2: Ein R-Paket für die Erstellung ansprechender und flexibler Diagramme und Visualisierungen.
- tidyr: Ein R-Paket für die Datenbereinigung und -aufbereitung.
- shinydashboard: Ein R-Paket für die Erstellung von ansprechenden Dashboards in Shiny.
- rvest: Ein R-Paket zum Web Scraping und Extrahieren von Daten aus HTML-Webseiten.
- data.table: Ein R-Paket für die effiziente Verarbeitung großer Datenmengen in tabellarischer Form.

## Konfigurationseinstellungen:

Für eine reibungslose Ausführung des R-Projekts sind bestimmte Konfigurationseinstellungen erforderlich. Zunächst benötigen Sie die R Studio-Umgebung, um das Projekt auszuführen. Darüber hinaus müssen Sie sicherstellen, dass die benötigten Pakete installiert sind, oder möglich sind zu installieren. Hier finden Sie eine Liste der R-Pakete, die beim Ausführen der Skripte automaitsch installiert werden:

- "tidyverse"
- "data.table"
- "shiny"
- "rvest"
- "ggplot2"

Die Datensätze wurden von den Teammitgliedern mithilfe des Skripts "DataDownload.R" heruntergeladen und auf einem eigenen Server abgespeichert. Aufgrund der enormen Datenmenge sind die Rohdatensätze nicht auf GitHub verfügbar.

## Grundstruktur

Im Ordner "Programmiercode" finden Sie:

- DataDownload.R: Dieses R-Skript dient zum Herunterladen der Datensätze von der Webseite und speichert sie in einem separaten Ordner auf Ihrem Computer ab. Der vorgesehene Ablageordner für die Rohdaten auf GitHub konnte aufgrund der Größe der Datensätze nicht direkt hier abgelegt werden.
- MainCode.R: Dieses R-Skript lädt die Datensätze vom Speicherort, führt sie zusammen, erstellt eine data.table und speichert sie im Ordner "Lagerung aufbereitete Daten" ab.
- Funktionen.R: Hier sind alle Funktionen aufgeführt, auf die das Shiny-App zugreift.
- Shiny_app.R: Dieses R-Skript enthält den Entwicklungscode und den Startcode für die Shiny-Applikation. Die Applikation ruft alle erforderlichen Funktionen auf und bietet eine benutzerfreundliche Schnittstelle.


Im Ordner "Lagerung der aufbereiteten Daten" befinden sich die vorverarbeiteten Datensätze, die für eine Entität in einem RDS-File zusammengeführt und abgespeichert werden. Die R-Skripte im Ordner "Programmiercode" greifen auf diese Datensätze zu und verwenden sie für weitere Analysen und die Shiny-App.

Der Ordner "Dokumentation" enthält:

- Eine Powerpoint Präsentation zur Vorstellung unsere App.
- Eine Skizze zur Ideenvisualisierung der Shiny App
- DSPM2_Praktikum3: Arbeitsauftrag Projekt 3

<img width="1259" alt="Programm_anwendungs_grafik" src="https://github.zhaw.ch/storage/user/5426/files/fceedfd3-e633-4e68-802e-a1962cfdfe57">

## Anweisungen zum Starten

Um die Shiny-App zu starten, führen Sie die folgenden Schritte aus:

- Stellen Sie sicher, dass Sie die erforderlichen R-Pakete installiert haben: tidyverse, rvest, data.table, shiny und ggplot2. Wenn nicht, werden sie automatisch installiert.

- Legen Sie das Arbeitsverzeichnis mit setwd() fest. Stellen Sie sicher, dass Sie den richtigen Pfad zu Ihrem GitHub-Projekt angeben.

- Laden Sie die vorverarbeiteten Daten mit readRDS() für jede Tabelle, die in der App verwendet wird. Stellen Sie sicher, dass Sie die richtigen Dateinamen und Pfade angeben.

- Laden Sie die Funktionen aus der Datei "Funktionen.R" mit source().

- Definieren Sie die Benutzeroberfläche (UI) mit fluidPage(). Diese enthält Titel, Seitenspalten und Hauptbereiche für die Ausgabe.

- Definieren Sie den Server mit function(input, output). Dieser enthält die Reaktionslogik für die Eingabeaktionen des Benutzers und die Ausgabe der entsprechenden Ergebnisse.

- Führen Sie die Shiny-App mit shinyApp(ui, server) aus.

Die grundlegende Struktur der Shiny-App besteht darin, dass der Benutzer ein Arzneimittel, eine Altersspanne und ein Geschlecht auswählt. Nach dem Klicken auf die Schaltfläche "Show Side Effects" werden verschiedene Statistiken und Diagramme angezeigt, einschließlich der Top-Reaktionen, Top-Indikationen, Anzahl der Meldungen pro Quartal, Therapiedauer und Verteilung des Outcomes. Die App bietet dem Benutzer eine interaktive Möglichkeit, Informationen über mögliche Nebenwirkungen und unerwünschte Ereignisse für bestimmte Arzneimittel zu erhalten.


## Lizenzinformationen und Urheberrechtshinweise
Copyright [2023] [Kristina Tomic & Piotr Salustowic]

Dieses Projekt ist unter der MIT-Lizenz (MIT) lizenziert.

Dieses Projekt und sämtliche Inhalte gehören der ZHAW School of Engineering und den Entwicklern und wurde als Projekt für das Modul "Data Processing with R" gestartet.

## Kontaktinformationen:

| Teammitglied | Rollenverteilung | Verantwortungsbereich | E-Mailadresse |
| -------- | -------- | -------- | -------- |
| Piotr Salustowicz | Scrum Master & Entwickler | Koordination, Programmierung, Datenvisualisierung | saluspio@students.zhaw.ch |
| Kristina Tomic | Product Owner & Entwichler | Dokumentation, Testing, Datennalyse | tomickri@students.zhaw.ch |
| Müller Mino | Stakeholder | Bewertung | xmu5@zhaw.ch |
