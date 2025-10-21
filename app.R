library(shiny)
library(dplyr)
library(DT)
library(xml2)     # Nuova: Per leggere e scrivere file XML (persistenza dati)
library(openxlsx) # Nuova: Per esportare in formato Excel

# app.R

library(shiny)
library(dplyr)
library(DT) # Per tabelle interattive

# ----------------------------------------------------------------------
# 1. INIZIALIZZAZIONE DATI (Simula la lettura da XML)
# ----------------------------------------------------------------------

# Squadre
squadre <- data.frame(
  Id = 1:6,
  Nome = c("Mezzi-e-Mezzi Bassano", "Grifoni Thiene", "Venezia Touch",
           "Torelli Sudati Touch", "Clandestini RF79", "Touch Rugby Dolcè"),
  stringsAsFactors = FALSE
)

# Calendario Fixtures (15 partite di girone) - Dati Iniziali
# Useremo un formato semplice per i risultati (inizialmente vuoti o N/A)
fixtures_iniziali <- data.frame(
  Id = 1:15,
  Team1_ID = c(4, 2, 1, 5, 3, 1, 4, 2, 3, 1, 5, 2, 3, 1, 2),
  Team2_ID = c(5, 6, 3, 6, 4, 2, 6, 5, 6, 4, 3, 4, 5, 6, 4),
  Tries1 = NA,
  Tries2 = NA,
  Arbitro = NA,
  PhaseId = "GIRONE",
  stringsAsFactors = FALSE
) %>%
  # Unisce i nomi delle squadre per la visualizzazione
  left_join(squadre, by = c("Team1_ID" = "Id")) %>%
  rename(Squadra1 = Nome) %>%
  left_join(squadre, by = c("Team2_ID" = "Id")) %>%
  rename(Squadra2 = Nome) %>%
  select(Id, Squadra1, Squadra2, Tries1, Tries2, Arbitro, PhaseId, Team1_ID, Team2_ID)

# Inizializzazione della Classifica (0 punti per tutti)
classifica_base <- squadre %>%
  mutate(Giocate = 0, Vinte = 0, Pareggiate = 0, Perse = 0, Punti = 0)

# Funzione per calcolare la Classifica
calcola_classifica <- function(fixtures_attuali) {

  # Filtra solo le partite giocate
  partite_terminate <- fixtures_attuali %>% filter(!is.na(Tries1))

  # Crea una struttura dati per i punti guadagnati
  punti_squadre <- classifica_base %>% select(Id, Nome)

  # Logica di calcolo dei punti (3 per Win, 1 per Draw)

  risultati <- partite_terminate %>%
    mutate(
      Punti1 = case_when(Tries1 > Tries2 ~ 3, Tries1 == Tries2 ~ 1, TRUE ~ 0),
      Punti2 = case_when(Tries2 > Tries1 ~ 3, Tries1 == Tries2 ~ 1, TRUE ~ 0),
      Vinte1 = case_when(Tries1 > Tries2 ~ 1, TRUE ~ 0),
      Vinte2 = case_when(Tries2 > Tries1 ~ 1, TRUE ~ 0),
      Pareggiate1 = case_when(Tries1 == Tries2 ~ 1, TRUE ~ 0),
      Pareggiate2 = case_when(Tries1 == Tries2 ~ 1, TRUE ~ 0)
    )

  # Aggregazione finale
  classifica_finale <- classifica_base %>%
    # Inizializza tutti a 0
    mutate(Giocate = 0, Vinte = 0, Pareggiate = 0, Perse = 0, Punti = 0)

  for (i in 1:nrow(risultati)) {
    match <- risultati[i, ]

    # Aggiorna Squadra 1
    idx1 <- match$Team1_ID
    classifica_finale[idx1, "Giocate"] <- classifica_finale[idx1, "Giocate"] + 1
    classifica_finale[idx1, "Punti"] <- classifica_finale[idx1, "Punti"] + match$Punti1
    classifica_finale[idx1, "Vinte"] <- classifica_finale[idx1, "Vinte"] + match$Vinte1
    classifica_finale[idx1, "Pareggiate"] <- classifica_finale[idx1, "Pareggiate"] + match$Pareggiate1

    # Aggiorna Squadra 2
    idx2 <- match$Team2_ID
    classifica_finale[idx2, "Giocate"] <- classifica_finale[idx2, "Giocate"] + 1
    classifica_finale[idx2, "Punti"] <- classifica_finale[idx2, "Punti"] + match$Punti2
    classifica_finale[idx2, "Vinte"] <- classifica_finale[idx2, "Vinte"] + match$Vinte2
    classifica_finale[idx2, "Pareggiate"] <- classifica_finale[idx2, "Pareggiate"] + match$Pareggiate2
  }

  # Calcola le perse e ordina
  classifica_finale <- classifica_finale %>%
    mutate(Perse = Giocate - Vinte - Pareggiate) %>%
    arrange(desc(Punti), desc(Vinte)) %>% # Ordina per punti e vittorie
    select(Nome, Giocate, Vinte, Pareggiate, Perse, Punti)

  return(classifica_finale)
}

# ----------------------------------------------------------------------
# 2. INTERFACCIA UTENTE (UI)
# ----------------------------------------------------------------------

ui <- fluidPage(

  titlePanel("Gestione Torneo Touch Rugby - Base"),

  tabsetPanel(

    # --------------------------------------------------
    # TAB 1: INSERIMENTO RISULTATI
    # --------------------------------------------------
    tabPanel("Risultati Partite",
             sidebarLayout(
               sidebarPanel(
                 h3("Inserisci Risultato"),

                 # Selettore Partita
                 selectInput("match_to_update", "Seleziona Partita:",
                             choices = setNames(fixtures_iniziali$Id,
                                                paste("ID", fixtures_iniziali$Id,
                                                      ":", fixtures_iniziali$Squadra1, "vs", fixtures_iniziali$Squadra2))),

                 # Campi di Inserimento
                 uiOutput("squadre_correnti_ui"), # Verrà generato dinamicamente (vedi server)

                 textInput("referee_name", "Nome Arbitro:", value = ""),

                 actionButton("submit_result", "Salva Risultato e Aggiorna Classifica", icon = icon("save")),
                 hr(),
                 p(em("I risultati vengono salvati nella sessione corrente."))
               ),

               mainPanel(
                 h3("Calendario Fixtures"),
                 DTOutput("fixtures_table")
               )
             )
    ),

    # --------------------------------------------------
    # TAB 2: CLASSIFICA LIVE
    # --------------------------------------------------
    tabPanel("Classifica Live",
             h3("Classifica Girone"),
             DTOutput("ranking_table")
    )
  )
)

# ----------------------------------------------------------------------
# 3. LOGICA SERVER
# ----------------------------------------------------------------------

server <- function(input, output, session) {

  # Dati reattivi: qui verranno memorizzati i risultati aggiornati
  # **ATTENZIONE:** I dati in reactiveValues non sono persistenti tra le sessioni.
  # Per la persistenza, sarà necessario aggiungere la scrittura su file XML/DB (miglioramento futuro).
  rv <- reactiveValues(
    fixtures = fixtures_iniziali
  )

  # --------------------------------------------------
  # UI Dinamica: Mostra Squadre Correnti nel Pannello di Input
  # --------------------------------------------------
  output$squadre_correnti_ui <- renderUI({
    req(input$match_to_update) # Richiede che una partita sia selezionata

    match_id <- as.numeric(input$match_to_update)
    match_info <- rv$fixtures %>% filter(Id == match_id)

    if (nrow(match_info) == 0) return(NULL)

    tagList(
      p(strong("Partita Selezionata:"), paste(match_info$Squadra1, "vs", match_info$Squadra2)),
      numericInput("tries1", paste("Mete", match_info$Squadra1), value = 0, min = 0),
      numericInput("tries2", paste("Mete", match_info$Squadra2), value = 0, min = 0)
    )
  })

  # --------------------------------------------------
  # Azione: Salva Risultato
  # --------------------------------------------------
  observeEvent(input$submit_result, {
    req(input$match_to_update, input$tries1, input$tries2)

    match_id <- as.numeric(input$match_to_update)

    # Aggiorna il dataframe reattivo con i nuovi risultati
    nuovi_fixtures <- rv$fixtures

    nuovi_fixtures[nuovi_fixtures$Id == match_id, "Tries1"] <- input$tries1
    nuovi_fixtures[nuovi_fixtures$Id == match_id, "Tries2"] <- input$tries2
    nuovi_fixtures[nuovi_fixtures$Id == match_id, "Arbitro"] <- input$referee_name

    rv$fixtures <- nuovi_fixtures # Sovrascrive il dataframe reattivo

    showNotification(paste("Risultato salvato per la partita ID", match_id), type = "message")
  })

  # --------------------------------------------------
  # Output 1: Tabella Fixtures Aggiornata
  # --------------------------------------------------
  output$fixtures_table <- renderDT({
    rv$fixtures %>%
      select(Id, Squadra1, Squadra2, Tries1, Tries2, Arbitro) %>%
      datatable(rownames = FALSE, options = list(pageLength = 15))
  })

  # --------------------------------------------------
  # Output 2: Classifica in Tempo Reale
  # --------------------------------------------------
  output$ranking_table <- renderDT({
    # Chiama la funzione di calcolo ogni volta che rv$fixtures cambia
    classifica <- calcola_classifica(rv$fixtures)

    datatable(classifica, rownames = FALSE, options = list(pageLength = 10))
  })
}

# ----------------------------------------------------------------------
# 4. ESECUZIONE APP
# ----------------------------------------------------------------------

shinyApp(ui = ui, server = server)
