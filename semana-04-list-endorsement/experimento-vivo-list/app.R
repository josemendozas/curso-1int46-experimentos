# =============================================================
# Experimento en vivo - List experiment (copiar en examen)
# Curso 1INT46 . Bloque 3 . Semana 4 (2026-09-10)
# Autor: Jose Antonio Mendoza Sanchez . FCCSS PUCP
# =============================================================
#
# Backend: Google Sheets con service account de LVL
#   tu-cuenta@tu-proyecto.iam.gserviceaccount.com
#
# El sheet debe estar compartido como Editor con ese correo, y
# service-account.json debe estar en esta misma carpeta. El JSON
# se sube al servidor de shinyapps.io en el deploy (no es publico).
#
# Deploy: rsconnect::deployApp() con la cuenta surveylvl.
# URL publica esperada:
#   https://surveylvl.shinyapps.io/experimento-vivo-1int46-s4/
# =============================================================


# ---- Configuracion editable ---------------------------------

SHEET_ID              <- "TU_SHEET_ID"
SHEET_TAB             <- "semana04"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

TITULO_ESTUDIO <- "Encuesta breve - Curso 1INT46 (PUCP)"

# Items no sensibles (los ven ambos brazos)
ITEMS_NS <- c(
  "Vi un partido de futbol en el ultimo mes.",
  "Compre comida en la cafeteria de la PUCP esta semana.",
  "Use el transporte publico (bus, combi, tren) en Lima esta semana.",
  "Estuve mas de dos horas en Instagram, TikTok o YouTube el dia de hoy."
)
J <- length(ITEMS_NS)   # 4

# Item sensible (solo lo ve el brazo tratamiento)
ITEM_SENSIBLE <- "Copie en algun examen o control durante mi vida universitaria."


# ---- Librerias y autenticacion -------------------------------

pkgs <- c("shiny", "googlesheets4", "dplyr", "tibble")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(shiny)
library(googlesheets4)
library(dplyr)
library(tibble)

gs4_auth(path = SERVICE_ACCOUNT_JSON)


# ---- UI ------------------------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { max-width: 640px; margin: 0 auto; padding: 20px;
           font-family: system-ui, sans-serif; }
    .pregunta { font-size: 1.15em; margin: 1em 0; }
    .lista { font-size: 1.05em; margin: 1em 0; padding: 1em;
             background: #EAEDEE; border-left: 4px solid #1E4266;
             border-radius: 4px; }
    .lista ol { margin: 0.5em 0 0.5em 1.2em; padding: 0; }
    .lista li { margin: 0.35em 0; }
    .escala label { display: block; margin: 0.3em 0; }
    .footer { color: #5A6472; font-size: 0.85em; margin-top: 2em; }
  "))),
  h3(TITULO_ESTUDIO),
  uiOutput("main"),
  div(class = "footer",
      "Curso 1INT46 . Facultad de Ciencias Sociales PUCP . semestre 2026-2")
)


# ---- Server --------------------------------------------------

server <- function(input, output, session) {

  # Aleatorizar tratamiento por sesion (una unica asignacion)
  tratamiento <- sample(c(0, 1), 1)
  session_id  <- paste0("s_", as.integer(Sys.time()), "_",
                        sample.int(1e6, 1))

  # Estado: en que pagina esta el respondiente
  pagina <- reactiveVal("intro")

  output$main <- renderUI({

    # -- 1. Intro --------------------------------------------
    if (pagina() == "intro") {
      tagList(
        p(class = "pregunta",
          "En la siguiente pantalla vas a ver una lista de afirmaciones. ",
          "Tu tarea es simple: contar ", strong("cuantas"), " de esas afirmaciones ",
          "aplican a ti, sin decir cuales. Solo reportas el numero total."),
        p("Nadie va a saber que afirmaciones marcaste. Tus respuestas quedan agregadas."),
        actionButton("go_lista", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 2. Lista (control o tratamiento) --------------------
    } else if (pagina() == "lista") {

      items <- if (tratamiento == 1) c(ITEMS_NS, ITEM_SENSIBLE) else ITEMS_NS
      max_n <- length(items)

      lista_html <- tags$div(class = "lista",
        tags$ol(lapply(items, tags$li))
      )

      tagList(
        p(class = "pregunta",
          "Lee las siguientes afirmaciones. ", strong("Solo cuenta cuantas aplican a ti"),
          " y marca ese numero abajo. No indiques cuales."),
        lista_html,
        p(class = "pregunta",
          strong("Cuantas de estas afirmaciones aplican a ti?")),
        div(class = "escala",
            radioButtons("n_items", label = NULL,
                         choices = as.character(0:max_n),
                         selected = character(0)
            )
        ),
        actionButton("submit", "Enviar respuesta",
                     class = "btn btn-primary")
      )

    # -- 3. Gracias ------------------------------------------
    } else {
      tagList(
        h4("Gracias por participar!"),
        p("Tu respuesta quedo registrada.")
      )
    }
  })

  # ---- Transiciones y envio ----------------------------------

  observeEvent(input$go_lista, {
    pagina("lista")
  })

  enviado <- reactiveVal(FALSE)

  observeEvent(input$submit, {
    req(input$n_items)
    if (isTRUE(enviado())) return()
    enviado(TRUE)

    fila <- tibble(
      timestamp   = as.character(Sys.time()),
      session_id  = session_id,
      tratamiento = tratamiento,
      brazo       = if (tratamiento == 1) "Tratamiento" else "Control",
      n_items     = as.integer(input$n_items)
    )

    tryCatch(
      sheet_append(SHEET_ID, fila, sheet = SHEET_TAB),
      error = function(e) {
        message("Error al escribir al sheet: ", conditionMessage(e))
      }
    )

    pagina("gracias")
  })
}

shinyApp(ui, server)
