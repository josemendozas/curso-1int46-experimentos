# =============================================================
# Experimento en vivo — Split-ballot framing (asistencia vs pobreza)
# Curso 1INT46 · Bloque 2 · Semana 2 (2026-08-27)
# Autor: Jose Antonio Mendoza Sanchez · FCCSS PUCP
# =============================================================
#
# Backend: Google Sheets con service account de LVL
#   tu-cuenta@tu-proyecto.iam.gserviceaccount.com
#
# El sheet debe estar compartido como Editor con ese correo, y
# service-account.json debe estar en esta misma carpeta (ya se
# copio desde el JSON que usan las encuestas LVL). El .gitignore
# excluye el JSON del repo publico. En el deploy a shinyapps.io
# el JSON se sube al servidor de la app (no se hace publico).
#
# Deploy con: rsconnect::deployApp() usando la cuenta surveylvl
# ya configurada. La URL publica queda en
#   https://surveylvl.shinyapps.io/experimento-vivo/
# =============================================================


# ---- Configuracion editable ---------------------------------

SHEET_ID              <- "TU_SHEET_ID"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

TITULO_ESTUDIO <- "Encuesta breve — Curso 1INT46 (PUCP)"

VERSION_A_TEXTO <- "¿Qué tan de acuerdo estás con que el Estado peruano invierta más en programas de <b>asistencia social</b>?"
VERSION_B_TEXTO <- "¿Qué tan de acuerdo estás con que el Estado peruano invierta más en programas para <b>familias en pobreza</b>?"

VERSION_A_LABEL <- "asistencia social"
VERSION_B_LABEL <- "familias en pobreza"

# Opciones del manipulation check. La primera coincide con VERSION_A,
# la segunda con VERSION_B, la tercera es distractor.
CHECK_OPCIONES <- c(
  "Asistencia social",
  "Familias en pobreza",
  "No recuerdo"
)


# ---- Librerias y autenticacion -------------------------------

pkgs <- c("shiny", "googlesheets4", "dplyr", "tibble")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(shiny)
library(googlesheets4)
library(dplyr)
library(tibble)

gs4_auth(path = SERVICE_ACCOUNT_JSON)


# ---- UI y logica de aleatorizacion ---------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { max-width: 640px; margin: 0 auto; padding: 20px;
           font-family: system-ui, sans-serif; }
    .pregunta { font-size: 1.15em; margin: 1em 0; }
    .escala label { display: block; margin: 0.3em 0; }
    .footer { color: #5A6472; font-size: 0.85em; margin-top: 2em; }
  "))),
  h3(TITULO_ESTUDIO),
  uiOutput("main"),
  div(class = "footer",
      "Curso 1INT46 · Facultad de Ciencias Sociales PUCP · semestre 2026-2")
)

server <- function(input, output, session) {

  # Aleatorizar tratamiento por sesion (una unica asignacion)
  tratamiento <- sample(c(0, 1), 1)
  version_label <- if (tratamiento == 1) VERSION_B_LABEL else VERSION_A_LABEL
  version_texto <- if (tratamiento == 1) VERSION_B_TEXTO else VERSION_A_TEXTO
  session_id    <- paste0("s_", as.integer(Sys.time()), "_",
                          sample.int(1e6, 1))

  # Estado: en que pagina esta el respondiente
  pagina <- reactiveVal("pregunta")

  output$main <- renderUI({

    if (pagina() == "pregunta") {
      tagList(
        p(class = "pregunta", HTML(version_texto)),
        div(class = "escala",
          radioButtons("apoyo", label = NULL,
            choiceNames = list(
              "1 — Totalmente en desacuerdo",
              "2",
              "3",
              "4 — Ni de acuerdo ni en desacuerdo",
              "5",
              "6",
              "7 — Totalmente de acuerdo"
            ),
            choiceValues = 1:7,
            selected = character(0)
          )
        ),
        actionButton("go_check", "Continuar",
                     class = "btn btn-primary")
      )

    } else if (pagina() == "check") {
      tagList(
        p(class = "pregunta",
          "Última pregunta. En la pregunta anterior, ",
          "¿sobre qué te consultamos?"),
        div(class = "escala",
          radioButtons("check", label = NULL,
            choices = CHECK_OPCIONES,
            selected = character(0)
          )
        ),
        actionButton("submit", "Enviar respuestas",
                     class = "btn btn-primary")
      )

    } else {   # pagina de gracias
      tagList(
        h4("¡Gracias por participar!"),
        p("Tus respuestas quedaron registradas.")
      )
    }
  })

  # Avanzar de pregunta a check
  observeEvent(input$go_check, {
    req(input$apoyo)
    pagina("check")
  })

  # Enviar al sheet y pasar a la pagina de gracias
  observeEvent(input$submit, {
    req(input$check)

    # check_ok = 1 si el respondiente identifica correctamente su version
    # Version A: opcion 1 ("Asistencia social")
    # Version B: opcion 2 ("Familias en pobreza")
    opcion_correcta <- if (tratamiento == 1) CHECK_OPCIONES[2] else CHECK_OPCIONES[1]
    check_ok <- as.integer(input$check == opcion_correcta)

    fila <- tibble(
      timestamp   = as.character(Sys.time()),
      session_id  = session_id,
      tratamiento = tratamiento,
      version     = version_label,
      apoyo       = as.integer(input$apoyo),
      check       = input$check,
      check_ok    = check_ok
    )

    # Escribir al Google Sheet. Si falla, mostrar mensaje y no bloquear.
    tryCatch(
      sheet_append(SHEET_ID, fila),
      error = function(e) {
        message("Error al escribir al sheet: ", conditionMessage(e))
      }
    )

    pagina("gracias")
  })
}

shinyApp(ui, server)
