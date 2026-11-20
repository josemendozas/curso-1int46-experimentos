# =============================================================
# Experimento en vivo - Information provision (pobreza / INEI)
# Curso 1INT46 . Bloque 2 . Semana 3 (2026-09-03)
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
#   https://surveylvl.shinyapps.io/experimento-vivo-semana03/
# =============================================================


# ---- Configuracion editable ---------------------------------

SHEET_ID              <- "TU_SHEET_ID"
SHEET_TAB             <- "semana03"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

TITULO_ESTUDIO <- "Encuesta breve - Curso 1INT46 (PUCP)"

# Valor oficial que se muestra al brazo tratado. Fuente: INEI 2024.
VALOR_OFICIAL_TEXTO <- "27,6 %"
VALOR_OFICIAL_NUM   <- 27.6

# Texto del estimulo (brazo tratamiento)
TEXTO_INFO <- paste0(
  "<b>Dato oficial.</b> Segun el INEI, en 2024 el <b>", VALOR_OFICIAL_TEXTO,
  "</b> de la poblacion peruana vive en <b>pobreza monetaria</b>."
)

# Texto neutro que ve el brazo control (mantiene el timing parejo)
TEXTO_PLACEBO <- paste0(
  "<b>Gracias.</b> Estamos avanzando con la encuesta. Continua para responder ",
  "las ultimas dos preguntas."
)

# Outcome de politica
TEXTO_APOYO <- paste0(
  "Que tan de acuerdo estas con la siguiente afirmacion: ",
  "<i>el gobierno peruano deberia aumentar el presupuesto de programas ",
  "sociales para reducir la pobreza.</i>"
)

# Opciones del manipulation check (mismas 4 para ambos brazos)
CHECK_OPCIONES <- c(
  "27,6 %",
  "42 %",
  "15 %",
  "No recuerdo"
)
CHECK_CORRECTA <- "27,6 %"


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
    .estimulo { font-size: 1.10em; margin: 1.5em 0; padding: 1em;
                background: #EAEDEE; border-left: 4px solid #1E4266;
                border-radius: 4px; }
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
  pagina <- reactiveVal("prior")

  # Guardo prior y posterior en variables reactivas para no perderlas
  prior_val     <- reactiveVal(NA_real_)
  posterior_val <- reactiveVal(NA_real_)
  apoyo_val     <- reactiveVal(NA_integer_)

  output$main <- renderUI({

    # -- 1. Prior --------------------------------------------
    if (pagina() == "prior") {
      tagList(
        p(class = "pregunta",
          "Que porcentaje de la poblacion peruana crees que vive en ",
          strong("pobreza monetaria"), " actualmente? (Escribe un numero entre 0 y 100.)"),
        numericInput("prior", label = NULL,
                     value = NULL, min = 0, max = 100, step = 1),
        actionButton("go_estimulo", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 2. Estimulo (info o placebo) ------------------------
    } else if (pagina() == "estimulo") {
      texto <- if (tratamiento == 1) TEXTO_INFO else TEXTO_PLACEBO
      tagList(
        div(class = "estimulo", HTML(texto)),
        actionButton("go_apoyo", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 3. Outcome de politica (medido antes del posterior para ---
    #      evitar contaminacion por reactance a la re-pregunta) ---
    } else if (pagina() == "apoyo") {
      tagList(
        p(class = "pregunta", HTML(TEXTO_APOYO)),
        div(class = "escala",
            radioButtons("apoyo", label = NULL,
              choiceNames = list(
                "1 - Totalmente en desacuerdo",
                "2",
                "3",
                "4 - Ni de acuerdo ni en desacuerdo",
                "5",
                "6",
                "7 - Totalmente de acuerdo"
              ),
              choiceValues = 1:7,
              selected = character(0)
            )
        ),
        actionButton("go_distractor", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 4. Pregunta distractora (separa cognitivamente prior y ----
    #      posterior; reduce el demand effect) --------------------
    } else if (pagina() == "distractor") {
      tagList(
        p(class = "pregunta",
          "Antes de terminar, una pregunta breve sobre tus habitos: ",
          "en una semana tipica, ¿cuantos dias asistes al campus PUCP?"),
        radioButtons("distractor", label = NULL,
          choices = as.character(0:7),
          selected = character(0),
          inline = TRUE
        ),
        actionButton("go_posterior", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 5. Posterior reformulado (redaccion distinta al prior) ---
    } else if (pagina() == "posterior") {
      tagList(
        p(class = "pregunta",
          "Para cerrar la encuesta y considerando ",
          strong("todo lo que sabes hoy"),
          ", indica cual es tu ", strong("mejor estimacion actual"),
          " del porcentaje de la poblacion peruana que vive en pobreza ",
          "monetaria. Responde con un numero entre 0 y 100."),
        numericInput("posterior", label = NULL,
                     value = NULL, min = 0, max = 100, step = 1),
        actionButton("go_check", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 6. Manipulation check -------------------------------
    } else if (pagina() == "check") {
      tagList(
        p(class = "pregunta",
          "Ultima pregunta. Cual fue la cifra oficial de pobreza que ",
          "aparecio en tu pantalla en algun momento de la encuesta?"),
        div(class = "escala",
            radioButtons("check", label = NULL,
              choices = CHECK_OPCIONES,
              selected = character(0)
            )
        ),
        actionButton("submit", "Enviar respuestas",
                     class = "btn btn-primary")
      )

    # -- 6. Gracias ------------------------------------------
    } else {
      tagList(
        h4("Gracias por participar!"),
        p("Tus respuestas quedaron registradas.")
      )
    }
  })

  # ---- Transiciones entre pantallas --------------------------

  observeEvent(input$go_estimulo, {
    req(input$prior)
    validate(need(input$prior >= 0 & input$prior <= 100,
                  "Debe ser un numero entre 0 y 100."))
    prior_val(as.numeric(input$prior))
    pagina("estimulo")
  })

  observeEvent(input$go_apoyo, {
    pagina("apoyo")
  })

  observeEvent(input$go_distractor, {
    req(input$apoyo)
    apoyo_val(as.integer(input$apoyo))
    pagina("distractor")
  })

  observeEvent(input$go_posterior, {
    req(input$distractor)
    pagina("posterior")
  })

  observeEvent(input$go_check, {
    req(input$posterior)
    validate(need(input$posterior >= 0 & input$posterior <= 100,
                  "Debe ser un numero entre 0 y 100."))
    posterior_val(as.numeric(input$posterior))
    pagina("check")
  })

  # ---- Envio al Sheet ----------------------------------------

  observeEvent(input$submit, {
    req(input$check)

    check_ok <- as.integer(input$check == CHECK_CORRECTA)

    fila <- tibble(
      timestamp   = as.character(Sys.time()),
      session_id  = session_id,
      tratamiento = tratamiento,
      brazo       = if (tratamiento == 1) "Info INEI" else "Control",
      prior       = prior_val(),
      posterior   = posterior_val(),
      apoyo       = apoyo_val(),
      check       = input$check,
      check_ok    = check_ok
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
