# =============================================================
# Experimento en vivo - Endorsement experiment (subsidio gas)
# Curso 1INT46 . Bloque 3 . Semana 4 (2026-09-10)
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
#   https://surveylvl.shinyapps.io/experimento-vivo-endorsement-1int46-s4/
# =============================================================


# ---- Configuracion editable ---------------------------------

SHEET_ID              <- "TU_SHEET_ID"
SHEET_TAB             <- "endorsement_s4"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

TITULO_ESTUDIO <- "Encuesta breve - Curso 1INT46 (PUCP)"

PROPUESTA_BASE <- paste(
  "El gobierno peruano propone reducir progresivamente el subsidio",
  "al gas domestico (GLP) durante los proximos 3 anos."
)
PROPUESTA_ENDOSO <- paste(
  "El gobierno peruano, con el respaldo del",
  "Ministerio de Economia y Finanzas (MEF),",
  "propone reducir progresivamente el subsidio",
  "al gas domestico (GLP) durante los proximos 3 anos."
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


# ---- UI ------------------------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { max-width: 640px; margin: 0 auto; padding: 20px;
           font-family: system-ui, sans-serif; }
    .pregunta { font-size: 1.15em; margin: 1em 0; }
    .propuesta { font-size: 1.05em; margin: 1em 0; padding: 1em;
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

  # Aleatorizar tratamiento por sesion (unica asignacion)
  tratamiento <- sample(c(0, 1), 1)
  session_id  <- paste0("s_", as.integer(Sys.time()), "_",
                        sample.int(1e6, 1))

  pagina <- reactiveVal("intro")
  enviado <- reactiveVal(FALSE)

  # Estado local para no perder respuestas al cambiar pantalla
  respuestas <- reactiveValues(
    ideologia   = NA_integer_,
    apoyo       = NA_integer_,
    check_visto = NA_integer_
  )

  output$main <- renderUI({

    # -- 1. Intro --------------------------------------------
    if (pagina() == "intro") {
      tagList(
        p(class = "pregunta",
          "Vamos a hacerte tres preguntas cortas sobre una ",
          "propuesta de politica publica en el Peru. Tu respuesta ",
          "es anonima y quedara agregada con las de tus companeros."),
        p("La sesion completa toma aproximadamente 1 minuto."),
        actionButton("go_ideo", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 2. Ideologia (pre-tratamiento) ----------------------
    } else if (pagina() == "ideologia") {
      tagList(
        p(class = "pregunta",
          "En una escala del 1 al 7, donde ", strong("1 es \"muy de izquierda\""),
          " y ", strong("7 es \"muy de derecha\""),
          ", donde te ubicas politicamente?"),
        div(class = "escala",
            radioButtons("ideologia_in", label = NULL,
                         choices = setNames(as.character(1:7),
                           c("1 (muy izquierda)", "2", "3",
                             "4 (centro)", "5", "6",
                             "7 (muy derecha)")),
                         selected = character(0))
        ),
        actionButton("go_propuesta", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 3. Propuesta + apoyo Likert -------------------------
    } else if (pagina() == "propuesta") {
      texto <- if (tratamiento == 1) PROPUESTA_ENDOSO else PROPUESTA_BASE

      tagList(
        p(class = "pregunta",
          "Lee la siguiente propuesta con atencion."),
        div(class = "propuesta", texto),
        p(class = "pregunta",
          strong("Cuanto apoyas esta propuesta?"), " ",
          "1 = totalmente en contra, 7 = totalmente a favor."),
        div(class = "escala",
            radioButtons("apoyo_in", label = NULL,
                         choices = setNames(as.character(1:7),
                           c("1 (totalmente en contra)", "2", "3",
                             "4 (indiferente)", "5", "6",
                             "7 (totalmente a favor)")),
                         selected = character(0))
        ),
        actionButton("go_check", "Continuar",
                     class = "btn btn-primary")
      )

    # -- 4. Manipulation check + gracias ---------------------
    } else if (pagina() == "check") {
      tagList(
        p(class = "pregunta",
          "Ultima pregunta: en la propuesta que acabas de leer, ",
          strong("se menciono al Ministerio de Economia y Finanzas (MEF)"),
          " como respaldo?"),
        div(class = "escala",
            radioButtons("check_in", label = NULL,
                         choices = c("Si se menciono al MEF" = "1",
                                     "No se menciono" = "0",
                                     "No lo recuerdo" = "NA"),
                         selected = character(0))
        ),
        actionButton("submit", "Enviar respuesta",
                     class = "btn btn-primary")
      )

    # -- 5. Gracias ------------------------------------------
    } else {
      tagList(
        h4("Gracias por participar!"),
        p("Tu respuesta quedo registrada. Volveremos a ",
          "los resultados agregados al final de la clase.")
      )
    }
  })

  # ---- Transiciones -----------------------------------------

  observeEvent(input$go_ideo, {
    pagina("ideologia")
  })

  observeEvent(input$go_propuesta, {
    req(input$ideologia_in)
    respuestas$ideologia <- as.integer(input$ideologia_in)
    pagina("propuesta")
  })

  observeEvent(input$go_check, {
    req(input$apoyo_in)
    respuestas$apoyo <- as.integer(input$apoyo_in)
    pagina("check")
  })

  observeEvent(input$submit, {
    req(input$check_in)
    if (isTRUE(enviado())) return()
    enviado(TRUE)

    respuestas$check_visto <- suppressWarnings(as.integer(input$check_in))

    fila <- tibble(
      timestamp   = as.character(Sys.time()),
      session_id  = session_id,
      tratamiento = tratamiento,
      brazo       = if (tratamiento == 1) "Con endoso MEF" else "Sin endoso",
      ideologia   = respuestas$ideologia,
      apoyo       = respuestas$apoyo,
      check_visto = respuestas$check_visto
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
