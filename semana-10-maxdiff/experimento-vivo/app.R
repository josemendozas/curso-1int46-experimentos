# =============================================================
# Experimento vivo sem 10: MaxDiff "Qué valoras en un trabajo al egresar"
# Curso 1INT46 - FCCSS PUCP - 2026-2
#
# Backend: Google Sheets con service account de LVL
#   tu-cuenta@tu-proyecto.iam.gserviceaccount.com
#
# El sheet debe estar compartido como Editor con ese correo, y
# service-account.json debe estar en esta misma carpeta. El JSON se
# sube al servidor de shinyapps.io en el deploy (no es publico).
#
# Deploy: rsconnect::deployApp() con la cuenta surveylvl.
# URL publica:
#   https://surveylvl.shinyapps.io/experimento-vivo-1int46-s10/
#
# Esta app implementa un experimento MaxDiff:
#   1. Presenta consentimiento e instrucciones con una tarea de ejemplo.
#   2. Genera T tareas por respondiente, cada una con k ítems tomados
#      al azar (sin reemplazo) de una lista de N atributos.
#   3. En cada tarea, el respondiente escoge un ítem como el MÁS
#      importante y otro como el MENOS importante.
#   4. Valida que best != worst antes de avanzar.
#   5. Recoge demográficos básicos.
#   6. Hace sheet_append al tab SHEET_TAB con N_TAREAS filas
#      (una fila por tarea), replicando demográficos en cada fila.
#
# Nota sobre el diseño:
#   Cada respondiente ve cada ítem exactamente r = T*k/K veces (aquí 3)
#   y nunca dos veces en la misma tarea: se baraja la lista r veces y
#   cada barajada se corta en tareas de k ítems. El balance de pares es
#   aproximado y mejora al agregar respondientes.
#
# Autor: José Antonio Mendoza Sánchez
# =============================================================

pkgs <- c("shiny", "googlesheets4", "dplyr", "tibble")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(shiny)
library(googlesheets4)
library(dplyr)
library(tibble)


# =============================================================
# CONFIGURACION EDITABLE  (los grupos editan esta sección)
# =============================================================

# ---- 1. Título y créditos ----
TITULO_ESTUDIO <- "Qué valoras en un trabajo al egresar"
CREDITOS_PIE   <- "Curso 1INT46, FCCSS PUCP, semestre 2026-2"

# ---- 2. Google Sheet de destino (mismo que todos los bloques) ----
SHEET_ID              <- "TU_SHEET_ID"
SHEET_TAB             <- "maxdiff_s10"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

gs4_auth(path = SERVICE_ACCOUNT_JSON)

# ---- 3. Texto introductorio antes de las tareas ----
PREGUNTA_INTRO <- paste(
  "Imagina que estás por egresar y vas a decidir qué oferta de trabajo aceptar.",
  "A continuación te mostraremos 9 bloques con 4 opciones cada uno.",
  "En cada bloque, elige la que consideres MÁS importante y la que",
  "consideres MENOS importante al momento de aceptar una oferta de trabajo."
)

# ---- 4. Lista de atributos a evaluar (N ítems) ----
# 12 atributos de trabajo ideal post-egreso, balanceados por dimensión:
#   compensación, flexibilidad, desarrollo, propósito, bienestar.
ATRIBUTOS <- c(
  "Sueldo competitivo",
  "Beneficios adicionales (seguro, bonos, utilidades)",
  "Horario flexible",
  "Opción de trabajo remoto o híbrido",
  "Capacitación y aprendizaje continuo",
  "Línea de carrera clara",
  "Mentoría de un jefe que te guíe",
  "Impacto social del trabajo",
  "Prestigio de la empresa",
  "Buena cultura organizacional",
  "Estabilidad del contrato (plazo indefinido)",
  "Ubicación cercana a tu casa"
)

# ---- 5. Parámetros del diseño ----
N_TAREAS     <- 9    # cuántas tareas ve cada respondiente
K_POR_TAREA  <- 4    # cuántos ítems por tarea

# ---- 6. Etiquetas visibles de best y worst ----
LABEL_MEJOR <- "MÁS importante"
LABEL_PEOR  <- "MENOS importante"


# =============================================================
# LÓGICA DE DISEÑO Y ENVÍO
# =============================================================

# Genera T tareas de k ítems con balance de frecuencia exacto por
# respondiente: baraja los N ítems r veces y corta cada barajada en
# tareas de k. Requiere que k divida a N y que T*k = r*N.
generar_diseno <- function(n_items, n_tareas, k_por_tarea) {
  if (n_items %% k_por_tarea != 0 || (n_tareas * k_por_tarea) %% n_items != 0) {
    stop("Se requiere que K_POR_TAREA divida al número de atributos y que N_TAREAS*K_POR_TAREA sea múltiplo del número de atributos.")
  }
  r <- n_tareas * k_por_tarea / n_items
  tareas <- unlist(lapply(seq_len(r), function(v) {
    barajada <- sample(seq_len(n_items))
    split(barajada, rep(seq_len(n_items / k_por_tarea), each = k_por_tarea))
  }), recursive = FALSE)
  unname(tareas[sample(length(tareas))])
}

# Hace append al tab SHEET_TAB con todas las filas del respondiente
# (una fila por tarea). Devuelve TRUE si funcionó.
enviar_a_sheets <- function(df_filas) {
  ok <- tryCatch({
    sheet_append(SHEET_ID, df_filas, sheet = SHEET_TAB)
    TRUE
  }, error = function(e) {
    message("Error al escribir al sheet: ", conditionMessage(e))
    FALSE
  })
  ok
}


# =============================================================
# INTERFAZ (UI)
# =============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { max-width: 720px; margin: auto; padding: 20px;
             font-family: -apple-system, sans-serif;
             color: #14181D; }
      h2 { color: #1E4266; }
      .btn-primary { background: #1E4266; border-color: #1E4266; }
      .radio label { font-size: 1rem; padding: 6px 0; }
      #pregunta-principal, .caja-intro {
        background: #EAEDEE; padding: 20px;
        border-left: 4px solid #1E4266;
        font-size: 1.05rem;
      }
      .contador-tarea {
        color: #5A6472; font-size: 0.9rem;
        margin-bottom: 10px;
      }
      .tabla-maxdiff {
        width: 100%; border-collapse: collapse; margin: 12px 0;
      }
      .tabla-maxdiff th, .tabla-maxdiff td {
        padding: 10px 8px; border-bottom: 1px solid #EAEDEE;
        vertical-align: middle;
      }
      .tabla-maxdiff th {
        background: #EAEDEE; color: #14181D;
        font-weight: 600; text-align: center;
      }
      .tabla-maxdiff td.col-item { text-align: left; }
      .tabla-maxdiff td.col-radio { text-align: center; }
      .tabla-maxdiff input[type='radio'] { transform: scale(1.2); }
      .aviso-error { color: #8B2E1F; font-weight: 600; }
      .footer-pie {
        margin-top: 30px; color: #5A6472; font-size: 0.85rem;
      }
    "))
  ),

  titlePanel(TITULO_ESTUDIO),

  # Contenedor dinámico: cambia según la pantalla
  uiOutput("pantalla_actual"),

  tags$div(class = "footer-pie", CREDITOS_PIE)
)


# =============================================================
# SERVIDOR
# =============================================================

server <- function(input, output, session) {

  # No se fija semilla: el generador aleatorio de R avanza con cada
  # sesión, así que dos personas que abren el enlace en el mismo segundo
  # reciben diseños distintos. (Fijarla con la hora en segundos les daba
  # el mismo diseño y el mismo id de sesión.)

  # ---- Estado reactivo ----
  # Diseño se genera UNA VEZ por sesión, al inicio.
  estado <- reactiveValues(
    pantalla        = "consentimiento",
    tarea_actual    = 1L,
    diseno          = generar_diseno(length(ATRIBUTOS),
                                     N_TAREAS, K_POR_TAREA),
    respuestas      = vector("list", N_TAREAS),
    tiempo_tarea    = Sys.time(),
    momento_inicio  = Sys.time(),
    id_sesion       = paste0("s_",
                             format(Sys.time(), "%Y%m%d_%H%M%S"),
                             "_",
                             paste(sample(c(letters, 0:9), 10, replace = TRUE),
                                   collapse = "")),
    enviado_ok      = FALSE
  )

  # ---- Renderizar la pantalla actual ----
  output$pantalla_actual <- renderUI({
    switch(estado$pantalla,
      "consentimiento" = pantalla_consentimiento(),
      "instrucciones"  = pantalla_instrucciones(),
      "tarea"          = pantalla_tarea(estado$tarea_actual),
      "ancla"          = pantalla_ancla(),
      "demograficos"   = pantalla_demograficos(),
      "gracias"        = pantalla_gracias(estado$enviado_ok)
    )
  })

  # ---- Pantalla 1: consentimiento informado ----
  pantalla_consentimiento <- function() {
    tagList(
      h2("Consentimiento informado"),
      p("Estás por participar en un estudio breve sobre ", strong("qué valoras en un trabajo al egresar"), " realizado como parte del curso 1INT46 (Taller de Herramientas Cuantitativas para el Análisis Social 2) de la Facultad de Ciencias Sociales de la Pontificia Universidad Católica del Perú. La actividad forma parte del material del curso."),
      p(strong("En qué consiste."), " Vas a responder una encuesta digital que toma aproximadamente entre 4 y 6 minutos. No hay respuestas correctas ni incorrectas; nos interesa tu opinión honesta."),
      p(strong("Participación voluntaria."), " Tu participación es enteramente voluntaria. Puedes dejar de participar en cualquier momento cerrando esta ventana, sin necesidad de dar explicaciones y sin ninguna consecuencia."),
      p(strong("Anonimato y manejo de datos."), " No te vamos a pedir tu nombre, correo, teléfono ni ningún dato que permita identificarte. A cada sesión se le asigna un código aleatorio solo para efectos de procesamiento. Las respuestas se guardan en una hoja de cálculo privada del grupo de trabajo y se usan exclusivamente para el análisis del curso, siempre en forma agregada. No se comparten respuestas individuales con terceros."),
      p(strong("Riesgos y beneficios."), " Los riesgos son mínimos, similares a los de responder cualquier encuesta cotidiana. No hay compensación económica; tu aporte contribuye al aprendizaje metodológico de los estudiantes."),
      p(strong("Requisitos y contacto."), " Para participar debes ser mayor de 18 años. Si tienes preguntas sobre el estudio, escribe al docente del curso a ", tags$a(href = "mailto:jose.mendozas@pucp.edu.pe", "jose.mendozas@pucp.edu.pe"), "."),
      p(em("Al hacer click en \"Acepto y continúo\" confirmas que eres mayor de 18 años, has leído esta información y aceptas participar voluntariamente.")),
      actionButton("btn_consentir", "Acepto y continúo", class = "btn-primary")
    )
  }

  # ---- Pantalla 2: instrucciones + ejemplo ----
  pantalla_instrucciones <- function() {
    # Ejemplo estático con los primeros 3 atributos, solo ilustrativo.
    tagList(
      h2("Cómo responder"),
      div(class = "caja-intro", PREGUNTA_INTRO),
      br(),
      p(strong("Ejemplo:"), " en cada bloque verás una tabla como esta.",
        " Marca una opción en la columna ", strong(LABEL_MEJOR),
        " y otra distinta en la columna ", strong(LABEL_PEOR), "."),
      tags$table(class = "tabla-maxdiff",
        tags$thead(tags$tr(
          tags$th(LABEL_MEJOR),
          tags$th("Opción"),
          tags$th(LABEL_PEOR)
        )),
        tags$tbody(
          tags$tr(
            tags$td(class = "col-radio", tags$input(type = "radio", disabled = NA)),
            tags$td(class = "col-item", ATRIBUTOS[1]),
            tags$td(class = "col-radio", tags$input(type = "radio", disabled = NA))
          ),
          tags$tr(
            tags$td(class = "col-radio",
                    tags$input(type = "radio", disabled = NA, checked = NA)),
            tags$td(class = "col-item", ATRIBUTOS[2]),
            tags$td(class = "col-radio", tags$input(type = "radio", disabled = NA))
          ),
          tags$tr(
            tags$td(class = "col-radio", tags$input(type = "radio", disabled = NA)),
            tags$td(class = "col-item", ATRIBUTOS[3]),
            tags$td(class = "col-radio",
                    tags$input(type = "radio", disabled = NA, checked = NA))
          )
        )
      ),
      p("El bloque no se puede avanzar si marcas la misma opción en ambas columnas."),
      br(),
      actionButton("btn_empezar", "Empezar", class = "btn-primary")
    )
  }

  # ---- Pantalla 3: una tarea MaxDiff ----
  # Se re-renderiza cada vez que cambia estado$tarea_actual.
  pantalla_tarea <- function(t) {
    idx_items <- estado$diseno[[t]]
    items_txt <- ATRIBUTOS[idx_items]

    # Construir filas de la tabla
    filas <- lapply(seq_along(items_txt), function(i) {
      val <- as.character(idx_items[i])  # guardamos el índice global
      tags$tr(
        tags$td(class = "col-radio",
                tags$input(type = "radio",
                           name = "best_input",
                           value = val)),
        tags$td(class = "col-item", items_txt[i]),
        tags$td(class = "col-radio",
                tags$input(type = "radio",
                           name = "worst_input",
                           value = val))
      )
    })

    tagList(
      div(class = "contador-tarea",
          sprintf("Tarea %d de %d", t, N_TAREAS)),
      h2("Elige tu MÁS y tu MENOS importante"),
      div(id = "pregunta-principal",
          "De las siguientes opciones, ¿cuál es la ",
          strong(LABEL_MEJOR),
          " y cuál es la ",
          strong(LABEL_PEOR), "?"),
      br(),
      tags$table(class = "tabla-maxdiff",
        tags$thead(tags$tr(
          tags$th(LABEL_MEJOR),
          tags$th("Opción"),
          tags$th(LABEL_PEOR)
        )),
        tags$tbody(filas)
      ),
      # Los inputs HTML de arriba no son inputs de Shiny. Usamos JS
      # minimalista para leerlos al hacer click en el botón.
      tags$script(HTML("
        Shiny.addCustomMessageHandler('reset_radios', function(x) {
          document.querySelectorAll(\"input[name='best_input']\").forEach(function(el){ el.checked = false; });
          document.querySelectorAll(\"input[name='worst_input']\").forEach(function(el){ el.checked = false; });
        });
        function leer_seleccion() {
          var b = document.querySelector(\"input[name='best_input']:checked\");
          var w = document.querySelector(\"input[name='worst_input']:checked\");
          Shiny.setInputValue('best_val',  b ? b.value : null, {priority: 'event'});
          Shiny.setInputValue('worst_val', w ? w.value : null, {priority: 'event'});
        }
      ")),
      uiOutput("aviso_validacion"),
      actionButton("btn_siguiente_tarea", "Continuar",
                   class = "btn-primary",
                   onclick = "leer_seleccion();")
    )
  }

  # ---- Pantalla 4: demográficos ----
  # ---- Pantalla 3.10: anclaje (importancia absoluta) ----
  pantalla_ancla <- function() {
    tagList(
      h2("Lo imprescindible"),
      div(class = "caja-intro",
          "De la lista completa, marca las características que para ti son ",
          strong("imprescindibles"),
          " en un trabajo: sin ellas no aceptarías la oferta. Puedes marcar varias, una o ninguna."),
      br(),
      checkboxGroupInput("imprescindibles", NULL,
                         choices = sample(ATRIBUTOS), selected = character(0)),
      actionButton("btn_ancla", "Continuar", class = "btn-primary")
    )
  }

  pantalla_demograficos <- function() {
    tagList(
      h2("Sobre ti"),
      p("Últimas preguntas, para caracterizar la muestra:"),

      numericInput("edad", "Edad (años):",
                   value = NA, min = 18, max = 90),

      radioButtons("genero", "Género:",
                   choices = c("Mujer", "Hombre", "No binario",
                               "Prefiero no responder"),
                   selected = character(0)),

      radioButtons("educacion", "Nivel educativo más alto alcanzado:",
                   choices = c("Básica (primaria o secundaria)",
                               "Superior técnica",
                               "Superior universitaria (bachillerato)",
                               "Posgrado (maestría o doctorado)"),
                   selected = character(0)),

      textInput("region", "Región donde vives (por ejemplo: Lima, Arequipa, Cusco):"),

      br(),
      actionButton("btn_enviar", "Enviar respuestas", class = "btn-primary")
    )
  }

  # ---- Pantalla 5: gracias ----
  pantalla_gracias <- function(enviado_ok) {
    if (enviado_ok) {
      tagList(
        h2("Gracias por participar"),
        p("Tus respuestas fueron registradas. Puedes cerrar esta pestaña."),
        p("Si conoces a alguien más que pueda responder, comparte el enlace de la encuesta.")
      )
    } else {
      tagList(
        h2("Ups, algo falló"),
        p("Tus respuestas no pudieron enviarse. Por favor avísale al grupo que te compartió el enlace."),
        p("(Código de error: envío a base de datos fallido.)")
      )
    }
  }

  # ---- Transiciones ----
  observeEvent(input$btn_consentir, {
    estado$pantalla <- "instrucciones"
  })

  observeEvent(input$btn_empezar, {
    estado$pantalla     <- "tarea"
    estado$tarea_actual <- 1L
    estado$tiempo_tarea <- Sys.time()
  })

  # Al hacer click en Continuar dentro de una tarea, se disparan
  # best_val y worst_val vía JS. Validamos y guardamos.
  observeEvent(input$btn_siguiente_tarea, {
    b <- input$best_val
    w <- input$worst_val
    if (is.null(b) || is.null(w) || b == "" || w == "") {
      output$aviso_validacion <- renderUI(
        div(class = "aviso-error",
            "Marca una opción en cada columna antes de continuar.")
      )
      return()
    }
    if (b == w) {
      output$aviso_validacion <- renderUI(
        div(class = "aviso-error",
            "El MÁS y el MENOS importante deben ser opciones distintas.")
      )
      return()
    }
    output$aviso_validacion <- renderUI(NULL)

    # Guardar respuesta de la tarea actual
    t <- estado$tarea_actual
    idx_items <- estado$diseno[[t]]
    dur <- as.integer(difftime(Sys.time(),
                               estado$tiempo_tarea, units = "secs"))
    estado$respuestas[[t]] <- list(
      tarea            = t,
      items            = idx_items,
      items_texto      = ATRIBUTOS[idx_items],
      elegido_mejor    = as.integer(b),
      elegido_peor     = as.integer(w),
      tiempo_tarea_seg = dur
    )

    # Avanzar
    if (t < N_TAREAS) {
      estado$tarea_actual <- t + 1L
      estado$tiempo_tarea <- Sys.time()
      # Limpiar radios en el DOM para la próxima tarea
      session$sendCustomMessage("reset_radios", list())
    } else {
      estado$pantalla <- "ancla"
    }
  })

  observeEvent(input$btn_ancla, {
    estado$pantalla <- "demograficos"
  })

  observeEvent(input$btn_enviar, {
    # Validar demográficos
    if (is.na(input$edad) || input$edad < 18 || input$edad > 90) {
      showNotification("Edad inválida.", type = "warning")
      return()
    }
    if (is.null(input$genero) || input$genero == "") {
      showNotification("Falta género.", type = "warning"); return()
    }
    if (is.null(input$educacion) || input$educacion == "") {
      showNotification("Falta educación.", type = "warning"); return()
    }

    # Construir tibble (N_TAREAS filas, una por tarea). Los demográficos
    # se replican en cada fila para que el sheet sea autocontenido.
    ts <- as.character(Sys.time())
    items_wide <- do.call(rbind, lapply(estado$respuestas, function(r) {
      as.data.frame(setNames(
        as.list(r$items_texto),
        paste0("item_", seq_len(K_POR_TAREA))
      ), stringsAsFactors = FALSE)
    }))

    df_filas <- tibble(
      timestamp        = ts,
      session_id       = estado$id_sesion,
      tarea            = vapply(estado$respuestas, `[[`, integer(1), "tarea"),
      elegido_mejor    = vapply(estado$respuestas,
                                function(r) ATRIBUTOS[r$elegido_mejor],
                                character(1)),
      elegido_peor     = vapply(estado$respuestas,
                                function(r) ATRIBUTOS[r$elegido_peor],
                                character(1)),
      tiempo_tarea_seg = vapply(estado$respuestas, `[[`, integer(1),
                                "tiempo_tarea_seg"),
      edad             = input$edad,
      genero           = input$genero,
      educacion        = input$educacion,
      region           = input$region,
      imprescindibles  = paste(input$imprescindibles, collapse = " | ")
    )
    df_filas <- bind_cols(df_filas, items_wide)

    ok <- enviar_a_sheets(df_filas)
    estado$enviado_ok <- ok
    estado$pantalla   <- "gracias"
  })
}


# =============================================================
# LANZAMIENTO
# =============================================================
shinyApp(ui = ui, server = server)
