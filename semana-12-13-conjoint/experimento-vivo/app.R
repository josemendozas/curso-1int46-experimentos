# =============================================================
# Experimento vivo sem 12: Choice-Based Conjoint (CBC)
#   "Elección de departamento para alquilar en Lima"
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
#   https://surveylvl.shinyapps.io/experimento-vivo-1int46-s12/
#
# Esta app implementa un experimento CBC:
#   1. Consentimiento e instrucciones (con tarea de práctica).
#   2. Genera T tareas de elección, cada una con J alternativas
#      construidas como perfiles multiatributo aleatorios.
#   3. En cada tarea el respondiente elige 1 de J (o "Ninguna").
#   4. Recoge demográficos básicos.
#   5. Hace sheet_append al tab SHEET_TAB con N_TAREAS * (N_ALT+1) filas
#      en formato long (una fila por respondiente-tarea-alternativa).
#
# Nota sobre el diseño: esta app usa full random (cada alternativa
# se genera con sample() sobre los niveles). Es simple y sirve para
# pilotos de aula, pero en producción conviene construir un diseño
# D-eficiente con paquetes como idefix o AlgDesign para reducir
# varianza de los estimadores MNL.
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
TITULO_ESTUDIO <- "¿Qué valoras al alquilar un departamento en Lima?"
CREDITOS_PIE   <- "Curso 1INT46, FCCSS PUCP, semestre 2026-2"

# ---- 2. Google Sheet de destino (mismo que todos los bloques) ----
SHEET_ID              <- "TU_SHEET_ID"
SHEET_TAB             <- "conjoint_s12"
SERVICE_ACCOUNT_JSON  <- "service-account.json"

gs4_auth(path = SERVICE_ACCOUNT_JSON)

# ---- 3. Texto introductorio antes de las tareas ----
PREGUNTA_INTRO <- paste(
  "Te mostraremos 8 escenarios con 3 opciones de departamento cada uno.",
  "Elige la que preferirías alquilar (o 'Ninguna' si no alquilarías",
  "ninguna de las tres)."
)

# ---- 4. Atributos y niveles del experimento ----
# Cada elemento de la lista es un atributo. El nombre del elemento es
# lo que ve el respondiente. El vector son los niveles posibles.
ATRIBUTOS <- list(
  "Alquiler mensual"               = c("S/ 1500", "S/ 2500", "S/ 3500"),
  "Distrito"                       = c("San Miguel", "Jesús María",
                                       "Surquillo", "Lince"),
  "Metraje"                        = c("50 m²", "75 m²", "100 m²"),
  "Antigüedad y ascensor"          = c("Nuevo con ascensor",
                                       "5-15 años con ascensor",
                                       "Antiguo sin ascensor"),
  "Transporte al trabajo/estudio"  = c("<5 min caminando al metro/metropolitano",
                                       "5-15 min",
                                       ">15 min")
)

# ---- 5. Parámetros del diseño ----
N_TAREAS         <- 8      # cuántas pantallas de elección ve cada persona
N_ALTERNATIVAS   <- 3      # cuántos perfiles por tarea (columnas de la tabla)
INCLUIR_NINGUNA  <- TRUE   # agregar opción de salida "Ninguna"
LABEL_NINGUNA    <- "Ninguna de las opciones"
LABEL_ALTERNATIVA <- "Opción"   # se usa como "Opción A", "Opción B", ...


# =============================================================
# LÓGICA DE GENERACIÓN DE TAREAS Y ENVÍO
# =============================================================

# Convierte "Alquiler mensual" en "alquiler_mensual". Se usa para
# las columnas del Sheet (sin tildes, sin espacios, sin mayúsculas).
snake_case <- function(x) {
  x <- tolower(x)
  # Quitar tildes y dieresis del espanol (versiones minusculas ya).
  x <- chartr("áéíóúñü", "aeiounu", x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

# Genera un perfil: un vector con un nivel por atributo.
generar_perfil <- function(atributos) {
  vapply(atributos, function(niveles) sample(niveles, 1), character(1))
}

# Genera una tarea (matriz atributos x alternativas). Reejecuta si
# dos alternativas de la misma tarea salen idénticas (evitar dominancia
# trivial).
generar_tarea <- function(atributos, n_alt) {
  repeat {
    tarea <- replicate(n_alt, generar_perfil(atributos))
    # tarea es matriz: filas = atributos, columnas = alternativas.
    # Comparar columnas dos a dos: si todas son distintas, salimos.
    if (nrow(unique(t(tarea))) == n_alt) return(tarea)
  }
}

# Genera todas las tareas del respondiente. Devuelve una lista de matrices.
generar_todas_tareas <- function(atributos, n_tareas, n_alt) {
  lapply(seq_len(n_tareas), function(i) generar_tarea(atributos, n_alt))
}

# Hace append al tab SHEET_TAB con todas las filas del respondiente
# (una fila por tarea-alternativa). Devuelve TRUE si funcionó.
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

# Letras para etiquetar alternativas: A, B, C, ...
letras_alt <- function(n) LETTERS[seq_len(n)]

# Construye el HTML de la tabla de perfiles para una tarea.
tabla_tarea <- function(tarea, atributos_nombres) {
  n_alt <- ncol(tarea)
  encabezados <- tags$tr(
    tags$th(""),
    lapply(letras_alt(n_alt), function(l) {
      tags$th(paste(LABEL_ALTERNATIVA, l))
    })
  )
  filas <- lapply(seq_along(atributos_nombres), function(i) {
    tags$tr(
      tags$th(atributos_nombres[i], class = "atributo-nombre"),
      lapply(seq_len(n_alt), function(j) tags$td(tarea[i, j]))
    )
  })
  tags$div(class = "tabla-wrapper",
    tags$table(class = "tabla-dce",
      tags$thead(encabezados),
      tags$tbody(filas)
    )
  )
}

# Opciones del radioButton para una tarea (Opcion A / B / C [+ Ninguna]).
opciones_tarea <- function(n_alt) {
  base <- setNames(as.character(seq_len(n_alt)),
                   paste(LABEL_ALTERNATIVA, letras_alt(n_alt)))
  if (INCLUIR_NINGUNA) {
    base <- c(base, setNames("ninguna", LABEL_NINGUNA))
  }
  base
}


# =============================================================
# INTERFAZ (UI)
# =============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { max-width: 780px; margin: auto; padding: 20px;
             font-family: -apple-system, sans-serif;
             color: #14181D; }
      h2 { color: #1E4266; }
      .btn-primary { background: #1E4266; border-color: #1E4266; }
      .radio-inline { margin-right: 18px; }
      #pregunta-intro {
        background: #EAEDEE; padding: 20px;
        border-left: 4px solid #1E4266;
        font-size: 1.05rem;
      }
      .contador-tarea {
        color: #5A6472; font-size: 0.95rem;
        margin-bottom: 8px;
      }
      /* Scroll horizontal en pantallas angostas */
      .tabla-wrapper { overflow-x: auto; margin: 12px 0 18px 0; }
      .tabla-dce {
        border-collapse: collapse; width: 100%;
        min-width: 480px;
        border: 1px solid #EAEDEE;
      }
      .tabla-dce th, .tabla-dce td {
        border: 1px solid #EAEDEE;
        padding: 10px 12px;
        text-align: center;
        vertical-align: middle;
      }
      .tabla-dce thead th {
        background: #EAEDEE; color: #14181D;
        font-weight: 600;
      }
      .tabla-dce th.atributo-nombre {
        background: #F6F7F8; text-align: left;
        color: #5A6472; font-weight: 500;
      }
      .aviso-error {
        color: #8B2E1F; font-weight: 500; margin-top: 8px;
      }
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
  # Las tareas se generan UNA VEZ al iniciar la sesión, para que el
  # respondiente vea siempre los mismos perfiles aunque la pantalla se vuelva a dibujar.
  estado <- reactiveValues(
    pantalla       = "consentimiento",
    momento_inicio = Sys.time(),
    inicio_tarea   = NULL,           # timestamp al abrir la tarea actual
    tarea_actual   = 1L,             # índice de la tarea que se muestra
    tareas         = NULL,           # lista de matrices (atr x alt)
    elecciones     = NULL,           # vector con la elección de cada tarea
    tiempos        = NULL,           # segundos por tarea
    id_sesion      = paste0("s_",
                            format(Sys.time(), "%Y%m%d_%H%M%S"),
                            "_",
                            paste(sample(c(letters, 0:9), 10, replace = TRUE),
                                  collapse = "")),
    enviado_ok     = FALSE
  )

  # Inicializar tareas y contenedores una vez al arrancar la sesión.
  observe({
    if (is.null(estado$tareas)) {
      estado$tareas     <- generar_todas_tareas(ATRIBUTOS,
                                                N_TAREAS,
                                                N_ALTERNATIVAS)
      estado$elecciones <- rep(NA_character_, N_TAREAS)
      estado$tiempos    <- rep(NA_integer_, N_TAREAS)
    }
  })

  atributos_nombres <- names(ATRIBUTOS)

  # ---- Renderizar la pantalla actual ----
  output$pantalla_actual <- renderUI({
    switch(estado$pantalla,
      "consentimiento" = pantalla_consentimiento(),
      "instrucciones"  = pantalla_instrucciones(),
      "tarea"          = pantalla_tarea(estado$tarea_actual),
      "demograficos"   = pantalla_demograficos(),
      "gracias"        = pantalla_gracias(estado$enviado_ok)
    )
  })

  # ---- Pantalla 1: consentimiento informado ----
  pantalla_consentimiento <- function() {
    tagList(
      h2("Consentimiento informado"),
      p("Estás por participar en un estudio breve sobre ", strong("qué valoras al alquilar un departamento en Lima"), " realizado como parte del curso 1INT46 (Taller de Herramientas Cuantitativas para el Análisis Social 2) de la Facultad de Ciencias Sociales de la Pontificia Universidad Católica del Perú. La actividad forma parte del material del curso."),
      p(strong("En qué consiste."), " Vas a ver una serie de escenarios en los que tendrás que elegir entre varias opciones de departamento. Toma aproximadamente entre 4 y 6 minutos. No hay respuestas correctas ni incorrectas; nos interesa tu preferencia personal."),
      p(strong("Participación voluntaria."), " Tu participación es enteramente voluntaria. Puedes dejar de participar en cualquier momento cerrando esta ventana, sin necesidad de dar explicaciones y sin ninguna consecuencia."),
      p(strong("Anonimato y manejo de datos."), " No te vamos a pedir tu nombre, correo, teléfono ni ningún dato que permita identificarte. A cada sesión se le asigna un código aleatorio solo para efectos de procesamiento. Las respuestas se guardan en una hoja de cálculo privada del grupo de trabajo y se usan exclusivamente para el análisis del curso, siempre en forma agregada. No se comparten respuestas individuales con terceros."),
      p(strong("Riesgos y beneficios."), " Los riesgos son mínimos, similares a los de responder cualquier encuesta cotidiana. No hay compensación económica; tu aporte contribuye al aprendizaje metodológico de los estudiantes."),
      p(strong("Requisitos y contacto."), " Para participar debes ser mayor de 18 años. Si tienes preguntas sobre el estudio, escribe al docente del curso a ", tags$a(href = "mailto:jose.mendozas@pucp.edu.pe", "jose.mendozas@pucp.edu.pe"), "."),
      p(em("Al hacer click en \"Acepto y continúo\" confirmas que eres mayor de 18 años, has leído esta información y aceptas participar voluntariamente.")),
      actionButton("btn_consentir", "Acepto y continúo", class = "btn-primary")
    )
  }

  # ---- Pantalla 2: instrucciones + tarea de práctica ----
  pantalla_instrucciones <- function() {
    # Generamos una tarea de práctica al vuelo, distinta a las reales.
    tarea_practica <- generar_tarea(ATRIBUTOS, N_ALTERNATIVAS)
    tagList(
      h2("Instrucciones"),
      div(id = "pregunta-intro", PREGUNTA_INTRO),
      br(),
      p(strong("Ejemplo (no se guarda):"),
        " así se ve una pantalla de elección. Marca cualquier opción para familiarizarte."),
      tabla_tarea(tarea_practica, atributos_nombres),
      radioButtons("practica", NULL,
                   choices = opciones_tarea(N_ALTERNATIVAS),
                   selected = character(0),
                   inline  = TRUE),
      br(),
      actionButton("btn_empezar", "Empezar", class = "btn-primary")
    )
  }

  # ---- Pantalla 3: tarea t de N_TAREAS ----
  pantalla_tarea <- function(t) {
    # Registrar cuándo se abre la tarea, para medir tiempo.
    isolate({
      if (is.null(estado$inicio_tarea)) estado$inicio_tarea <- Sys.time()
    })
    tarea <- estado$tareas[[t]]
    seleccion_previa <- estado$elecciones[t]
    tagList(
      div(class = "contador-tarea",
          sprintf("Tarea %d de %d", t, N_TAREAS)),
      h2("¿Cuál prefieres?"),
      tabla_tarea(tarea, atributos_nombres),
      radioButtons("eleccion", NULL,
                   choices  = opciones_tarea(N_ALTERNATIVAS),
                   selected = if (is.na(seleccion_previa)) character(0)
                              else seleccion_previa,
                   inline   = TRUE),
      actionButton("btn_siguiente_tarea",
                   if (t == N_TAREAS) "Continuar" else "Siguiente",
                   class = "btn-primary")
    )
  }

  # ---- Pantalla 4: demográficos ----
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
        p("Tus respuestas no pudieron enviarse. Por favor avísale al docente del curso."),
        p("(Código de error: envío a base de datos fallido.)")
      )
    }
  }

  # ---- Transiciones ----
  observeEvent(input$btn_consentir, {
    estado$pantalla <- "instrucciones"
  })

  observeEvent(input$btn_empezar, {
    # La práctica no se valida ni guarda: es solo para que vean el formato.
    estado$pantalla     <- "tarea"
    estado$tarea_actual <- 1L
    estado$inicio_tarea <- Sys.time()
  })

  observeEvent(input$btn_siguiente_tarea, {
    # Ignorar un doble clic: el segundo llega antes de que se dibuje la
    # tarea siguiente y la registraría con la elección anterior.
    if (estado$pantalla != "tarea" ||
        difftime(Sys.time(), estado$inicio_tarea, units = "secs") < 1) return()
    if (is.null(input$eleccion) || input$eleccion == "") {
      showNotification("Por favor selecciona una opción antes de continuar.",
                       type = "warning")
      return()
    }
    t <- estado$tarea_actual
    estado$elecciones[t] <- input$eleccion
    estado$tiempos[t]    <- as.integer(
      difftime(Sys.time(), estado$inicio_tarea, units = "secs"))

    if (t < N_TAREAS) {
      estado$tarea_actual <- t + 1L
      estado$inicio_tarea <- Sys.time()
    } else {
      estado$pantalla <- "demograficos"
    }
  })

  observeEvent(input$btn_enviar, {
    # Ignorar un segundo clic en "Enviar": evita guardar dos veces
    if (estado$pantalla != "demograficos") return()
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

    # ---- Construir el tibble en formato long ----
    # Una fila por respondiente-tarea-alternativa. Si INCLUIR_NINGUNA,
    # también agregamos una fila "ninguna" por tarea (con niveles vacíos),
    # con elegida=1 si fue lo que marcó el respondiente.
    cols_atributos <- snake_case(atributos_nombres)
    ts_envio <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    filas <- list()
    for (t in seq_len(N_TAREAS)) {
      tarea <- estado$tareas[[t]]
      eleccion_t <- estado$elecciones[t]
      tiempo_t   <- estado$tiempos[t]

      # Filas de las J alternativas
      for (j in seq_len(N_ALTERNATIVAS)) {
        fila <- list(
          timestamp        = ts_envio,
          session_id       = estado$id_sesion,
          tarea            = t,
          alternativa      = as.character(j)
        )
        for (a in seq_along(atributos_nombres)) {
          fila[[cols_atributos[a]]] <- tarea[a, j]
        }
        fila$elegida          <- as.integer(eleccion_t == as.character(j))
        fila$tiempo_tarea_seg <- tiempo_t
        fila$edad             <- input$edad
        fila$genero           <- input$genero
        fila$educacion        <- input$educacion
        fila$region           <- input$region
        filas[[length(filas) + 1L]] <- fila
      }

      # Fila para "Ninguna", si está activada
      if (INCLUIR_NINGUNA) {
        fila <- list(
          timestamp        = ts_envio,
          session_id       = estado$id_sesion,
          tarea            = t,
          alternativa      = "ninguna"
        )
        for (a in seq_along(atributos_nombres)) {
          fila[[cols_atributos[a]]] <- ""
        }
        fila$elegida          <- as.integer(eleccion_t == "ninguna")
        fila$tiempo_tarea_seg <- tiempo_t
        fila$edad             <- input$edad
        fila$genero           <- input$genero
        fila$educacion        <- input$educacion
        fila$region           <- input$region
        filas[[length(filas) + 1L]] <- fila
      }
    }

    # Convertir lista de listas a tibble (una fila por elemento).
    df_filas <- bind_rows(lapply(filas, as_tibble))

    ok <- enviar_a_sheets(df_filas)
    estado$enviado_ok <- ok
    estado$pantalla   <- "gracias"
  })
}


# =============================================================
# LANZAMIENTO
# =============================================================
shinyApp(ui = ui, server = server)
