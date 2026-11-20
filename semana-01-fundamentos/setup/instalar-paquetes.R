# =============================================================
# Instalación de paquetes R - Laboratorio PUCP
# Curso 1INT46 - semestre 2026-2
# Docente: José Antonio Mendoza Sánchez
#
# Uso (equipo de Soporte / Cómputo PUCP):
#   1. Abrir R o RStudio con la sesión del usuario destinatario.
#   2. Correr este script completo.
#   3. Duración estimada: 20-40 minutos por computadora
#      (menos si hay mirror local de CRAN).
#
# El script instala en la biblioteca del usuario (no requiere admin).
# =============================================================

message("Instalación de paquetes R - Curso 1INT46 PUCP 2026-2")
message("Iniciando...")

# ---- Verificar versión de R ---------------------------------
r_version <- getRversion()
message(sprintf("Versión de R detectada: %s", r_version))

if (r_version < "4.2.0") {
  stop("Se requiere R >= 4.2.0. Actualizar R antes de continuar.")
}

if (r_version >= "4.4.0") {
  message("Versión de R OK (4.4+, óptima para el curso).")
} else {
  message("Versión de R aceptable (>=4.2). Se recomienda actualizar a 4.4.x.")
}


# ---- Configurar repositorio CRAN ----------------------------
options(repos = c(CRAN = "https://cloud.r-project.org"))


# ---- Paquetes del curso -------------------------------------
paquetes <- c(
  # --- Núcleo (usados en todos los bloques) ---
  "dplyr", "tidyr", "ggplot2", "broom", "knitr", "purrr", "tibble",

  # --- Modelos y econometría ---
  "survival", "msm", "lmtest", "sandwich", "AER", "boot",

  # --- Preguntas sensibles (bloque 3) ---
  "list",

  # --- Conjoint y DCE (bloques 5-7) ---
  "cregg", "marginaleffects", "mlogit", "nnet",

  # --- Shiny + deploy (bloques 2, 4, 6, TG1, TG2) ---
  "shiny", "shinyjs", "DT", "rsconnect", "httr", "jsonlite",

  # --- Reportes y utilidades ---
  "rmarkdown", "here", "janitor"
)


# ---- Instalación --------------------------------------------
message(sprintf("Verificando %d paquetes...", length(paquetes)))

faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(faltantes) == 0) {
  message("Todos los paquetes ya están instalados. Nada que hacer.")
} else {
  message(sprintf("Faltan %d paquetes. Instalando...", length(faltantes)))
  message(sprintf("Paquetes a instalar: %s", paste(faltantes, collapse = ", ")))

  install.packages(faltantes)

  # Verificar instalación
  aun_faltan <- setdiff(paquetes, rownames(installed.packages()))
  if (length(aun_faltan) > 0) {
    warning(sprintf("Los siguientes paquetes no se pudieron instalar: %s",
                    paste(aun_faltan, collapse = ", ")))
    message("Puede ser necesario instalar Rtools (Windows) o dependencias del sistema.")
  } else {
    message("Todos los paquetes se instalaron correctamente.")
  }
}


# ---- Verificación funcional (opcional) ----------------------
message("Ejecutando verificación funcional (smoke test)...")

tryCatch({
  suppressPackageStartupMessages({
    library(dplyr)
    library(survival)
    library(shiny)
    library(rsconnect)
  })

  # Smoke test mínimo
  set.seed(1946)
  test_data <- data.frame(
    x = rnorm(100),
    y = rnorm(100),
    strata = rep(1:20, each = 5),
    elegida = rep(c(1, 0, 0, 0, 0), 20)
  )
  m <- clogit(elegida ~ x + y + strata(strata), data = test_data)

  message("Smoke test OK: paquetes cargan y clogit corre.")
  message("Setup completo.")
}, error = function(e) {
  message(sprintf("Error en smoke test: %s", conditionMessage(e)))
  message("Revisar instalación de survival, dplyr, shiny o rsconnect.")
})

message("=============================================")
message("Fin del script de instalación.")
message("=============================================")
