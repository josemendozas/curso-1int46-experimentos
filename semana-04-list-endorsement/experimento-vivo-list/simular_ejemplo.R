# =============================================================
# Simulador de respuestas para probar el pipeline sem 4
# =============================================================
#
# Genera N respuestas coherentes con el modelo latente del list
# experiment. Puede:
#   (a) escribir el xlsx local que consume analisis-list.R, o
#   (b) inyectar las filas directo al Sheet 'semana04' via el
#       service account (util para probar el pipeline end-to-end
#       antes de la clase).
#
# Por defecto hace (a) y ademas ejecuta analisis-list.R con source()
# para validar que todo el pipeline corre limpio.
# =============================================================


# ---- Parametros editables -----------------------------------

N          <- 200          # respondientes simulados
J          <- 4            # items no sensibles
prob_ns    <- c(0.40, 0.55, 0.65, 0.45)  # prevalencias marginales
prev_true  <- 0.30         # prevalencia real del item sensible
INYECTAR   <- FALSE        # TRUE = escribe al Sheet real
CORRER_ANALISIS <- TRUE    # source() del analisis-list.R al final

CARPETA <- "."

# Rutas
RUTA_LOCAL_XLSX <- "Experimento_1.xlsx"
RUTA_ANALISIS   <- file.path(CARPETA, "analisis-list.R")

# Backend (para modo INYECTAR)
SHEET_ID             <- "TU_SHEET_ID"
SHEET_TAB            <- "semana04"
SERVICE_ACCOUNT_JSON <- file.path(CARPETA, "service-account.json")


# ---- Librerias ----------------------------------------------

pkgs <- c("dplyr", "tibble", "writexl", "googlesheets4")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tibble)
library(writexl)
library(googlesheets4)

set.seed(20260910)


# ---- Simulacion ---------------------------------------------

t0 <- as.POSIXct("2026-09-10 18:20:00")

# Covariable simulada extra (para demostrar ictreg con covariables
# en el analisis exhaustivo). Se guarda como columna extra en el
# xlsx local; el app.R real no la captura, asi que en clase esta
# columna vendra vacia y el analisis-list.R hace fallback a simular
# una interna.
sexo_sim <- rbinom(N, 1, 0.5)

# Aleatorizacion 50/50
tratamiento <- sample(c(0, 1), N, replace = TRUE)

# Simular los J items no sensibles como Bernoullis independientes
ns_mat <- sapply(prob_ns, function(p) rbinom(N, 1, p))
colnames(ns_mat) <- paste0("ns_", seq_len(J))
count_ns <- rowSums(ns_mat)

# Item sensible latente (solo aporta en el brazo tratamiento)
sensible_lat <- rbinom(N, 1, prev_true)
n_items      <- count_ns + tratamiento * sensible_lat

datos <- tibble(
  timestamp   = format(t0 + seq_len(N) * 30, "%Y-%m-%d %H:%M:%S"),
  session_id  = sprintf("s_%d_%06d",
                        as.integer(t0) + seq_len(N) * 30,
                        sample.int(1e6, N)),
  tratamiento = as.integer(tratamiento),
  brazo       = if_else(tratamiento == 1, "Tratamiento", "Control"),
  n_items     = as.integer(n_items),
  sexo_sim    = as.integer(sexo_sim)
)

cat(sprintf("Simuladas %d filas (control=%d, tratamiento=%d)\n",
            N, sum(datos$tratamiento == 0),
            sum(datos$tratamiento == 1)))
cat(sprintf("Prevalencia real simulada: %.3f\n", prev_true))
cat(sprintf("Prevalencia aritmetica ex post: %.3f\n\n",
            mean(datos$n_items[datos$tratamiento == 1]) -
            mean(datos$n_items[datos$tratamiento == 0])))


# ---- Salida (a) xlsx local ----------------------------------

# Se escribe con hoja 'semana04' para que analisis-list.R lo lea igual
# que la descarga real del Sheet.
write_xlsx(list(semana04 = datos), RUTA_LOCAL_XLSX)
cat("Escrito xlsx local:", RUTA_LOCAL_XLSX, "\n\n")


# ---- Salida (b) inyectar al Sheet real (opcional) -----------

if (isTRUE(INYECTAR)) {
  if (!file.exists(SERVICE_ACCOUNT_JSON)) {
    warning("No encuentro service-account.json en ", CARPETA,
            "; salteando inyeccion al Sheet.")
  } else {
    gs4_auth(path = SERVICE_ACCOUNT_JSON)
    filas_para_sheet <- datos %>%
      select(timestamp, session_id, tratamiento, brazo, n_items)
    sheet_append(SHEET_ID, filas_para_sheet, sheet = SHEET_TAB)
    cat("Inyectadas", N, "filas al Sheet '", SHEET_TAB, "'.\n\n",
        sep = "")
  }
}


# ---- Correr analisis-list.R end-to-end ---------------------------

if (isTRUE(CORRER_ANALISIS)) {
  cat("=== Ejecutando analisis-list.R sobre las simuladas ===\n\n")
  source(RUTA_ANALISIS, echo = FALSE)
}
