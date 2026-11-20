# =============================================================
# Simulador de respuestas para el experimento vivo endorsement
# =============================================================
#
# Genera N respuestas con el mismo modelo del ejercicio docente
# (endorsement-script.R): apoyo Likert 1-7 con efecto tau del
# endoso e interaccion tratamiento x ideologia.
#
# (a) Escribe xlsx local que consume analisis-endorsement.R.
# (b) Opcional: inyecta al Sheet real via service account.
# Luego source(analisis-endorsement.R) para validar el pipeline end-to-end.
# =============================================================


# ---- Parametros editables -----------------------------------

N          <- 200          # respondientes simulados
mu_0       <- 3.5          # apoyo base (control)
tau        <- 0.5          # efecto promedio del endoso
beta_ideo  <- 0.3          # efecto marginal de ideologia
beta_int   <- 0.4          # interaccion trat x ideo
sigma      <- 1.2          # ruido
INYECTAR   <- FALSE        # TRUE = escribe al Sheet real
CORRER_ANALISIS <- TRUE    # source(analisis-endorsement.R) al final

CARPETA <- "."

RUTA_LOCAL_XLSX <- "Experimento_1.xlsx"
RUTA_ANALISIS   <- file.path(CARPETA, "analisis-endorsement.R")

SHEET_ID             <- "TU_SHEET_ID"
SHEET_TAB            <- "endorsement_s4"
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

ideologia <- sample(1:7, N, replace = TRUE)   # 1..7
ideologia_centrada <- ideologia - 4            # -3..+3

tratamiento <- sample(c(0, 1), N, replace = TRUE)

apoyo_raw <- mu_0 +
  tau       * tratamiento +
  beta_ideo * ideologia_centrada +
  beta_int  * tratamiento * ideologia_centrada +
  rnorm(N, 0, sigma)
apoyo <- pmax(1L, pmin(7L, as.integer(round(apoyo_raw))))

# Manipulation check: 85% correcto
error_recall <- rbinom(N, 1, 0.15)
check_visto  <- ifelse(error_recall == 1,
                       1L - tratamiento, tratamiento)
# 3% "no lo recuerdo" (NA)
check_visto[sample(N, round(0.03 * N))] <- NA

datos <- tibble(
  timestamp   = format(t0 + seq_len(N) * 30, "%Y-%m-%d %H:%M:%S"),
  session_id  = sprintf("s_%d_%06d",
                        as.integer(t0) + seq_len(N) * 30,
                        sample.int(1e6, N)),
  tratamiento = as.integer(tratamiento),
  brazo       = if_else(tratamiento == 1, "Con endoso MEF",
                        "Sin endoso"),
  ideologia   = as.integer(ideologia),
  apoyo       = as.integer(apoyo),
  check_visto = as.integer(check_visto)
)

cat(sprintf("Simuladas %d filas (control=%d, tratamiento=%d)\n",
            N, sum(datos$tratamiento == 0),
            sum(datos$tratamiento == 1)))
cat(sprintf("ATE real simulado: %.3f\n", tau))
cat(sprintf("ATE aritmetico ex post: %.3f\n\n",
            mean(datos$apoyo[datos$tratamiento == 1]) -
            mean(datos$apoyo[datos$tratamiento == 0])))


# ---- Salida (a) xlsx local ----------------------------------

write_xlsx(list(endorsement_s4 = datos), RUTA_LOCAL_XLSX)
cat("Escrito xlsx local:", RUTA_LOCAL_XLSX, "\n\n")


# ---- Salida (b) inyectar al Sheet real (opcional) -----------

if (isTRUE(INYECTAR)) {
  if (!file.exists(SERVICE_ACCOUNT_JSON)) {
    warning("No encuentro service-account.json; salteando inyeccion.")
  } else {
    gs4_auth(path = SERVICE_ACCOUNT_JSON)
    sheet_append(SHEET_ID, datos, sheet = SHEET_TAB)
    cat("Inyectadas", N, "filas al Sheet '", SHEET_TAB, "'.\n\n",
        sep = "")
  }
}


# ---- Correr analisis-endorsement.R end-to-end ---------------------------

if (isTRUE(CORRER_ANALISIS)) {
  cat("=== Ejecutando analisis-endorsement.R sobre las simuladas ===\n\n")
  source(RUTA_ANALISIS, echo = FALSE)
}
