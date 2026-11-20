# =============================================================
# PD5 - Curso 1INT46 - Bloque VI - Semanas 12 y 13
# Genera la base simulada de la PD5: pd5-datos-simulados.xlsx
#
# 300 egresados, 8 tareas, 2 ofertas de trabajo por tarea, 5 atributos.
# Incluye respuestas problemáticas (rápidas, por posición, incompletas,
# duplicadas) para practicar la limpieza.
# Solo hay que correrlo si se quiere volver a crear la base.
# =============================================================

library(dplyr)
library(writexl)
set.seed(1946)       # para que todos obtengan la misma base


# ---- 1. Parámetros -------------------------------------------

N <- 300; T_tareas <- 8; J <- 2

# Atributos y niveles. El primer nivel de cada uno es la referencia.
niveles <- list(
  sueldo       = c(2500, 3000, 3500, 4000),          # soles al mes
  contrato     = c("Honorarios", "Planilla"),
  modalidad    = c("Presencial", "Híbrido", "Remoto"),
  sector       = c("Estado", "Privado", "ONG"),
  capacitacion = c("No", "Sí")
)

# Valoraciones verdaderas (en un estudio real no se conocen).
# Sueldo: por cada 1000 soles. Las demás: frente al nivel de referencia.
beta_verdadero <- c(sueldo_mil = 0.90, planilla = 0.80, hibrido = 0.50,
                    remoto = 0.30, privado = 0.20, ong = -0.20,
                    capacitacion = 0.40)


# ---- 2. Diseño -----------------------------------------------

# Aleatorización completa: cada oferta toma un nivel al azar de cada
# atributo; las dos ofertas de una tarea no pueden ser idénticas.
# Es el mismo algoritmo de la app del experimento en vivo.
generar_tarea <- function() {
  repeat {
    t <- as.data.frame(lapply(niveles, function(x) sample(x, J, replace = TRUE)))
    if (nrow(distinct(t)) == J) return(t)
  }
}


# ---- 3. Simulación de respuestas -----------------------------

# Columnas del modelo: una por valoración
codificar <- function(d) {
  d %>% mutate(sueldo_mil = sueldo / 1000,
               planilla = as.integer(contrato == "Planilla"),
               hibrido  = as.integer(modalidad == "Híbrido"),
               remoto   = as.integer(modalidad == "Remoto"),
               privado  = as.integer(sector == "Privado"),
               ong      = as.integer(sector == "ONG"),
               capacitacion_si = as.integer(capacitacion == "Sí"))
}
X_cols <- c("sueldo_mil", "planilla", "hibrido", "remoto", "privado", "ong", "capacitacion_si")

# Tipos de persona: válida, demasiado rápida (al azar), por posición
tipo <- sample(c("valido", "rapido", "posicion"), N, replace = TRUE,
               prob = c(0.90, 0.05, 0.05))

simular_persona <- function(n) {
  beta_n <- beta_verdadero + rnorm(length(beta_verdadero), 0, 0.3)   # preferencias propias
  do.call(rbind, lapply(seq_len(T_tareas), function(t) {
    d <- codificar(generar_tarea())
    if (tipo[n] == "valido") {
      u <- as.matrix(d[, X_cols]) %*% beta_n - log(-log(runif(J)))   # utilidad + error
      elegida <- which.max(u); tiempo <- round(rlnorm(1, log(15), 0.4))
    } else if (tipo[n] == "rapido") {
      elegida <- sample(J, 1); tiempo <- sample(1:2, 1)
    } else {
      elegida <- 1; tiempo <- round(rlnorm(1, log(6), 0.3))          # siempre la oferta A
    }
    data.frame(session_id = sprintf("s%03d", n), tarea = t, alternativa = 1:J,
               d[, names(niveles)], elegida = as.integer(1:J == elegida),
               tiempo_tarea_seg = tiempo)
  }))
}
base <- do.call(rbind, lapply(seq_len(N), simular_persona))

# 2% abandona tras la tarea 4; 2% envía dos veces
abandonan <- sample(unique(base$session_id), round(0.02 * N))
base <- base %>% filter(!(session_id %in% abandonan & tarea > 4))
duplican <- sample(unique(base$session_id), round(0.02 * N))
base <- bind_rows(base, base %>% filter(session_id %in% duplican))

# La base: una fila por oferta (2 por tarea), mismo formato que la app
write_xlsx(base, "pd5-datos-simulados.xlsx")
table(tipo)    # tipos simulados (en un estudio real no se conocen)
