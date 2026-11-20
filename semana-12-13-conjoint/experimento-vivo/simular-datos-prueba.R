# =============================================================
# Base simulada con el formato del experimento en vivo (sem 12)
# Curso 1INT46 - Bloque VI - Semana 13
#
# Genera conjoint-s12-simulado.xlsx con las mismas 15 columnas que
# guarda la app (una fila por alternativa: 3 departamentos y
# "ninguna" en cada tarea). Sirve para probar el análisis antes de
# tener datos reales, o para completarlo si hay pocas respuestas.
#
# Estructura de la simulación:
#   - 2 segmentos latentes: "precio" (cuida el alquiler) y
#     "comodidad" (paga más por metraje, edificio nuevo y cercanía).
#     Probabilidad de estar en "comodidad": 0.60 para mujeres y 0.25
#     para el resto.
#   - Variación individual dentro de cada segmento (DE = 0.25).
#   - Problemáticos: 5% demasiado rápidos (al azar), 4% siempre la
#     opción A, 3% siempre "ninguna".
# También guarda conjoint-s12-simulado-verdad.xlsx con el segmento y
# el tipo de cada persona.
# =============================================================

library(dplyr)
library(writexl)
set.seed(2026)

N <- 250; T_TAREAS <- 8; J <- 3

NIVELES <- list(
  alquiler_mensual = c("S/ 1500", "S/ 2500", "S/ 3500"),
  distrito         = c("San Miguel", "Jesús María", "Surquillo", "Lince"),
  metraje          = c("50 m²", "75 m²", "100 m²"),
  antiguedad_y_ascensor = c("Nuevo con ascensor", "5-15 años con ascensor",
                            "Antiguo sin ascensor"),
  transporte_al_trabajo_estudio = c("<5 min caminando al metro/metropolitano",
                                    "5-15 min", ">15 min")
)

# Utilidades verdaderas por segmento (alquiler: por cada 1000 soles)
BETA <- list(
  precio = c(ninguna = -5.6, alquiler = -2.0, jesus_maria = 0.30, surquillo = 0.10,
             lince = 0.20, m75 = 0.40, m100 = 0.70, antig_5_15 = -0.20,
             antiguo = -0.80, transp_5_15 = -0.30, transp_15 = -0.80),
  comodidad = c(ninguna = -2.6, alquiler = -0.5, jesus_maria = 0.30, surquillo = 0.10,
                lince = 0.20, m75 = 0.70, m100 = 1.20, antig_5_15 = -0.40,
                antiguo = -1.40, transp_5_15 = -0.40, transp_15 = -1.00)
)

codificar <- function(d) {
  cbind(ninguna = 0,
        alquiler = as.numeric(gsub("[^0-9]", "", d$alquiler_mensual)) / 1000,
        jesus_maria = d$distrito == "Jesús María", surquillo = d$distrito == "Surquillo",
        lince = d$distrito == "Lince",
        m75 = d$metraje == "75 m²", m100 = d$metraje == "100 m²",
        antig_5_15 = d$antiguedad_y_ascensor == "5-15 años con ascensor",
        antiguo = d$antiguedad_y_ascensor == "Antiguo sin ascensor",
        transp_5_15 = d$transporte_al_trabajo_estudio == "5-15 min",
        transp_15 = d$transporte_al_trabajo_estudio == ">15 min")
}

generar_tarea <- function() {
  repeat {
    t <- as.data.frame(lapply(NIVELES, function(x) sample(x, J, replace = TRUE)))
    if (nrow(distinct(t)) == J) return(t)
  }
}

genero <- sample(c("Mujer", "Hombre", "No binario", "Prefiero no responder"), N,
                 replace = TRUE, prob = c(0.52, 0.42, 0.03, 0.03))
segmento <- ifelse(runif(N) < ifelse(genero == "Mujer", 0.60, 0.25), "comodidad", "precio")
tipo <- sample(c("valido", "rapido", "posicion", "ninguna"), N, replace = TRUE,
               prob = c(0.88, 0.05, 0.04, 0.03))

filas <- list()
for (n in seq_len(N)) {
  beta_n <- BETA[[segmento[n]]] + rnorm(length(BETA[[1]]), 0, 0.25)
  id <- sprintf("s_sim_%03d", n)
  edad <- round(runif(1, 18, 30)); edu <- sample(c("Superior universitaria (bachillerato)",
          "Superior técnica", "Posgrado (maestría o doctorado)"), 1, prob = c(0.8, 0.1, 0.1))
  region <- sample(c("Lima", "Callao", "Arequipa"), 1, prob = c(0.85, 0.1, 0.05))
  for (t in seq_len(T_TAREAS)) {
    d <- generar_tarea()
    X <- rbind(codificar(d), c(1, rep(0, length(beta_n) - 1)))       # 4.ª fila: ninguna
    if (tipo[n] == "valido") {
      u <- as.vector(X %*% beta_n) - log(-log(runif(J + 1)))
      elegida <- which.max(u); tiempo <- round(rlnorm(1, log(18), 0.4))
    } else if (tipo[n] == "rapido") {
      elegida <- sample(J + 1, 1); tiempo <- sample(1:2, 1)
    } else if (tipo[n] == "posicion") {
      elegida <- 1; tiempo <- round(rlnorm(1, log(7), 0.3))
    } else {
      elegida <- J + 1; tiempo <- round(rlnorm(1, log(6), 0.3))
    }
    d_out <- rbind(d, setNames(as.list(rep("", length(NIVELES))), names(NIVELES)))
    filas[[length(filas) + 1]] <- data.frame(
      timestamp = format(as.POSIXct("2026-11-07 10:00:00") + n * 30, "%Y-%m-%d %H:%M:%S"),
      session_id = id, tarea = t, alternativa = c(as.character(1:J), "ninguna"),
      d_out, elegida = as.integer(seq_len(J + 1) == elegida),
      tiempo_tarea_seg = tiempo, edad = edad, genero = genero[n],
      educacion = edu, region = region, check.names = FALSE)
  }
}
base <- bind_rows(filas)

write_xlsx(base, "conjoint-s12-simulado.xlsx")
write_xlsx(data.frame(session_id = sprintf("s_sim_%03d", 1:N), segmento, tipo),
           "conjoint-s12-simulado-verdad.xlsx")
cat(sprintf("Base: %d filas, %d personas; ninguna elegida en %.1f%% de las tareas\n",
            nrow(base), N, 100 * mean(base$elegida[base$alternativa == "ninguna"])))
