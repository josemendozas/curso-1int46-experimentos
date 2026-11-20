# =============================================================
# Base simulada con el formato del experimento en vivo (sem 10)
# Curso 1INT46 - Bloque V - Semana 11
#
# Genera maxdiff-s10-simulado.csv con las mismas 15 columnas del
# Google Sheet (tab maxdiff_s10). Sirve para probar el análisis
# antes de tener datos reales, o para completarlo si en clase hay
# pocas respuestas.
#
# Estructura de la simulación:
#   - 2 segmentos latentes: "seguridad" (60%) prioriza sueldo,
#     estabilidad y beneficios; "proposito" (40%) prioriza impacto
#     social, aprendizaje y cultura. Las mujeres tienen algo más de
#     probabilidad de estar en "proposito".
#   - Heterogeneidad individual dentro de cada segmento (DE = 0.4).
#   - Diferencia de escala: el segmento "proposito" responde con
#     menos ruido (escala 1.3 frente a 1).
#   - Imprescindibles: ítems cuya utilidad individual supera un
#     umbral personal.
#   - Problemáticos: 6% al azar, 4% demasiado rápidos, 3% por
#     posición, 3% incompletos, 2% duplicados.
# =============================================================

library(dplyr)
set.seed(2026)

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
K <- 12; k <- 4; T_tareas <- 9; N <- 250

mu_seg <- list(
  seguridad = c(1.4, 0.9, 0.2, 0.1, 0.3, 0.6, -0.3, -0.9, -0.2, 0.0, 1.1, -0.2),
  proposito = c(0.3, -0.2, 0.4, 0.3, 1.0, 0.5, 0.4, 1.2, -0.6, 0.9, -0.1, -0.3)
)
mu_seg <- lapply(mu_seg, function(m) m - mean(m))
escala_seg <- c(seguridad = 1, proposito = 1.3)

generar_diseno <- function(n_items, n_tareas, k_por_tarea) {
  r <- n_tareas * k_por_tarea / n_items
  tareas <- unlist(lapply(seq_len(r), function(v) {
    barajada <- sample(seq_len(n_items))
    split(barajada, rep(seq_len(n_items / k_por_tarea), each = k_por_tarea))
  }), recursive = FALSE)
  unname(tareas[sample(length(tareas))])
}

elegir_maxdiff <- function(tarea, u) {
  pares <- expand.grid(i = tarea, j = tarea)
  pares <- pares[pares$i != pares$j, ]
  pr <- exp(u[pares$i] - u[pares$j])
  e <- pares[sample(nrow(pares), 1, prob = pr / sum(pr)), ]
  c(e$i, e$j)
}

genero <- sample(c("Mujer", "Hombre", "No binario", "Prefiero no responder"),
                 N, replace = TRUE, prob = c(0.52, 0.44, 0.02, 0.02))
segmento <- ifelse(runif(N) < ifelse(genero == "Mujer", 0.5, 0.3),
                   "proposito", "seguridad")
tipo <- sample(c("valido", "azar", "rapido", "posicion"), N, replace = TRUE,
               prob = c(0.87, 0.06, 0.04, 0.03))
educacion <- sample(c("Superior universitaria (bachillerato)", "Superior técnica",
                      "Posgrado (maestría o doctorado)"),
                    N, replace = TRUE, prob = c(0.8, 0.1, 0.1))
region <- sample(c("Lima", "Lima", "Lima", "Arequipa", "Cusco", "Piura", "Junín"),
                 N, replace = TRUE)

filas <- list()
for (n in seq_len(N)) {
  d <- generar_diseno(K, T_tareas, k)
  u <- (mu_seg[[segmento[n]]] + rnorm(K, 0, 0.4)) * escala_seg[[segmento[n]]]
  umbral <- rnorm(1, 0.6, 0.4)
  impres <- ATRIBUTOS[sample(which(u > umbral))]
  if (tipo[n] != "valido") impres <- ATRIBUTOS[sample(K, sample(0:4, 1))]
  sid <- sprintf("s_20261022_%06d", n)
  ts  <- format(as.POSIXct("2026-10-22 18:30:00") + n * 7, "%Y-%m-%d %H:%M:%S")
  for (t in seq_len(T_tareas)) {
    tarea <- d[[t]]
    e <- switch(tipo[n],
                valido   = elegir_maxdiff(tarea, u),
                azar     = sample(tarea, 2),
                rapido   = sample(tarea, 2),
                posicion = c(tarea[1], tarea[k]))
    tiempo <- switch(tipo[n],
                     valido = round(rlnorm(1, log(11), 0.4)),
                     azar = round(rlnorm(1, log(9), 0.4)),
                     rapido = sample(1:2, 1),
                     posicion = round(rlnorm(1, log(5), 0.3)))
    filas[[length(filas) + 1]] <- data.frame(
      timestamp = ts, session_id = sid, tarea = t,
      elegido_mejor = ATRIBUTOS[e[1]], elegido_peor = ATRIBUTOS[e[2]],
      tiempo_tarea_seg = tiempo,
      edad = sample(19:26, 1), genero = genero[n], educacion = educacion[n],
      region = region[n],
      imprescindibles = paste(impres, collapse = " | "),
      item_1 = ATRIBUTOS[tarea[1]], item_2 = ATRIBUTOS[tarea[2]],
      item_3 = ATRIBUTOS[tarea[3]], item_4 = ATRIBUTOS[tarea[4]]
    )
  }
}
base <- bind_rows(filas)
# Una sola edad por persona (la de su primera tarea)
base <- base %>% group_by(session_id) %>% mutate(edad = first(edad)) %>% ungroup()

# Incompletos y duplicados
ids <- unique(base$session_id)
abandonan <- sample(ids, round(0.03 * N))
base <- base %>% filter(!(session_id %in% abandonan & tarea > 4))
duplican <- sample(ids, round(0.02 * N))
base <- bind_rows(base, base %>% filter(session_id %in% duplican))

write.csv(base, "maxdiff-s10-simulado.csv", row.names = FALSE, fileEncoding = "UTF-8")

# Verdad, para evaluar el análisis (no se usa en el análisis mismo)
verdad <- data.frame(session_id = sprintf("s_20261022_%06d", seq_len(N)),
                     segmento, tipo)
verdad$tipo[verdad$session_id %in% abandonan] <- "incompleto"
write.csv(verdad, "maxdiff-s10-simulado-verdad.csv", row.names = FALSE)

cat(sprintf("Base simulada: %d filas, %d personas\n",
            nrow(base), n_distinct(base$session_id)))
