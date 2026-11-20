# =============================================================
# Genera plataformas-s14-simulado.xlsx: respuestas simuladas de la
# app de la semana 14 (mismo formato que la pestaña plataformas_s14).
# No se sube a Paideia: solo produce la base de práctica.
# =============================================================

library(dplyr); library(writexl)
set.seed(1946)

N_PERSONAS <- 40; N_BUSQUEDAS <- 5; N_CATALOGO <- 20; N_LISTA <- 8

# Valoraciones del ranking B (modelo base del conjoint, sem 13)
BETA <- c(alquiler = -1.161, jesus_maria = 0.230, surquillo = 0.221, lince = 0.151,
          m75 = 0.487, m100 = 0.900, antig_5_15 = -0.237, antiguo = -0.798,
          transp_5_15 = -0.211, transp_15 = -0.778)
EFECTO_POSICION <- -0.15   # cada puesto más abajo resta utilidad (sesgo de posición)
P_TOUR <- 0.25             # prob. de hacer clic en el tour en una búsqueda
EFECTO_URGENCIA <- 0.75    # switchback: con aviso de demanda se decide 25% más rápido la 1a vez...
DESGASTE <- 0.6            # ...y el efecto se gasta con cada búsqueda (novedad)
P_HOLDOUT <- 0.2           # holdout: nunca ve el aviso
FRANJAS_T <- sample(0:1, 200, TRUE)                     # condición de cada franja de 30 s
TASAS_ALERTA <- c(0.35, 0.45, 0.60, 0.50)               # bandit: prob. de "sí" de cada texto
alertas <- data.frame(n = rep(0, 4), si = rep(0, 4))

matriz_x <- function(d) cbind(d$alquiler / 1000, d$distrito == "Jesús María", d$distrito == "Surquillo",
                              d$distrito == "Lince", d$metraje == 75, d$metraje == 100,
                              d$antiguedad == "5-15 años con ascensor", d$antiguedad == "Antiguo sin ascensor",
                              d$transporte == "5-15 min", d$transporte == ">15 min") * 1

catalogo <- function() {
  tibble(alquiler = sample(c(1500, 2500, 3500), N_CATALOGO, TRUE),
         distrito = sample(c("San Miguel", "Jesús María", "Surquillo", "Lince"), N_CATALOGO, TRUE),
         metraje = sample(c(50, 75, 100), N_CATALOGO, TRUE),
         antiguedad = sample(c("Nuevo con ascensor", "5-15 años con ascensor", "Antiguo sin ascensor"), N_CATALOGO, TRUE),
         transporte = sample(c("<5 min caminando al metro", "5-15 min", ">15 min"), N_CATALOGO, TRUE)) %>%
    distinct() %>% mutate(id = row_number())
}

team_draft <- function(ra, rb, k) {
  lista <- integer(0); equipo <- character(0)
  while (length(lista) < k) for (e in sample(c("A", "B"))) {
    if (length(lista) >= k) break
    lista <- c(lista, setdiff(if (e == "A") ra else rb, lista)[1]); equipo <- c(equipo, e)
  }
  tibble(id = lista, equipo = equipo, posicion = seq_len(k))
}

filas <- list()
for (i in seq_len(N_PERSONAS)) {
  b_i <- BETA * exp(rnorm(length(BETA), 0, 0.4))           # cada persona valora distinto
  sid <- sprintf("s_sim_%03d", i)
  reloj <- 15 * i                                          # llegan cada 15 segundos
  retraso <- sample(c(0, 1000, 2500), 1)                   # degradación
  holdout <- rbinom(1, 1, P_HOLDOUT)
  facilidad <- min(5, max(1, round(4.2 - 0.5 * retraso / 1000 + rnorm(1, 0, 0.8))))
  sorteo <- rbeta(4, 1 + alertas$si, 1 + alertas$n - alertas$si)   # Thompson
  brazo <- which.max(sorteo); si <- rbinom(1, 1, TASAS_ALERTA[brazo])
  alertas$n[brazo] <- alertas$n[brazo] + 1; alertas$si[brazo] <- alertas$si[brazo] + si
  for (b in seq_len(N_BUSQUEDAS)) {
    franja <- 1 + reloj %/% 30; urgencia <- if (holdout == 1) 0 else FRANJAS_T[franja]
    efecto <- 1 - (1 - EFECTO_URGENCIA) * exp(-DESGASTE * (b - 1))
    tiempo <- round(exp(rnorm(1, log(18), 0.4)) * ifelse(urgencia == 1, efecto, 1), 1)
    reloj <- reloj + tiempo + 2 + retraso / 1000
    cat_b <- catalogo()
    ra <- cat_b$id[order(cat_b$alquiler, runif(nrow(cat_b)))]
    rb <- cat_b$id[order(-(matriz_x(cat_b) %*% BETA))]
    lista <- team_draft(ra, rb, N_LISTA) %>% left_join(cat_b, by = "id")
    u <- matriz_x(lista) %*% b_i + EFECTO_POSICION * lista$posicion
    elegido <- sample(N_LISTA, 1, prob = exp(u) / sum(exp(u)))
    tour <- if (runif(1) < P_TOUR) sample(N_LISTA, 1, prob = exp(-0.3 * (1:N_LISTA))) else 0
    filas[[length(filas) + 1]] <- lista %>% mutate(
      timestamp = "2026-11-19 15:00:00", session_id = sid, busqueda = b,
      elegido = as.integer(posicion == elegido), clic_tour = as.integer(posicion == tour),
      tiempo_seg = tiempo, franja = franja, urgencia = urgencia, retraso_ms = retraso,
      facilidad = facilidad, alerta_texto = brazo, alerta_si = si,
      favorito = rbinom(N_LISTA, 1, ifelse(posicion == elegido, 0.4, 0.08)), holdout = holdout)
  }
}
base <- bind_rows(filas) %>%
  select(timestamp, session_id, busqueda, posicion, equipo, alquiler, distrito,
         metraje, antiguedad, transporte, elegido, clic_tour, tiempo_seg,
         franja, urgencia, retraso_ms, facilidad, alerta_texto, alerta_si, favorito, holdout)
write_xlsx(base, "plataformas-s14-simulado.xlsx")
cat(nrow(base), "filas,", n_distinct(base$session_id), "personas\n")
