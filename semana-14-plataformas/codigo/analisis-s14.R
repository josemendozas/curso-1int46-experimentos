# =============================================================
# Análisis sem 14: diseños experimentales de plataformas digitales
# Curso 1INT46 - Bloque VII - Semana 14 - FCCSS PUCP 2026-2
#
# Datos: plataformas-s14-simulado.xlsx en esta misma carpeta (40
# personas, mismo formato que el experimento en vivo: una fila por
# aviso mostrado, 8 por búsqueda, 5 búsquedas por persona).
#
# Estructura:
#   0. Paquetes y configuración
#   1. Datos
#   2. Interleaving: ¿qué ranking gana?
#   3. Puerta pintada: ¿cuántos quieren el tour 360°?
#   4. Switchback: mercado con choferes compartidos (simulación)
#   5. Holdout: efecto novedad (simulación)
#   6. Bandit: cuatro mensajes (simulación)
#   7. Habita en vivo: switchback, degradación, bandit y holdout con sus datos
#
# Las secciones 4 a 6 son simulaciones: no usan los datos de la página.
# =============================================================


# ---- 0. Paquetes y configuración ----------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing, repos = "https://cran.r-project.org")
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
})
set.seed(1946)

ARCHIVO <- "plataformas-s14-simulado.xlsx"
HOJA <- 1            # con el Excel del experimento en vivo: "plataformas_s14"
R_SIM <- 500         # repeticiones de cada simulación


# ---- 1. Datos -----------------------------------------------

base <- read_excel(ARCHIVO, sheet = HOJA) %>%
  mutate(across(c(busqueda, posicion, alquiler, metraje, elegido, clic_tour, tiempo_seg,
                  franja, urgencia, retraso_ms, facilidad, alerta_texto, alerta_si, favorito, holdout), as.numeric))
cat(sprintf("[datos] %d personas, %d búsquedas\n",
            n_distinct(base$session_id), nrow(distinct(base, session_id, busqueda))))

# Una fila por búsqueda: el aviso elegido y qué ranking lo aportó
elecciones <- base %>% filter(elegido == 1)


# ---- 2. Interleaving: ¿qué ranking gana? --------------------

# A = más barato primero; B = recomendado con el conjoint.
# Gana la búsqueda el ranking que aportó el aviso elegido.
cat("\n=== 2. Interleaving: búsquedas ganadas por cada ranking ===\n")
print(table(elecciones$equipo))
prueba <- binom.test(sum(elecciones$equipo == "B"), nrow(elecciones), p = 0.5)
cat(sprintf("B gana %.1f%% de las búsquedas, IC 95%% [%.1f; %.1f], p = %.4f\n",
            100 * prueba$estimate, 100 * prueba$conf.int[1], 100 * prueba$conf.int[2], prueba$p.value))

# Por persona: las 5 búsquedas de una persona no son independientes,
# así que también se cuenta cuántas personas prefieren B
por_persona <- elecciones %>% group_by(session_id) %>% summarise(prop_b = mean(equipo == "B"))
cat(sprintf("Personas con mayoría de B: %d de %d\n",
            sum(por_persona$prop_b > 0.5), nrow(por_persona)))

# Sesgo de posición: la gente elige más arriba en la lista
cat("\nPosición del aviso elegido (%):\n")
print(round(100 * prop.table(table(elecciones$posicion)), 1))


# ---- 3. Puerta pintada: ¿cuántos quieren el tour 360°? ------

# El botón no existe; cada clic es demanda revelada
tour_persona <- base %>% group_by(session_id) %>% summarise(clic = any(clic_tour == 1))
p_tour <- binom.test(sum(tour_persona$clic), nrow(tour_persona))
cat(sprintf("\n=== 3. Puerta pintada: %.1f%% de las personas hizo clic en el tour, IC 95%% [%.1f; %.1f] ===\n",
            100 * p_tour$estimate, 100 * p_tour$conf.int[1], 100 * p_tour$conf.int[2]))


# ---- 4. Switchback: mercado con choferes compartidos --------

# 60 franjas de 30 minutos; en cada una llegan 200 usuarios y hay
# 66 choferes. Un descuento sube la intención de pedir de 30% a 36%.
# Si piden más de 66, se atienden 66 al azar. Resultado: % de
# usuarios con pedido atendido.
N_USU <- 200; CHOFERES <- 66; P_C <- 0.30; P_T <- 0.36; FRANJAS <- 60
atender <- function(quiere) {                             # reparte los choferes al azar
  pide <- which(quiere); if (length(pide) > CHOFERES) pide <- sample(pide, CHOFERES)
  atendido <- rep(FALSE, length(quiere)); atendido[pide] <- TRUE; atendido
}
un_mercado <- function() {
  # Efecto verdadero: todos con descuento frente a nadie con descuento
  verdad <- mean(replicate(FRANJAS, mean(atender(runif(N_USU) < P_T)))) -
            mean(replicate(FRANJAS, mean(atender(runif(N_USU) < P_C))))
  # A/B por usuario: en cada franja, mitad tratados y mitad control
  ab <- replicate(FRANJAS, {
    t <- rep(c(TRUE, FALSE), N_USU / 2); a <- atender(runif(N_USU) < ifelse(t, P_T, P_C))
    mean(a[t]) - mean(a[!t])
  })
  # Switchback: se sortea cada franja entera a descuento o sin descuento
  franja_t <- sample(rep(c(TRUE, FALSE), FRANJAS / 2))
  resultado <- sapply(franja_t, function(t) mean(atender(runif(N_USU) < ifelse(t, P_T, P_C))))
  c(verdad = verdad, ab = mean(ab), switchback = mean(resultado[franja_t]) - mean(resultado[!franja_t]))
}
sw <- t(replicate(R_SIM, un_mercado()))
cat("\n=== 4. Switchback: efecto del descuento en pedidos atendidos (puntos %) ===\n")
print(round(100 * rbind(promedio = colMeans(sw), desv_est = apply(sw, 2, sd)), 2))
g_sw <- as.data.frame(sw) %>% pivot_longer(c(ab, switchback), names_to = "diseno") %>%
  ggplot(aes(100 * value, fill = diseno)) + geom_density(alpha = 0.5) +
  geom_vline(xintercept = 100 * mean(sw[, "verdad"]), linetype = "dashed") +
  labs(x = "Efecto estimado (puntos %)", y = NULL, fill = "Diseño",
       title = "La línea punteada es el efecto verdadero") + theme_minimal()
ggsave("switchback.pdf", g_sw, width = 6, height = 3.5)


# ---- 5. Holdout: efecto novedad -----------------------------

# Un rediseño sube los clics, pero la novedad se gasta: efecto
# verdadero en la semana t = 2 + 13 * exp(-(t - 1)) puntos %.
# Semana 1: A/B 50/50. Desde la semana 2: se lanza a 90% y 10%
# queda como holdout (sin el cambio) hasta la semana 12.
efecto_semana <- function(t) 2 + 13 * exp(-(t - 1))
holdout <- bind_rows(lapply(1:12, function(t) {
  n_t <- if (t == 1) 5000 else 9000; n_c <- if (t == 1) 5000 else 1000
  y_t <- rbinom(1, n_t, 0.20 + efecto_semana(t) / 100) / n_t; y_c <- rbinom(1, n_c, 0.20) / n_c
  se <- sqrt(y_t * (1 - y_t) / n_t + y_c * (1 - y_c) / n_c)
  data.frame(semana = t, estimado = 100 * (y_t - y_c), li = 100 * (y_t - y_c - 1.96 * se),
             ls = 100 * (y_t - y_c + 1.96 * se), verdad = efecto_semana(t))
}))
cat("\n=== 5. Holdout: efecto estimado por semana (puntos %) ===\n")
print(round(holdout, 1), row.names = FALSE)
g_ho <- ggplot(holdout, aes(semana, estimado)) + geom_pointrange(aes(ymin = li, ymax = ls)) +
  geom_line(aes(y = verdad), linetype = "dashed") + scale_x_continuous(breaks = 1:12) +
  labs(x = "Semana", y = "Efecto en clics (puntos %)",
       title = "Semana 1: A/B 50/50. Desde la semana 2: holdout de 10%") + theme_minimal()
ggsave("holdout.pdf", g_ho, width = 6, height = 3.5)


# ---- 6. Bandit: cuatro mensajes -----------------------------

# Cuatro mensajes con tasas de respuesta verdaderas 10%, 12%, 15% y
# 11%. 2,000 personas en 20 olas de 100. Reparto fijo (25% cada uno)
# frente a Thompson sampling: en cada ola, cada mensaje recibe gente
# en proporción a la probabilidad de que sea el mejor.
TASAS <- c(m1 = 0.10, m2 = 0.12, m3 = 0.15, m4 = 0.11); OLAS <- 20; POR_OLA <- 100
un_experimento <- function(adaptativo) {
  n <- exitos <- rep(0, 4); prob <- rep(0.25, 4)
  for (o in 1:OLAS) {
    asignados <- as.vector(rmultinom(1, POR_OLA, prob))
    exitos <- exitos + rbinom(4, asignados, TASAS); n <- n + asignados
    if (adaptativo) {                                     # prob. de ser el mejor, con 1,000 sorteos
      draws <- sapply(1:4, function(k) rbeta(1000, 1 + exitos[k], 1 + n[k] - exitos[k]))
      prob <- tabulate(max.col(draws), 4) / 1000
    }
  }
  c(respuestas = sum(exitos), en_el_mejor = n[3] / sum(n), acierta = which.max(exitos / n) == 3,
    n_peor = n[1], error_peor = exitos[1] / n[1] - TASAS[1])
}
bandit <- rbind(fijo = rowMeans(replicate(R_SIM, un_experimento(FALSE))),
                thompson = rowMeans(replicate(R_SIM, un_experimento(TRUE))))
cat("\n=== 6. Bandit: promedio de", R_SIM, "experimentos ===\n")
print(round(bandit, 3))


# ---- 7. Habita en vivo: switchback, degradación y bandit ----

# Una fila por persona (su primera búsqueda trae sus datos de persona)
personas <- elecciones %>% filter(busqueda == 1)

# Switchback: la unidad es la franja de 30 segundos, no la búsqueda.
# Se deja fuera al holdout (nunca ve el aviso, sea cual sea la franja).
por_franja <- elecciones %>% filter(holdout == 0) %>% group_by(franja, urgencia) %>%
  summarise(tiempo = mean(tiempo_seg), .groups = "drop")
cat("\n=== 7a. Switchback: segundos para decidir (promedio por franja) ===\n")
print(por_franja %>% group_by(urgencia) %>% summarise(franjas = n(), tiempo = mean(tiempo)))
print(t.test(tiempo ~ urgencia, data = por_franja))
# Interpretación: si p < 0.05, el aviso cambia el tiempo para decidir; cada franja es una observación, no cada búsqueda

# Degradación: facilidad (1 a 5) según el retraso sorteado a cada persona
cat("\n=== 7b. Degradación: facilidad según el retraso de carga ===\n")
print(personas %>% group_by(retraso_ms) %>% summarise(personas = n(), facilidad = mean(facilidad)))
print(summary(lm(facilidad ~ I(retraso_ms / 1000), data = personas))$coefficients)

# Bandit: cuántas personas vio cada texto y cuántas dijeron "sí".
# Ojo: los textos que el bandit dejó de usar tienen pocas personas.
cat("\n=== 7c. Bandit: alertas por texto ===\n")
print(personas %>% group_by(alerta_texto) %>%
        summarise(personas = n(), si = sum(alerta_si), pct_si = round(100 * mean(alerta_si))))

# Holdout: 20% nunca vio el aviso. ¿El efecto del aviso se gasta con
# las búsquedas? Se compara, en cada búsqueda, a quienes lo vieron con
# el holdout.
cat("\n=== 7d. Holdout: segundos para decidir, por búsqueda ===\n")
novedad <- elecciones %>% filter(holdout == 1 | urgencia == 1) %>%
  group_by(busqueda, grupo = ifelse(holdout == 1, "holdout", "con_aviso")) %>%
  summarise(tiempo = mean(tiempo_seg), .groups = "drop") %>%
  pivot_wider(names_from = grupo, values_from = tiempo) %>%
  mutate(efecto = con_aviso - holdout)
print(novedad)
