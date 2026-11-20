# =============================================================
# Práctica Dirigida 4 - Curso 1INT46 - Bloque V - Semana 10
# MaxDiff de principio a fin con datos simulados
#
# Un gobierno regional quiere saber qué priorizan sus ciudadanos
# entre 12 áreas de gasto. 300 personas, 9 tareas de 4 ítems.
# Como los datos son simulados, conocemos las importancias
# verdaderas y podemos ver si el modelo las recupera.
#
# Pasos:
#   1. Parámetros
#   2. Diseño
#   3. Simulación de respuestas (en un estudio real, la encuesta)
#   4. Limpieza C1-C4 (sin modelo)       base -> base_limpia
#   5. Conteo mejor-menos-peor
#   6. Logit condicional + C5 (RLH)      base_limpia -> base_final
#   7. Resultados: mu, IC, % de preferencia
#   8. Comparación con la verdad
# =============================================================

pkgs <- c("dplyr", "tidyr", "ggplot2", "survival")
faltan <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cran.r-project.org")

library(dplyr)
library(tidyr)
library(ggplot2)
library(survival)    # clogit()
set.seed(1946)       # para que todos obtengan los mismos resultados


# ---- 1. Parámetros -------------------------------------------

K <- 12; k <- 4; T_tareas <- 9; N <- 300

items <- c("Salud", "Educación", "Seguridad ciudadana", "Agua y desagüe",
           "Empleo", "Transporte público", "Vivienda", "Medio ambiente",
           "Lucha contra la corrupción", "Programas sociales",
           "Cultura y deporte", "Conectividad digital")

# Importancias verdaderas (en un estudio real no se conocen)
mu_verdadero <- c(1.10, 0.80, 0.90, 0.50, 0.40, -0.10,
                  0.00, -0.40, 0.60, -0.30, -1.20, -0.60)
mu_verdadero <- mu_verdadero - mean(mu_verdadero)    # suma cero


# ---- 2. Diseño -----------------------------------------------

# Por persona: se barajan los 12 ítems y se cortan en 3 tareas de 4;
# se repite 3 veces (9 tareas). Cada ítem aparece 3 veces.
# Es el mismo algoritmo de la app del experimento en vivo.
generar_diseno <- function(K, k, T_tareas) {
  r <- T_tareas * k / K
  tareas <- unlist(lapply(seq_len(r), function(v) {
    split(sample(seq_len(K)), rep(seq_len(K / k), each = k))
  }), recursive = FALSE)
  unname(tareas[sample(length(tareas))])
}
disenos <- lapply(seq_len(N), function(n) generar_diseno(K, k, T_tareas))


# ---- 3. Simulación de respuestas -----------------------------

# Modelo maxdiff: P(mejor = i, peor = j) proporcional a exp(mu_i - mu_j)
elegir_maxdiff <- function(tarea, mu) {
  pares <- expand.grid(i = tarea, j = tarea)
  pares <- pares[pares$i != pares$j, ]
  pr <- exp(mu[pares$i] - mu[pares$j])
  elegido <- pares[sample(nrow(pares), 1, prob = pr / sum(pr)), ]
  c(mejor = elegido$i, peor = elegido$j)
}

# Tipos de persona: válida, al azar, demasiado rápida, por posición
tipo <- sample(c("valido", "azar", "rapido", "posicion"),
               N, replace = TRUE, prob = c(0.84, 0.08, 0.05, 0.03))

simular_persona <- function(n) {
  mu_n <- mu_verdadero + rnorm(K, 0, 0.5)            # preferencias propias
  do.call(rbind, lapply(seq_len(T_tareas), function(t) {
    tarea <- disenos[[n]][[t]]
    if (tipo[n] == "valido") {
      e <- elegir_maxdiff(tarea, mu_n); tiempo <- round(rlnorm(1, log(12), 0.4))
    } else if (tipo[n] %in% c("azar", "rapido")) {
      e <- setNames(sample(tarea, 2), c("mejor", "peor"))
      tiempo <- if (tipo[n] == "rapido") sample(1:2, 1) else round(rlnorm(1, log(10), 0.4))
    } else {
      e <- c(mejor = tarea[1], peor = tarea[k]); tiempo <- round(rlnorm(1, log(5), 0.3))
    }
    data.frame(session_id = sprintf("s%03d", n), tarea = t,
               item_1 = tarea[1], item_2 = tarea[2], item_3 = tarea[3], item_4 = tarea[4],
               elegido_mejor = e[["mejor"]], elegido_peor = e[["peor"]],
               tiempo_tarea_seg = tiempo)
  }))
}
base <- do.call(rbind, lapply(seq_len(N), simular_persona))

# 3% abandona tras la tarea 4; 2% envía dos veces
abandonan <- sample(unique(base$session_id), round(0.03 * N))
base <- base %>% filter(!(session_id %in% abandonan & tarea > 4))
duplican <- sample(unique(base$session_id), round(0.02 * N))
base <- bind_rows(base, base %>% filter(session_id %in% duplican))

# La base: una fila por tarea, mismo formato que la app
write.csv(base, "pd4-datos-simulados.csv", row.names = FALSE)
head(base)


# ---- 4. Limpieza C1-C4 (no necesitan modelo) ------------------

# C1. Duplicados: se borra la fila repetida (la persona se queda)
base <- base %>% distinct(session_id, tarea, .keep_all = TRUE)

# C2. Incompletos: menos de 9 tareas
c2 <- base %>% count(session_id) %>% filter(n < T_tareas) %>% pull(session_id)

# C3. Velocidad: mediana de tiempo por tarea menor a 3 segundos
c3 <- base %>% group_by(session_id) %>%
  summarise(t = median(tiempo_tarea_seg)) %>% filter(t < 3) %>% pull(session_id)

# C4. Posición: siempre la misma posición como mejor y como peor
posicion <- function(x, d) case_when(x == d$item_1 ~ 1, x == d$item_2 ~ 2,
                                     x == d$item_3 ~ 3, TRUE ~ 4)
c4 <- base %>%
  mutate(pm = posicion(elegido_mejor, .), pp = posicion(elegido_peor, .)) %>%
  group_by(session_id) %>%
  summarise(fijo = n_distinct(pm) == 1 & n_distinct(pp) == 1) %>%
  filter(fijo) %>% pull(session_id)

cat(sprintf("Excluidos: C2 = %d, C3 = %d, C4 = %d\n", length(c2), length(c3), length(c4)))
base_limpia <- base %>% filter(!session_id %in% c(c2, c3, c4))
cat(sprintf("Personas tras C1-C4: %d\n", n_distinct(base_limpia$session_id)))


# ---- 5. Conteo mejor-menos-peor -------------------------------

# BW = (veces mejor - veces peor) / veces que apareció
# raiz_BW = raíz de (veces mejor / veces peor), escala de razón
contar_bw <- function(datos) {
  vistos  <- datos %>% pivot_longer(item_1:item_4, values_to = "item") %>% count(item, name = "n")
  mejores <- datos %>% count(item = elegido_mejor, name = "B")
  peores  <- datos %>% count(item = elegido_peor,  name = "W")
  vistos %>% left_join(mejores, by = "item") %>% left_join(peores, by = "item") %>%
    mutate(B = coalesce(B, 0L), W = coalesce(W, 0L),
           BW = (B - W) / n, raiz_BW = sqrt(B / W),
           nombre = items[item]) %>% arrange(desc(BW))
}
print(contar_bw(base_limpia))


# ---- 6. Logit condicional + C5 --------------------------------

# 6a. Base de pares: cada tarea se convierte en sus 12 pares (i, j).
#     elegido = 1 en el par marcado; x_l = +1 si l es el mejor del
#     par, -1 si es el peor, 0 si no está.
armar_pares <- function(datos) {
  datos$tarea_id <- paste(datos$session_id, datos$tarea, sep = "_")
  pr <- do.call(rbind, lapply(seq_len(nrow(datos)), function(f) {
    tarea <- unlist(datos[f, c("item_1", "item_2", "item_3", "item_4")])
    p <- expand.grid(i = tarea, j = tarea)
    p <- p[p$i != p$j, ]
    p$elegido <- as.integer(p$i == datos$elegido_mejor[f] & p$j == datos$elegido_peor[f])
    p$tarea_id <- datos$tarea_id[f]; p$session_id <- datos$session_id[f]
    p
  }))
  for (l in seq_len(K)) pr[[paste0("x", l)]] <- (pr$i == l) - (pr$j == l)
  pr
}

# 6b. Estimación. Salud (x1) es la referencia: su mu queda en 0.
estimar_maxdiff <- function(pares) {
  f <- as.formula(paste("elegido ~", paste0("x", 2:K, collapse = " + "),
                        "+ strata(tarea_id)"))
  clogit(f, data = pares)
}
pares_limpia <- armar_pares(base_limpia)
fit <- estimar_maxdiff(pares_limpia)

# 6c. C5: RLH = media geométrica de la probabilidad que el modelo
#     daba a lo que cada persona eligió
rlh_por_persona <- function(pares, coefs) {
  mu <- c(0, coefs)
  pares %>% mutate(v = mu[i] - mu[j]) %>%
    group_by(tarea_id) %>% mutate(p = exp(v) / sum(exp(v))) %>%
    filter(elegido == 1) %>%
    group_by(session_id) %>% summarise(RLH = exp(mean(log(p))))
}
rlh <- rlh_por_persona(pares_limpia, coef(fit))

# Umbral: RLH de 1000 personas simuladas que marcan al azar.
# Conservador = mediana del azar; estricto = percentil 95.
azar <- do.call(rbind, lapply(1:1000, function(n) {
  d <- generar_diseno(K, k, T_tareas)
  do.call(rbind, lapply(seq_along(d), function(t) {
    e <- sample(d[[t]], 2)
    data.frame(session_id = sprintf("azar%04d", n), tarea = t,
               item_1 = d[[t]][1], item_2 = d[[t]][2], item_3 = d[[t]][3], item_4 = d[[t]][4],
               elegido_mejor = e[1], elegido_peor = e[2])
  }))
}))
rlh_azar <- rlh_por_persona(armar_pares(azar), coef(fit))
umbral    <- quantile(rlh_azar$RLH, 0.50)
umbral_95 <- quantile(rlh_azar$RLH, 0.95)
c5    <- rlh$session_id[rlh$RLH < umbral]
c5_95 <- rlh$session_id[rlh$RLH < umbral_95]
cat(sprintf("Umbral RLH: conservador %.3f (excluye %d), estricto %.3f (excluye %d)\n",
            umbral, length(c5), umbral_95, length(c5_95)))

# 6d. Modelo final, sin los excluidos por C5 (umbral conservador)
base_final <- base_limpia %>% filter(!session_id %in% c5)
fit_final  <- estimar_maxdiff(armar_pares(base_final))
cat(sprintf("Personas tras C1-C5: %d\n", n_distinct(base_final$session_id)))
summary(fit_final)


# ---- 7. Resultados -------------------------------------------

# Se pasa de "Salud = 0" a suma cero: mu_c = M mu, con M = I - 1/K.
# Los errores estándar se recalculan con M V M'.
resultados_md <- function(fit) {
  b <- c(0, coef(fit))
  V <- matrix(0, K, K); V[-1, -1] <- vcov(fit)
  M <- diag(K) - 1 / K
  mu <- as.vector(M %*% b)
  se <- sqrt(diag(M %*% V %*% t(M)))
  data.frame(item = 1:K, nombre = items, mu = mu,
             li = mu - 1.96 * se, ls = mu + 1.96 * se,
             preferencia = 100 * exp(mu) / sum(exp(mu)))   # %; suma 100
}
res <- resultados_md(fit_final) %>% arrange(desc(mu))
print(res %>% left_join(contar_bw(base_final) %>% select(item, BW), by = "item") %>%
        mutate(across(where(is.numeric), ~ round(.x, 2))))
write.csv(res, "pd4-resultados.csv", row.names = FALSE)

# ¿Dos ítems son distintos? Prueba z de la diferencia (no basta con
# mirar si los intervalos se tocan)
dif_items <- function(fit, a, b) {
  bb <- c(0, coef(fit)); V <- matrix(0, K, K); V[-1, -1] <- vcov(fit)
  d <- bb[a] - bb[b]; se <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  c(diferencia = d, z = d / se, p = 2 * pnorm(-abs(d / se)))
}
round(dif_items(fit_final, which(items == "Seguridad ciudadana"),
                which(items == "Educación")), 3)

ggplot(res, aes(mu, reorder(nombre, mu))) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y") +
  geom_point(size = 3, color = "#1E4266") +
  geom_point(aes(x = mu_verdadero[item]), shape = 4, size = 3, color = "#8B2E1F") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Estimado (punto, IC 95%) y verdadero (x)", x = "Utilidad (suma cero)", y = NULL) +
  theme_minimal()

# Porcentaje de preferencia; la línea marca un ítem promedio (100 / K)
ggplot(res, aes(preferencia, reorder(nombre, preferencia))) +
  geom_col(fill = "#1E4266") +
  geom_vline(xintercept = 100 / K, linetype = "dashed", color = "#8B2E1F") +
  labs(title = "Porcentaje de preferencia", x = "%", y = NULL) +
  theme_minimal()


# ---- 8. Comparación con la verdad ----------------------------

# Spearman: ¿mismo orden? Pendiente: ¿mismas distancias? (1 = perfecto)
comparar <- function(fit, etiqueta) {
  m <- resultados_md(fit)
  data.frame(base = etiqueta,
             spearman  = cor(m$mu, mu_verdadero, method = "spearman"),
             pendiente = unname(coef(lm(m$mu ~ mu_verdadero))[2]))
}
rbind(comparar(estimar_maxdiff(armar_pares(base)), "cruda (sin duplicados)"),
      comparar(fit, "limpia C1-C4"),
      comparar(fit_final, "limpia C1-C5 conservador"),
      comparar(estimar_maxdiff(armar_pares(base_limpia %>% filter(!session_id %in% c5_95))),
               "limpia C1-C5 estricto"))
