# =============================================================
# Análisis sem 11: MaxDiff "Qué valoras en un trabajo al egresar"
# Curso 1INT46 - Bloque V - Semana 11 - FCCSS PUCP 2026-2
#
# Datos: archivo CSV local en esta misma carpeta,
# maxdiff-s10-simulado.csv (250 personas, mismo formato que el
# experimento en vivo: una fila por tarea, 15 columnas).
#
# Estructura:
#   0. Paquetes
#   1. Configuración
#   2. Datos: lectura del CSV
#   3. Preparación y descriptivos
#   4. Limpieza C1-C4 (criterios de la semana 10)
#   5. Modelo base: conteo y logit condicional
#   6. Extensión 1: anclaje (importancia absoluta)
#   7. Extensión 2: diferencias entre grupos observados
#   8. Extensión 3: clases latentes
#   9. Extensión 4: Hierarchical Bayes (utilidades por persona)
#  10. Extensión 5: limpieza C5 con ajuste individual (RLH de HB)
#  11. Extensión 6: TURF (portafolio que llega a más personas)
#  12. Guardar resultados
#
# Correr desde esta carpeta (la carpeta donde está este script).
# =============================================================


# ---- 0. Paquetes --------------------------------------------

pkgs <- c("dplyr", "tidyr", "ggplot2", "survival", "bayesm")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing,
                                            repos = "https://cran.r-project.org")
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2)
  library(survival); library(bayesm)
})
set.seed(1946)


# ---- 1. Configuración ----------------------------------------

ARCHIVO <- "maxdiff-s10-simulado.csv"

# Debe coincidir EXACTO con app.R. El orden define item 1, 2, ...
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
CORTOS <- c("Sueldo", "Beneficios", "Horario flexible", "Remoto/híbrido",
            "Capacitación", "Línea de carrera", "Mentoría", "Impacto social",
            "Prestigio", "Cultura", "Estabilidad", "Ubicación")
K <- length(ATRIBUTOS); k <- 4; T_TAREAS <- 9

# Umbrales de limpieza (fijados antes de mirar resultados)
UMBRAL_SEG <- 3      # C3: mediana de segundos por tarea


# ---- 2. Datos: lectura del CSV ------------------------------

raw <- read.csv(ARCHIVO, colClasses = "character", fileEncoding = "UTF-8")
cat(sprintf("[datos] %d filas, %d personas\n",
            nrow(raw), n_distinct(raw$session_id)))
if (n_distinct(raw$session_id) < 10) {
  stop("Hay menos de 10 personas en el archivo: no alcanza para estimar.")
}


# ---- 3. Preparación y descriptivos --------------------------

a_indice <- function(x) match(trimws(x), ATRIBUTOS)

datos <- raw %>%
  mutate(tarea = as.integer(tarea),
         tiempo_tarea_seg = as.numeric(tiempo_tarea_seg),
         edad = as.numeric(edad),
         across(c(item_1, item_2, item_3, item_4, elegido_mejor, elegido_peor),
                a_indice)) %>%
  filter(!is.na(session_id), session_id != "")

# Ningún texto debe quedar sin índice: si pasa, ATRIBUTOS no coincide con app.R
stopifnot(!anyNA(datos[, c("item_1", "item_2", "item_3", "item_4",
                           "elegido_mejor", "elegido_peor")]))

cat("\n[descriptivos] Tiempo por tarea (segundos):\n")
print(summary(datos$tiempo_tarea_seg))
cat("\n[descriptivos] Personas por género:\n")
print(table(distinct(datos, session_id, genero)$genero))


# ---- 4. Limpieza C1-C4 --------------------------------------

n_personas_0 <- n_distinct(datos$session_id)

# C1 duplicados
n0 <- nrow(datos)
datos <- datos %>% distinct(session_id, tarea, .keep_all = TRUE)
c1_filas <- n0 - nrow(datos)

# C2 incompletos
c2 <- datos %>% count(session_id) %>% filter(n < T_TAREAS) %>% pull(session_id)

# C3 velocidad
c3 <- datos %>% group_by(session_id) %>%
  summarise(m = median(tiempo_tarea_seg), .groups = "drop") %>%
  filter(m < UMBRAL_SEG) %>% pull(session_id)

# C4 patrón de posición
posicion <- function(e, d) ifelse(e == d$item_1, 1, ifelse(e == d$item_2, 2,
                           ifelse(e == d$item_3, 3, 4)))
c4 <- datos %>%
  mutate(pm = posicion(elegido_mejor, datos), pp = posicion(elegido_peor, datos)) %>%
  group_by(session_id) %>%
  summarise(fija = n_distinct(pm) == 1 & n_distinct(pp) == 1, .groups = "drop") %>%
  filter(fija) %>% pull(session_id)

limpieza <- data.frame(
  criterio = c("C1 duplicados (filas)", "C2 incompletos", "C3 velocidad", "C4 posición"),
  excluidos = c(c1_filas, length(c2), length(c3), length(c4)))
print(limpieza)

base <- datos %>% filter(!session_id %in% unique(c(c2, c3, c4)))
cat(sprintf("[limpieza] Personas: %d -> %d\n", n_personas_0,
            n_distinct(base$session_id)))


# ---- 5. Modelo base: conteo y logit condicional -------------

contar_bw <- function(d) {
  vistos <- d %>% pivot_longer(item_1:item_4, values_to = "item") %>%
    count(item, name = "n")
  vistos %>%
    left_join(count(d, item = elegido_mejor, name = "B"), by = "item") %>%
    left_join(count(d, item = elegido_peor,  name = "W"), by = "item") %>%
    mutate(B = coalesce(B, 0L), W = coalesce(W, 0L), BW = (B - W) / n,
           atributo = CORTOS[item]) %>%
    arrange(item)
}

# Una fila por par ordenado (i, j) de cada tarea; x_l = +1 / -1 / 0
armar_pares <- function(d) {
  d$tarea_id <- paste(d$session_id, d$tarea, sep = "_")
  idx <- as.matrix(d[, c("item_1", "item_2", "item_3", "item_4")])
  ij  <- subset(expand.grid(a = 1:k, b = 1:k), a != b)
  out <- data.frame(
    tarea_id   = rep(d$tarea_id, each = nrow(ij)),
    session_id = rep(d$session_id, each = nrow(ij)),
    i = as.vector(t(idx[, ij$a])), j = as.vector(t(idx[, ij$b])))
  out$elegido <- as.integer(out$i == rep(d$elegido_mejor, each = nrow(ij)) &
                            out$j == rep(d$elegido_peor,  each = nrow(ij)))
  X <- outer(out$i, 1:K, "==") - outer(out$j, 1:K, "==")
  colnames(X) <- paste0("x", 1:K)
  cbind(out, X)
}

formula_md <- function(vars) as.formula(paste("elegido ~",
  paste(vars, collapse = " + "), "+ strata(tarea_id)"))

centrar <- function(fit, ref = 1) {
  b <- rep(0, K); b[-ref] <- coef(fit)[paste0("x", (1:K)[-ref])]
  V <- matrix(0, K, K); V[-ref, -ref] <- vcov(fit)[paste0("x", (1:K)[-ref]),
                                                 paste0("x", (1:K)[-ref])]
  M <- diag(K) - 1 / K
  mu <- as.vector(M %*% b); se <- sqrt(diag(M %*% V %*% t(M)))
  data.frame(item = 1:K, atributo = CORTOS, mu = mu,
             li = mu - 1.96 * se, ls = mu + 1.96 * se,
             preferencia = 100 * exp(mu) / sum(exp(mu)))   # porcentaje; suma 100
}

pares <- armar_pares(base)
fit_base <- clogit(formula_md(paste0("x", 2:K)), data = pares)
res_base <- centrar(fit_base) %>%
  left_join(contar_bw(base) %>% select(item, BW), by = "item") %>%
  arrange(desc(mu))
cat("\n=== 5. Modelo base ===\n")
print(res_base %>% mutate(across(where(is.numeric), ~ round(.x, 2))))
cat(sprintf("Spearman conteo vs logit: %.3f\n",
            cor(res_base$mu, res_base$BW, method = "spearman")))

g_base <- ggplot(res_base, aes(mu, reorder(atributo, mu))) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y",
                color = "#5A6472") +
  geom_point(size = 3, color = "#1E4266") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Importancia relativa (logit condicional, IC 95%)",
       x = "Utilidad centrada", y = NULL) +
  theme_minimal(base_size = 12)
print(g_base)


# ---- 6. Extensión 1: anclaje --------------------------------

# Pregunta final de la app: cuáles son imprescindibles. Es el anclaje
# directo binario (Lattery 2010): para cada ítem, la persona dice si
# está por encima o por debajo de un umbral ("imprescindible").
# Se agrega una tarea binaria por persona e ítem: ítem vs ancla.
# La ancla tiene utilidad 0, así que ya no hace falta un ítem de
# referencia: mu_i > 0 significa "por encima del umbral".

anclas <- base %>% distinct(session_id, imprescindibles) %>%
  mutate(imprescindibles = coalesce(imprescindibles, ""))
tareas_ancla <- do.call(rbind, lapply(seq_len(nrow(anclas)), function(r) {
  marcados <- a_indice(strsplit(anclas$imprescindibles[r], " \\| ")[[1]])
  marcados <- marcados[!is.na(marcados)]
  do.call(rbind, lapply(1:K, function(l) {
    X <- matrix(0, 2, K, dimnames = list(NULL, paste0("x", 1:K)))
    X[1, l] <- 1                                  # alternativa: el ítem
    data.frame(tarea_id = paste(anclas$session_id[r], "ancla", l, sep = "_"),
               session_id = anclas$session_id[r], i = c(l, 0), j = 0,
               elegido = c(l %in% marcados, !(l %in% marcados)) * 1L, X)
  }))
}))

# La pregunta de imprescindibles y las tareas MaxDiff no tienen por qué
# tener el mismo nivel de ruido (escala). Si se fuerzan a la misma
# escala, el umbral queda mal ubicado. Se estima un factor de escala
# lambda para las tareas de anclaje: P(imprescindible) = logit(lambda*mu).
ajustar_ancla <- function(lambda) {
  ta <- tareas_ancla
  ta[, paste0("x", 1:K)] <- ta[, paste0("x", 1:K)] * lambda
  clogit(formula_md(paste0("x", 1:K)), data = bind_rows(pares, ta))
}
lambdas <- seq(0.5, 6, by = 0.25)
ll_lambda <- sapply(lambdas, function(l) ajustar_ancla(l)$loglik[2])
lambda_hat <- lambdas[which.max(ll_lambda)]
cat(sprintf("\n[anclaje] Escala relativa de la pregunta de imprescindibles: lambda = %.2f\n",
            lambda_hat))
fit_ancla <- ajustar_ancla(lambda_hat)
ancla <- data.frame(atributo = CORTOS, mu = coef(fit_ancla),
                    se = sqrt(diag(vcov(fit_ancla)))) %>%
  mutate(li = mu - 1.96 * se, ls = mu + 1.96 * se,
         pct_imprescindible = sapply(1:K, function(l)
           mean(grepl(ATRIBUTOS[l], anclas$imprescindibles, fixed = TRUE)))) %>%
  arrange(desc(mu))
cat("\n=== 6. Anclaje: utilidad respecto del umbral (0 = umbral) ===\n")
print(ancla %>% mutate(across(where(is.numeric), ~ round(.x, 2))))
cat(sprintf("Ítems por encima del umbral: %d de %d\n", sum(ancla$li > 0), K))

g_ancla <- ggplot(ancla, aes(mu, reorder(atributo, mu))) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y",
                color = "#5A6472") +
  geom_point(size = 3, color = "#1E4266") +
  geom_vline(xintercept = 0, color = "#8B2E1F") +
  labs(title = "MaxDiff anclado: a la derecha de la línea, imprescindible",
       x = "Utilidad respecto del umbral", y = NULL) +
  theme_minimal(base_size = 12)
print(g_ancla)


# ---- 7. Extensión 2: diferencias entre grupos observados ----

# ¿Mujeres y hombres priorizan distinto? El modelo base, una vez por grupo,
# y para cada ítem la diferencia de mu centrado con su z (semana 10).
grupo <- base %>% distinct(session_id, genero) %>%
  filter(genero %in% c("Mujer", "Hombre"))
pares_g <- pares %>% inner_join(grupo, by = "session_id")

mujeres <- centrar(clogit(formula_md(paste0("x", 2:K)), data = filter(pares_g, genero == "Mujer")))
hombres <- centrar(clogit(formula_md(paste0("x", 2:K)), data = filter(pares_g, genero == "Hombre")))
se_m <- (mujeres$ls - mujeres$li) / 3.92   # error estándar a partir del IC
se_h <- (hombres$ls - hombres$li) / 3.92
dif_grupos <- data.frame(atributo = CORTOS, Mujer = mujeres$mu, Hombre = hombres$mu,
                         diferencia = mujeres$mu - hombres$mu,
                         z = (mujeres$mu - hombres$mu) / sqrt(se_m^2 + se_h^2)) %>%
  arrange(desc(abs(diferencia)))
cat(sprintf("\n=== 7. Mujeres (%d) vs hombres (%d) ===\n",
            sum(grupo$genero == "Mujer"), sum(grupo$genero == "Hombre")))
print(dif_grupos %>% mutate(across(where(is.numeric), ~ round(.x, 2))))

por_grupo <- bind_rows(mutate(mujeres, grupo = "Mujer"), mutate(hombres, grupo = "Hombre"))

g_grupos <- ggplot(por_grupo, aes(mu, reorder(atributo, mu), color = grupo)) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y",
                position = position_dodge(width = 0.5)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c(Mujer = "#8B2E1F", Hombre = "#1E4266")) +
  labs(title = "Importancia por género", x = "Utilidad centrada", y = NULL) +
  theme_minimal(base_size = 12)
print(g_grupos)


# ---- 8. Extensión 3: clases latentes -------------------------

# Modelo de clases latentes: C grupos no observados, cada uno con sus
# propias utilidades. Se maximiza la verosimilitud por persona:
#   L_n = sum_c pi_c * prod_t P(b_nt, w_nt | mu^(c))
Xm  <- as.matrix(pares[, paste0("x", 2:K)])
tid <- match(pares$tarea_id, unique(pares$tarea_id))
pid <- match(pares$session_id, unique(pares$session_id))
pid_tarea <- pid[!duplicated(tid)]
eleg <- pares$elegido == 1

ll_tarea <- function(b) {            # log P de lo elegido, por tarea
  v <- as.vector(Xm %*% b)
  lse <- log(rowsum(exp(v), tid, reorder = FALSE))
  v[eleg] - lse
}
ll_persona <- function(b) as.vector(rowsum(ll_tarea(b), pid_tarea, reorder = FALSE))

lc_negll <- function(theta, C) {
  B <- matrix(theta[1:((K - 1) * C)], K - 1, C)
  g <- c(0, theta[-(1:((K - 1) * C))]); pi_c <- exp(g) / sum(exp(g))
  L <- sapply(1:C, function(c) ll_persona(B[, c])) + rep(log(pi_c), each = max(pid))
  m <- apply(L, 1, max)
  -sum(m + log(rowSums(exp(L - m))))
}

ajustar_lc <- function(C, intentos = 5) {
  b0 <- coef(fit_base)
  mejores <- NULL
  for (s in 1:intentos) {
    th0 <- c(rep(b0, C) + rnorm((K - 1) * C, 0, 0.5), rep(0, C - 1))
    o <- optim(th0, lc_negll, C = C, method = "BFGS", control = list(maxit = 500))
    if (is.null(mejores) || o$value < mejores$value) mejores <- o
  }
  npar <- (K - 1) * C + C - 1
  mejores$BIC <- 2 * mejores$value + npar * log(max(pid))
  mejores$C <- C
  mejores
}

lc <- lapply(1:3, ajustar_lc)
cat("\n=== 8. Clases latentes ===\n")
print(data.frame(clases = 1:3, logLik = -sapply(lc, `[[`, "value"),
                 BIC = sapply(lc, `[[`, "BIC")))

lc2 <- lc[[2]]
B2  <- matrix(lc2$par[1:(2 * (K - 1))], K - 1, 2)
pi2 <- exp(c(0, lc2$par[2 * (K - 1) + 1])); pi2 <- pi2 / sum(pi2)
mu_clase <- apply(rbind(0, B2), 2, function(b) b - mean(b))
clases <- data.frame(atributo = CORTOS, clase1 = mu_clase[, 1], clase2 = mu_clase[, 2])
cat(sprintf("Tamaño de las clases: %.0f%% y %.0f%%\n", 100 * pi2[1], 100 * pi2[2]))
print(clases %>% arrange(desc(clase1)) %>% mutate(across(where(is.numeric), ~ round(.x, 2))))

# Clase más probable de cada persona
L2 <- sapply(1:2, function(c) ll_persona(B2[, c])) + rep(log(pi2), each = max(pid))
clase_persona <- data.frame(session_id = unique(pares$session_id),
                            clase = apply(L2, 1, which.max))


# ---- 9. Extensión 4: Hierarchical Bayes ----------------------

# Cada persona tiene su propio vector de utilidades, que proviene de una
# distribución común normal: mu^(n) ~ N(mu_bar, Sigma). Se estima por
# MCMC con bayesm. Cada tarea es una elección entre 12 pares.
correr_hb <- function(pares_x, R = 20000) {
  personas <- unique(pares_x$session_id)
  lgtdata <- lapply(personas, function(s) {
    d <- pares_x[pares_x$session_id == s, ]
    X <- as.matrix(d[, paste0("x", 2:K)])
    y <- as.vector(tapply(seq_len(nrow(d)), d$tarea_id, function(r)
           which(d$elegido[r] == 1))[unique(d$tarea_id)])
    list(y = y, X = X)
  })
  hb <- rhierMnlRwMixture(
    Data  = list(p = k * (k - 1), lgtdata = lgtdata),
    Prior = list(ncomp = 1),
    Mcmc  = list(R = R, keep = 10, nprint = 0))
  quema <- 1:(dim(hb$betadraw)[3] / 2)
  beta  <- apply(hb$betadraw[, , -quema], c(1, 2), mean)   # media posterior
  # RLH: media geométrica de la probabilidad de lo elegido, por persona
  rlh <- sapply(seq_along(personas), function(n) {
    v <- matrix(lgtdata[[n]]$X %*% beta[n, ], nrow = k * (k - 1))
    p <- exp(v) / matrix(colSums(exp(v)), nrow(v), ncol(v), byrow = TRUE)
    exp(mean(log(p[cbind(lgtdata[[n]]$y, seq_along(lgtdata[[n]]$y))])))
  })
  list(personas = personas, beta = beta, rlh = setNames(rlh, personas))
}

cat("\n=== 9. Hierarchical Bayes (puede tardar 1 a 3 minutos) ===\n")
hb_real <- correr_hb(pares)
mu_ind <- t(apply(cbind(0, hb_real$beta), 1, function(b) b - mean(b)))
colnames(mu_ind) <- CORTOS
rownames(mu_ind) <- hb_real$personas


# ---- 10. Extensión 5: C5 con ajuste individual ---------------

# Procedimiento de Orme (2019): simular personas que responden al azar
# con el mismo diseño, estimar HB solo con ellas (en una corrida aparte,
# para que no deformen la distribución de las personas reales) y usar
# el percentil 95 de su RLH como umbral.
#
# Orme advierte que si la encuesta es corta respecto del número de ítems
# aumentan los falsos positivos. Con 9 tareas para 12 ítems pasa eso: en
# la base simulada, el p95 excluye al 27% de los válidos. Por eso el
# script usa la mediana del azar (excluye a quien ajusta peor que un
# respondiente al azar típico) y reporta cuántos excluiría el p95.
N_AZAR <- 300
generar_diseno <- function(n_items, n_tareas, k_por_tarea) {
  r <- n_tareas * k_por_tarea / n_items
  tareas <- unlist(lapply(seq_len(r), function(v) {
    barajada <- sample(seq_len(n_items))
    split(barajada, rep(seq_len(n_items / k_por_tarea), each = k_por_tarea))
  }), recursive = FALSE)
  unname(tareas[sample(length(tareas))])
}
azar <- do.call(rbind, lapply(seq_len(N_AZAR), function(n) {
  d <- generar_diseno(K, T_TAREAS, k)
  do.call(rbind, lapply(seq_along(d), function(t) {
    e <- sample(d[[t]], 2)
    data.frame(session_id = sprintf("AZAR_%03d", n), tarea = t,
               item_1 = d[[t]][1], item_2 = d[[t]][2],
               item_3 = d[[t]][3], item_4 = d[[t]][4],
               elegido_mejor = e[1], elegido_peor = e[2])
  }))
}))
hb_azar <- correr_hb(armar_pares(azar), R = 10000)

umbral_c5    <- quantile(hb_azar$rlh, 0.50)
umbral_c5_95 <- quantile(hb_azar$rlh, 0.95)
rlh_real <- hb_real$rlh
c5 <- names(rlh_real)[rlh_real < umbral_c5]
cat(sprintf("\n=== 10. RLH: reales mediana = %.3f; azar mediana = %.3f; azar p95 = %.3f ===\n",
            median(rlh_real), umbral_c5, umbral_c5_95))
cat(sprintf("C5 (mediana del azar) excluye a %d de %d personas; con el p95 serían %d\n",
            length(c5), length(rlh_real), sum(rlh_real < umbral_c5_95)))
write.csv(data.frame(session_id = c(names(rlh_real), names(hb_azar$rlh)),
                     RLH = c(rlh_real, hb_azar$rlh)),
          "rlh-hb.csv", row.names = FALSE)
# Con la base simulada se sabe quién respondió al azar (archivo de verdad):
# cuántos válidos y cuántos al azar excluye cada umbral.
if (file.exists("maxdiff-s10-simulado-verdad.csv")) {
  verdad <- read.csv("maxdiff-s10-simulado-verdad.csv")
  tipo <- verdad$tipo[match(names(rlh_real), verdad$session_id)]
  for (q in c(0.50, 0.75, 0.95)) {
    u <- quantile(hb_azar$rlh, q)
    cat(sprintf("Umbral p%.0f: excluye %d de %d válidos y %d de %d al azar\n", 100 * q,
                sum(rlh_real < u & tipo == "valido"), sum(tipo == "valido"),
                sum(rlh_real < u & tipo == "azar"), sum(tipo == "azar")))
  }
}
rlh_hb  <- c(rlh_real, hb_azar$rlh)
es_azar <- c(rep(FALSE, length(rlh_real)), rep(TRUE, length(hb_azar$rlh)))

g_rlh <- ggplot(data.frame(RLH = rlh_hb,
                           grupo = ifelse(es_azar, "Simulados al azar", "Respondientes")),
                aes(RLH, fill = grupo)) +
  geom_histogram(bins = 30, alpha = 0.7, position = "identity") +
  geom_vline(xintercept = umbral_c5, color = "#8B2E1F") +
  scale_fill_manual(values = c("#1E4266", "#5A6472")) +
  labs(title = "Ajuste individual (RLH) y umbral de exclusión", y = NULL) +
  theme_minimal(base_size = 12)
print(g_rlh)

# Utilidades individuales de las personas que quedan
reales <- setdiff(hb_real$personas, c5)
mu_ind_final <- mu_ind[reales, ]
cat("\nDistribución de utilidades individuales (personas que quedan):\n")
print(round(t(apply(mu_ind_final, 2, quantile, c(0.1, 0.5, 0.9))), 2))
cat("\n% de personas para quienes cada atributo es el más importante:\n")
print(round(100 * sort(table(factor(CORTOS[apply(mu_ind_final, 1, which.max)],
                                    CORTOS)), decreasing = TRUE) / nrow(mu_ind_final)))

g_ind <- as.data.frame(mu_ind_final) %>%
  pivot_longer(everything(), names_to = "atributo", values_to = "mu") %>%
  ggplot(aes(mu, reorder(atributo, mu, median))) +
  geom_boxplot(fill = "#EAEDEE", color = "#1E4266", outlier.size = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Utilidades individuales (Hierarchical Bayes)",
       x = "Utilidad centrada", y = NULL) +
  theme_minimal(base_size = 12)
print(g_ind)

# Comparar clases latentes con las utilidades individuales
cruce <- data.frame(session_id = reales,
                    top = CORTOS[apply(mu_ind_final, 1, which.max)]) %>%
  inner_join(clase_persona, by = "session_id")
cat("\nAtributo más importante (HB) según clase latente:\n")
print(table(cruce$top, cruce$clase))


# ---- 11. Extensión 6: TURF -----------------------------------

# Una oferta de empleo solo puede destacar 3 atributos. ¿Qué
# combinación llega a más personas? Una persona es "alcanzada" si la
# combinación incluye al menos uno de sus imprescindibles.
base_final <- base %>% filter(!session_id %in% c5)   # personas que quedan tras C5
impres <- base_final %>% distinct(session_id, imprescindibles)
M_imp <- t(sapply(impres$imprescindibles, function(s)
  sapply(ATRIBUTOS, function(a) grepl(a, coalesce(s, ""), fixed = TRUE))))
alcance <- function(combo) mean(rowSums(M_imp[, combo, drop = FALSE]) > 0)

combos <- combn(K, 3)
turf <- data.frame(combo = apply(combos, 2, function(cc) paste(CORTOS[cc], collapse = " + ")),
                   alcance = apply(combos, 2, alcance)) %>%
  arrange(desc(alcance))
cat("\n=== 11. TURF: mejores combinaciones de 3 atributos ===\n")
print(head(turf, 5))

top3 <- order(-colMeans(M_imp))[1:3]
cat(sprintf("Los 3 más marcados por separado (%s) alcanzan al %.0f%%\n",
            paste(CORTOS[top3], collapse = " + "), 100 * alcance(top3)))
cat(sprintf("Ninguna combinación de 3 supera %.0f%%; %.0f%% no marcó ningún imprescindible\n",
            100 * turf$alcance[1], 100 * mean(rowSums(M_imp) == 0)))

# Por qué la suma de los más marcados no es la mejor combinación: de
# quienes marcan cada atributo, qué % también marca el más marcado.
mas_marcado <- top3[1]
solapamiento <- sapply(setdiff(1:K, mas_marcado), function(l)
  mean(M_imp[M_imp[, l], mas_marcado]))
names(solapamiento) <- CORTOS[setdiff(1:K, mas_marcado)]
cat(sprintf("\nDe quienes marcan cada atributo, %% que también marca %s:\n",
            CORTOS[mas_marcado]))
print(round(100 * sort(solapamiento, decreasing = TRUE)))


# ---- 12. Guardar resultados ---------------------------------

write.csv(res_base, "resultados-modelo-base.csv", row.names = FALSE)
write.csv(ancla, "resultados-anclaje.csv", row.names = FALSE)
write.csv(data.frame(session_id = reales, mu_ind_final, check.names = FALSE),
          "utilidades-individuales-hb.csv", row.names = FALSE)
write.csv(turf, "resultados-turf.csv", row.names = FALSE)
cat("\n=== Análisis completado ===\n")
