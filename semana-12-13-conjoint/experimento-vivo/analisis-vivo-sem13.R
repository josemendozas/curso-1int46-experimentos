# =============================================================
# Análisis sem 13: conjoint "¿Qué departamento alquilarías en Lima?"
# Curso 1INT46 - Bloque VI - Semanas 12 y 13 - FCCSS PUCP 2026-2
#
# Datos: archivo Excel en esta misma carpeta,
# conjoint-s12-simulado.xlsx (250 personas, mismo formato que el
# experimento en vivo: una fila por alternativa, 4 por tarea).
#
# Estructura:
#   0. Paquetes
#   1. Configuración
#   2. Datos: lectura del Excel
#   3. Preparación y descriptivos
#   4. Limpieza C1-C4 (mismos criterios de la PD5)
#   5. % de veces elegido por nivel (medias marginales)
#   6. Modelo base: logit condicional con "ninguna"
#   7. Importancia de cada atributo
#   8. Disposición a pagar (WTP) con IC
#   9. AMCE por regresión lineal
#  10. Diferencias entre grupos observados
#  11. Clases latentes
#  12. Hierarchical Bayes (valoraciones por persona)
#  13. Simulador de mercado
#  14. Guardar resultados
#
# Correr desde esta carpeta (semana13/experimento-vivo).
# =============================================================


# ---- 0. Paquetes --------------------------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "survival", "sandwich", "bayesm")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing,
                                            repos = "https://cran.r-project.org")
suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
  library(survival); library(sandwich); library(bayesm)
})
set.seed(1946)


# ---- 1. Configuración ----------------------------------------

ARCHIVO <- "conjoint-s12-simulado.xlsx"
HOJA <- 1            # con el Excel del experimento en vivo: "conjoint_s12"
T_TAREAS <- 8; J <- 3
UMBRAL_SEG <- 3      # C3: mediana de segundos por tarea

# Columnas del modelo. Referencias: San Miguel, 50 m², nuevo con
# ascensor, <5 min al metro. El alquiler va en miles de soles.
X_COLS <- c("ninguna", "alquiler", "jesus_maria", "surquillo", "lince", "m75", "m100",
            "antig_5_15", "antiguo", "transp_5_15", "transp_15")
NOMBRES <- c("Ninguna (constante)", "Alquiler (por 1000 soles)", "Jesús María (vs San Miguel)",
             "Surquillo (vs San Miguel)", "Lince (vs San Miguel)", "75 m² (vs 50)",
             "100 m² (vs 50)", "5-15 años con ascensor (vs nuevo)",
             "Antiguo sin ascensor (vs nuevo)", "5-15 min (vs <5)", ">15 min (vs <5)")


# ---- 2. Datos: lectura del Excel ----------------------------

raw <- as.data.frame(read_excel(ARCHIVO, sheet = HOJA, col_types = "text"))
raw[is.na(raw)] <- ""    # celdas vacías (fila "ninguna") como texto vacío
cat(sprintf("[datos] %d filas, %d personas\n",
            nrow(raw), n_distinct(raw$session_id)))
if (n_distinct(raw$session_id) < 10) {
  stop("Hay menos de 10 personas en el archivo: no alcanza para estimar.")
}


# ---- 3. Preparación y descriptivos --------------------------

# Una columna por valoración; en la fila "ninguna" todas valen 0
# salvo la constante "ninguna"
codificar <- function(d) {
  d %>% mutate(
    ninguna     = as.integer(alternativa == "ninguna"),
    alquiler    = ifelse(ninguna == 1, 0, as.numeric(gsub("[^0-9]", "", alquiler_mensual)) / 1000),
    jesus_maria = as.integer(distrito == "Jesús María"),
    surquillo   = as.integer(distrito == "Surquillo"),
    lince       = as.integer(distrito == "Lince"),
    m75         = as.integer(metraje == "75 m²"),
    m100        = as.integer(metraje == "100 m²"),
    antig_5_15  = as.integer(antiguedad_y_ascensor == "5-15 años con ascensor"),
    antiguo     = as.integer(antiguedad_y_ascensor == "Antiguo sin ascensor"),
    transp_5_15 = as.integer(transporte_al_trabajo_estudio == "5-15 min"),
    transp_15   = as.integer(transporte_al_trabajo_estudio == ">15 min"))
}

datos <- raw %>%
  mutate(tarea = as.integer(tarea), elegida = as.integer(elegida),
         tiempo_tarea_seg = as.numeric(tiempo_tarea_seg), edad = as.numeric(edad)) %>%
  filter(!is.na(session_id), session_id != "") %>%
  codificar()

cat(sprintf("\n[descriptivos] Ninguna elegida en %.1f%% de las tareas\n",
            100 * mean(datos$elegida[datos$ninguna == 1])))
cat("[descriptivos] Tiempo por tarea (segundos):\n")
print(summary(distinct(datos, session_id, tarea, tiempo_tarea_seg)$tiempo_tarea_seg))
cat("[descriptivos] Personas por género:\n")
print(table(distinct(datos, session_id, genero)$genero))


# ---- 4. Limpieza C1-C4 --------------------------------------

# C1. Duplicados: misma persona, tarea y alternativa dos veces
datos <- datos %>% distinct(session_id, tarea, alternativa, .keep_all = TRUE)

# C2. Incompletos: menos de 8 tareas
c2 <- datos %>% group_by(session_id) %>% summarise(t = n_distinct(tarea)) %>%
  filter(t < T_TAREAS) %>% pull(session_id)

# C3. Velocidad: mediana de tiempo por tarea bajo el umbral
c3 <- datos %>% distinct(session_id, tarea, tiempo_tarea_seg) %>% group_by(session_id) %>%
  summarise(t = median(tiempo_tarea_seg)) %>% filter(t < UMBRAL_SEG) %>% pull(session_id)

# C4. Posición: el mismo departamento (A, B o C) en las 8 tareas
c4 <- datos %>% filter(elegida == 1, ninguna == 0) %>% group_by(session_id) %>%
  summarise(fijo = n_distinct(alternativa) == 1 & n() == T_TAREAS) %>%
  filter(fijo) %>% pull(session_id)

# "Ninguna" en las 8 tareas: sus elecciones no dependen de los
# departamentos, así que no informan cuánto vale cada atributo
siempre_ninguna <- datos %>% filter(ninguna == 1) %>% group_by(session_id) %>%
  summarise(s = sum(elegida)) %>% filter(s == T_TAREAS) %>% pull(session_id)

base <- datos %>% filter(!session_id %in% c(c2, c3, c4, siempre_ninguna)) %>%
  mutate(tarea_id = paste(session_id, tarea, sep = "_"))
cat(sprintf("\n=== 4. Limpieza: C2 = %d, C3 = %d, C4 = %d, siempre ninguna = %d; quedan %d personas ===\n",
            length(c2), length(c3), length(c4), length(siempre_ninguna), n_distinct(base$session_id)))


# ---- 5. % de veces elegido por nivel (medias marginales) ----

# Solo los departamentos (sin la fila "ninguna"). Un nivel que no
# importa queda cerca del promedio general
deptos <- base %>% filter(ninguna == 0)
media_marginal <- deptos %>%
  pivot_longer(c(alquiler_mensual, distrito, metraje, antiguedad_y_ascensor,
                 transporte_al_trabajo_estudio), names_to = "atributo", values_to = "nivel") %>%
  group_by(atributo, nivel) %>% summarise(pct_elegido = 100 * mean(elegida), .groups = "drop")
cat(sprintf("\n=== 5. %% de veces elegido por nivel (promedio general: %.1f%%) ===\n",
            100 * mean(deptos$elegida)))
print(media_marginal %>% mutate(pct_elegido = round(pct_elegido, 1)), n = Inf)


# ---- 6. Modelo base: logit condicional con "ninguna" ---------

# Cada tarea tiene 4 filas: los 3 departamentos y "ninguna"
formula_cbc <- as.formula(paste("elegida ~", paste(X_COLS, collapse = " + "),
                                "+ strata(tarea_id)"))
fit_base <- clogit(formula_cbc, data = base)
b <- coef(fit_base); V <- vcov(fit_base)
res_base <- data.frame(termino = NOMBRES, beta = b,
                       li = b - 1.96 * sqrt(diag(V)), ls = b + 1.96 * sqrt(diag(V)))
cat("\n=== 6. Modelo base ===\n")
print(res_base %>% mutate(across(where(is.numeric), ~ round(.x, 2))), row.names = FALSE)


# ---- 7. Importancia de cada atributo -------------------------

# Rango = diferencia entre el mejor y el peor nivel; importancia = % del total
rango <- c(alquiler   = abs(unname(b["alquiler"])) * (3.5 - 1.5),     # de 1500 a 3500
           distrito   = diff(range(c(0, b[c("jesus_maria", "surquillo", "lince")]))),
           metraje    = diff(range(c(0, b[c("m75", "m100")]))),
           antiguedad = diff(range(c(0, b[c("antig_5_15", "antiguo")]))),
           transporte = diff(range(c(0, b[c("transp_5_15", "transp_15")]))))
cat("\n=== 7. Importancia de cada atributo (%) ===\n")
print(round(100 * rango / sum(rango), 1))


# ---- 8. Disposición a pagar (WTP) con IC ----------------------

# WTP de a = -beta_a / beta_alquiler (x 1000 porque el alquiler va en
# miles); error estándar por el método delta
wtp <- function(b, V, a) {
  r  <- -b[a] / b["alquiler"]
  g  <- c(-1 / b["alquiler"], b[a] / b["alquiler"]^2)               # derivadas
  se <- sqrt(t(g) %*% V[c(a, "alquiler"), c(a, "alquiler")] %*% g)
  c(soles = 1000 * r, se = 1000 * se)
}
tabla_wtp <- function(fit) {
  w <- t(sapply(X_COLS[-(1:2)], function(a) wtp(coef(fit), vcov(fit), a)))
  data.frame(termino = NOMBRES[-(1:2)], soles = w[, 1], se = w[, 2],
             li = w[, 1] - 1.96 * w[, 2], ls = w[, 1] + 1.96 * w[, 2])
}
wtp_base <- tabla_wtp(fit_base)
cat("\n=== 8. Disposición a pagar (soles al mes) ===\n")
print(wtp_base %>% select(-se) %>% mutate(across(where(is.numeric), round)), row.names = FALSE)


# ---- 9. AMCE por regresión lineal ----------------------------

# Solo los departamentos: elegida (0/1) sobre los niveles de cada
# atributo; errores estándar agrupados por persona
amce_datos <- deptos %>% mutate(
  alquiler_mensual = factor(alquiler_mensual, levels = c("S/ 1500", "S/ 2500", "S/ 3500")),
  distrito = factor(distrito, levels = c("San Miguel", "Jesús María", "Surquillo", "Lince")),
  metraje = factor(metraje, levels = c("50 m²", "75 m²", "100 m²")),
  antiguedad_y_ascensor = factor(antiguedad_y_ascensor,
                                 levels = c("Nuevo con ascensor", "5-15 años con ascensor",
                                            "Antiguo sin ascensor")),
  transporte_al_trabajo_estudio = factor(transporte_al_trabajo_estudio,
                                         levels = c("<5 min caminando al metro/metropolitano",
                                                    "5-15 min", ">15 min")))
fit_amce <- lm(elegida ~ alquiler_mensual + distrito + metraje + antiguedad_y_ascensor +
                 transporte_al_trabajo_estudio, data = amce_datos)
se_cl <- sqrt(diag(vcovCL(fit_amce, cluster = ~ session_id)))
amce <- data.frame(termino = names(coef(fit_amce)), amce = 100 * coef(fit_amce),
                   li = 100 * (coef(fit_amce) - 1.96 * se_cl),
                   ls = 100 * (coef(fit_amce) + 1.96 * se_cl))[-1, ]     # sin constante
cat("\n=== 9. AMCE (puntos porcentuales frente a la referencia) ===\n")
print(amce %>% mutate(across(where(is.numeric), ~ round(.x, 1))), row.names = FALSE)

g_amce <- ggplot(amce, aes(amce, factor(termino, levels = rev(termino)))) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y") +
  geom_point(size = 3, color = "#1E4266") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Puntos porcentuales frente al nivel de referencia", y = NULL) +
  theme_minimal()
print(g_amce)
ggsave("amce-experimento.pdf", g_amce, width = 7, height = 4.5)


# ---- 10. Diferencias entre grupos observados -----------------

# El modelo base, una vez por grupo. Se comparan las WTP (no los beta:
# la escala del error puede cambiar entre grupos y el cociente la cancela)
grupo <- base %>% distinct(session_id, genero) %>% filter(genero %in% c("Mujer", "Hombre"))
base_g <- base %>% inner_join(grupo, by = c("session_id", "genero"))
wtp_m <- tabla_wtp(clogit(formula_cbc, data = filter(base_g, genero == "Mujer")))
wtp_h <- tabla_wtp(clogit(formula_cbc, data = filter(base_g, genero == "Hombre")))
dif_grupos <- data.frame(termino = wtp_m$termino, Mujer = wtp_m$soles, Hombre = wtp_h$soles,
                         diferencia = wtp_m$soles - wtp_h$soles,
                         z = (wtp_m$soles - wtp_h$soles) / sqrt(wtp_m$se^2 + wtp_h$se^2))
cat(sprintf("\n=== 10. WTP de mujeres (%d) y hombres (%d) ===\n",
            sum(grupo$genero == "Mujer"), sum(grupo$genero == "Hombre")))
print(dif_grupos %>% mutate(across(c(Mujer, Hombre, diferencia), round),
                            z = round(z, 1)), row.names = FALSE)


# ---- 11. Clases latentes -------------------------------------

# C grupos no observados, cada uno con sus propias valoraciones.
# Se maximiza la verosimilitud por persona:
#   L_n = sum_c pi_c * prod_t P(elección_nt | beta^(c))
Xm  <- as.matrix(base[, X_COLS])
tid <- match(base$tarea_id, unique(base$tarea_id))
pid <- match(base$session_id, unique(base$session_id))
pid_tarea <- pid[!duplicated(tid)]
eleg <- base$elegida == 1
P <- length(X_COLS)

ll_tarea <- function(b) {            # log P de lo elegido, por tarea
  v <- as.vector(Xm %*% b)
  v[eleg] - log(rowsum(exp(v), tid, reorder = FALSE))
}
ll_persona <- function(b) as.vector(rowsum(ll_tarea(b), pid_tarea, reorder = FALSE))

lc_negll <- function(theta, C) {
  B <- matrix(theta[1:(P * C)], P, C)
  g <- c(0, theta[-(1:(P * C))]); pi_c <- exp(g) / sum(exp(g))
  L <- sapply(1:C, function(c) ll_persona(B[, c])) + rep(log(pi_c), each = max(pid))
  m <- apply(L, 1, max)
  -sum(m + log(rowSums(exp(L - m))))
}

ajustar_lc <- function(C, intentos = 5) {
  mejores <- NULL
  for (s in 1:intentos) {
    th0 <- c(rep(b, C) + rnorm(P * C, 0, 0.5), rep(0, C - 1))
    o <- optim(th0, lc_negll, C = C, method = "BFGS", control = list(maxit = 1000))
    if (is.null(mejores) || o$value < mejores$value) mejores <- o
  }
  npar <- P * C + C - 1
  mejores$BIC <- 2 * mejores$value + npar * log(max(pid))
  mejores
}

lc <- lapply(1:3, ajustar_lc)
cat("\n=== 11. Clases latentes ===\n")
print(data.frame(clases = 1:3, logLik = -sapply(lc, `[[`, "value"),
                 BIC = sapply(lc, `[[`, "BIC")))

# Modelo de 2 clases: valoraciones y WTP de cada clase
B2  <- matrix(lc[[2]]$par[1:(2 * P)], P, 2, dimnames = list(X_COLS, NULL))
pi2 <- exp(c(0, lc[[2]]$par[2 * P + 1])); pi2 <- pi2 / sum(pi2)
clases <- data.frame(termino = NOMBRES, clase1 = B2[, 1], clase2 = B2[, 2],
                     wtp1 = -1000 * B2[, 1] / B2["alquiler", 1],
                     wtp2 = -1000 * B2[, 2] / B2["alquiler", 2])
clases[1:2, c("wtp1", "wtp2")] <- NA
cat(sprintf("Tamaño de las clases: %.0f%% y %.0f%%\n", 100 * pi2[1], 100 * pi2[2]))
print(clases %>% mutate(across(c(clase1, clase2), ~ round(.x, 2)),
                        across(c(wtp1, wtp2), round)), row.names = FALSE)


# ---- 12. Hierarchical Bayes ----------------------------------

# Cada persona tiene su propio vector de valoraciones, que proviene de
# una distribución común normal: beta^(n) ~ N(beta_bar, Sigma).
# Se estima por MCMC con bayesm. Cada tarea es una elección entre 4.
personas <- unique(base$session_id)
lgtdata <- lapply(personas, function(s) {
  d <- base[base$session_id == s, ]
  list(y = as.vector(tapply(d$elegida, d$tarea, which.max)),   # 1-3 o 4 (ninguna)
       X = as.matrix(d[, X_COLS]))
})
cat("\n=== 12. Hierarchical Bayes (puede tardar 1 a 3 minutos) ===\n")
hb <- rhierMnlRwMixture(Data  = list(p = J + 1, lgtdata = lgtdata),
                        Prior = list(ncomp = 1),
                        Mcmc  = list(R = 20000, keep = 10, nprint = 0))
quema <- 1:(dim(hb$betadraw)[3] / 2)                          # primera mitad: calentamiento
beta_ind <- apply(hb$betadraw[, , -quema], c(1, 2), mean)     # media posterior por persona
colnames(beta_ind) <- X_COLS

# WTP por persona (mediana y cuartiles en la muestra)
wtp_ind <- -1000 * beta_ind[, X_COLS[-(1:2)]] / beta_ind[, "alquiler"]
resumen_hb <- data.frame(termino = NOMBRES[-(1:2)],
                         p25 = apply(wtp_ind, 2, quantile, 0.25),
                         mediana = apply(wtp_ind, 2, median),
                         p75 = apply(wtp_ind, 2, quantile, 0.75))
print(resumen_hb %>% mutate(across(where(is.numeric), round)), row.names = FALSE)
cat(sprintf("Alquiler: beta por persona entre %.2f y %.2f (percentiles 10 y 90)\n",
            quantile(beta_ind[, "alquiler"], 0.1), quantile(beta_ind[, "alquiler"], 0.9)))


# ---- 13. Simulador de mercado -------------------------------

# Tres departamentos en oferta y la opción de no alquilar ninguno.
# % de preferencia = probabilidad de elección promedio.
mercado <- data.frame(
  alternativa = c("A", "B", "C", "ninguna"),
  alquiler_mensual = c("S/ 1500", "S/ 2500", "S/ 3500", ""),
  distrito = c("San Miguel", "Jesús María", "Lince", ""),
  metraje = c("50 m²", "75 m²", "100 m²", ""),
  antiguedad_y_ascensor = c("Antiguo sin ascensor", "5-15 años con ascensor", "Nuevo con ascensor", ""),
  transporte_al_trabajo_estudio = c(">15 min", "5-15 min", "<5 min caminando al metro/metropolitano", ""))

simular <- function(m) {
  X <- as.matrix(codificar(m)[, X_COLS])
  p_logit <- exp(X %*% b) / sum(exp(X %*% b))
  U <- exp(X %*% t(beta_ind))                                   # una columna por persona
  p_hb <- rowMeans(U / matrix(colSums(U), nrow(U), ncol(U), byrow = TRUE))
  data.frame(alternativa = m$alternativa, logit = 100 * p_logit, hb = 100 * p_hb)
}
escenario_1 <- simular(mercado)
mercado_2 <- mercado; mercado_2$alquiler_mensual[3] <- "S/ 2500"     # C baja a 2500
escenario_2 <- simular(mercado_2)
cat("\n=== 13. Simulador: % de preferencia ===\n")
print(data.frame(alternativa = escenario_1$alternativa,
                 logit_antes = escenario_1$logit, logit_despues = escenario_2$logit,
                 hb_antes = escenario_1$hb, hb_despues = escenario_2$hb) %>%
        mutate(across(where(is.numeric), ~ round(.x, 1))), row.names = FALSE)


# ---- 14. Guardar resultados ---------------------------------

write.csv(res_base, "resultados-modelo-base.csv", row.names = FALSE)
write.csv(wtp_base, "resultados-wtp.csv", row.names = FALSE)
write.csv(data.frame(session_id = personas, beta_ind), "valoraciones-individuales-hb.csv",
          row.names = FALSE)
cat("\n=== Análisis completado ===\n")
