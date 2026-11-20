# =============================================================
# Analisis exhaustivo del experimento vivo endorsement
# Curso 1INT46 . Bloque 3 . Semana 4 . FCCSS PUCP . 2026-2
# =============================================================
#
# Este script ejecuta el analisis completo del endorsement
# experiment recolectado con la app Shiny:
#
#   1) Lectura y validacion.
#   2) Descriptivos por brazo + balance de covariables.
#   3) ATE aritmetico con SE analitico e IC 95%.
#   4) t-test de Welch.
#   5) Permutation test no parametrico.
#   6) Regresion con covariables (ideologia + check).
#   7) Interaccion tratamiento x ideologia.
#   8) Efectos marginales por subgrupo (metodo delta).
#   9) Manipulation check: tasa de correctos por brazo.
#  10) Ceiling y floor en la Likert.
#  11) Bootstrap del ATE.
#  12) Sensibilidad: jackknife.
#  13) MDE + N requerido para poder = 0.80.
#  14) Visualizaciones.
#  15) Tabla resumen consolidada.
#  16) Guia interpretativa.
# =============================================================


# ---- Configuracion ------------------------------------------

ARCHIVO_RESPUESTAS <- "Experimento_1.xlsx"
HOJA_RESPUESTAS    <- "endorsement_s4"
ESCALA_MIN         <- 1L
ESCALA_MAX         <- 7L
B_BOOT             <- 500
B_PERM             <- 1000
ALPHA              <- 0.05


# ---- Librerias ----------------------------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "broom", "ggplot2",
          "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(readxl)
library(dplyr)
library(tidyr)
library(broom)
library(ggplot2)
library(knitr)

if (!interactive()) grDevices::pdf(NULL)
set.seed(20260910)


# =============================================================
# 1) Lectura y validacion
# =============================================================

if (!file.exists(ARCHIVO_RESPUESTAS)) {
  stop("No encuentro '", ARCHIVO_RESPUESTAS, "'. Descargalo del ",
       "Sheet o corre primero simular_ejemplo.R.")
}

datos <- read_excel(ARCHIVO_RESPUESTAS, sheet = HOJA_RESPUESTAS) %>%
  mutate(
    tratamiento = as.integer(tratamiento),
    ideologia   = as.integer(ideologia),
    apoyo       = as.integer(apoyo),
    check_visto = suppressWarnings(as.integer(check_visto))
  ) %>%
  filter(!is.na(tratamiento), !is.na(apoyo))

stopifnot(
  all(datos$tratamiento %in% c(0, 1)),
  all(datos$apoyo >= ESCALA_MIN & datos$apoyo <= ESCALA_MAX)
)

n_total <- nrow(datos)
n_t     <- sum(datos$tratamiento == 1)
n_c     <- sum(datos$tratamiento == 0)

cat("=== 1. Lectura y validacion ================================\n")
cat(sprintf("N total valido: %d (control=%d, tratamiento=%d)\n\n",
            n_total, n_c, n_t))


# =============================================================
# 2) Descriptivos y balance
# =============================================================

cat("=== 2. Descriptivos y balance ==============================\n")

resumen <- datos %>%
  group_by(brazo) %>%
  summarise(
    n     = n(),
    media = mean(apoyo),
    sd    = sd(apoyo),
    min   = min(apoyo),
    max   = max(apoyo),
    .groups = "drop"
  )
print(kable(resumen, digits = 3,
            caption = "Apoyo por brazo"))

# Balance de asignacion (proporcion tratamiento ~ 0.5)
bt <- binom.test(n_t, n_total, p = 0.5)
cat(sprintf("\nProporcion en tratamiento: %.3f (IC95%%: [%.3f, %.3f])\n",
            n_t / n_total, bt$conf.int[1], bt$conf.int[2]))
cat(sprintf("Test binomial vs. 0.5: p = %.3f\n\n", bt$p.value))

# Balance de covariables observadas (ideologia)
if (!all(is.na(datos$ideologia))) {
  tt_ideo <- t.test(ideologia ~ tratamiento, data = datos)
  cat(sprintf("Balance ideologia entre brazos: t=%.2f, p=%.3f\n",
              tt_ideo$statistic, tt_ideo$p.value))
  cat(sprintf("  Media control:     %.3f\n",
              mean(datos$ideologia[datos$tratamiento == 0],
                   na.rm = TRUE)))
  cat(sprintf("  Media tratamiento: %.3f\n\n",
              mean(datos$ideologia[datos$tratamiento == 1],
                   na.rm = TRUE)))
}


# =============================================================
# 3) ATE aritmetico con SE analitico e IC 95%
# =============================================================

cat("=== 3. ATE aritmetico ======================================\n")

m_t <- mean(datos$apoyo[datos$tratamiento == 1])
m_c <- mean(datos$apoyo[datos$tratamiento == 0])
v_t <- var(datos$apoyo[datos$tratamiento == 1])
v_c <- var(datos$apoyo[datos$tratamiento == 0])

ate     <- m_t - m_c
se_ate  <- sqrt(v_t / n_t + v_c / n_c)
z       <- qnorm(1 - ALPHA / 2)
ic_ate  <- ate + c(-1, 1) * z * se_ate
p_ate   <- 2 * (1 - pnorm(abs(ate / se_ate)))

cat(sprintf("ATE (m_1 - m_0):    %.4f\n", ate))
cat(sprintf("SE analitico:       %.4f\n", se_ate))
cat(sprintf("IC 95%% (normal):    [%.4f, %.4f]\n",
            ic_ate[1], ic_ate[2]))
cat(sprintf("p-value (dos colas): %.4f\n\n", p_ate))


# =============================================================
# 4) t-test de Welch
# =============================================================

cat("=== 4. t-test de Welch =====================================\n")

if (n_t >= 2 && n_c >= 2) {
  tt <- t.test(apoyo ~ tratamiento, data = datos)
  dif_tt <- unname(diff(tt$estimate))
  ic_tt  <- c(-tt$conf.int[2], -tt$conf.int[1])
  cat(sprintf("Diferencia (m_1 - m_0): %.4f\n", dif_tt))
  cat(sprintf("IC 95%%:                  [%.4f, %.4f]\n",
              ic_tt[1], ic_tt[2]))
  cat(sprintf("p-value:                %.4f\n\n", tt$p.value))
} else {
  cat("Muestra insuficiente.\n\n"); tt <- NULL
}


# =============================================================
# 5) Permutation test
# =============================================================

cat("=== 5. Permutation test ====================================\n")

perm_stats <- replicate(B_PERM, {
  trat_perm <- sample(datos$tratamiento)
  mean(datos$apoyo[trat_perm == 1]) -
    mean(datos$apoyo[trat_perm == 0])
})
p_perm <- mean(abs(perm_stats) >= abs(ate))
cat(sprintf("B = %d permutaciones\n", B_PERM))
cat(sprintf("p-value (dos colas): %.4f\n\n", p_perm))


# =============================================================
# 6) Regresion con covariables
# =============================================================

cat("=== 6. Regresion con covariables ===========================\n")

if (!all(is.na(datos$ideologia))) {
  # Modelo sin interaccion: asume efecto homogeneo del endoso.
  # Si hay heterogeneidad real, este ATE se sesga cuando hay
  # imbalance de ideologia entre brazos (aunque sea por azar).
  m_cov <- lm(apoyo ~ tratamiento + ideologia, data = datos)
  cat("Modelo sin interaccion (asume efecto homogeneo):\n")
  print(kable(tidy(m_cov, conf.int = TRUE), digits = 4))

  # ATE marginal correcto: efecto en la media de ideologia,
  # con modelo que INCLUYE la interaccion. Sirve como puente
  # entre el aritmetico (sin covariables) y el modelo estructural.
  ideo_media <- mean(datos$ideologia, na.rm = TRUE)
  m_cov_int <- lm(apoyo ~ tratamiento * I(ideologia - ideo_media),
                  data = datos)
  cat(sprintf("\nModelo con interaccion, centrado en ideologia = %.2f (media muestral):\n",
              ideo_media))
  cat("(el coef 'tratamiento' es ahora el ATE promedio bien identificado)\n")
  print(kable(tidy(m_cov_int, conf.int = TRUE), digits = 4))
} else {
  m_cov <- lm(apoyo ~ tratamiento, data = datos)
  m_cov_int <- NULL
  cat("(sin ideologia; solo tratamiento):\n")
  print(kable(tidy(m_cov, conf.int = TRUE), digits = 4))
}


# =============================================================
# 7) Interaccion tratamiento x ideologia
# =============================================================

cat("\n=== 7. Interaccion tratamiento x ideologia =================\n")

if (!all(is.na(datos$ideologia))) {
  m_het <- lm(apoyo ~ tratamiento * ideologia, data = datos)
  print(kable(tidy(m_het, conf.int = TRUE), digits = 4))
} else {
  m_het <- NULL
  cat("(no hay ideologia observada; sin heterogeneidad)\n")
}


# =============================================================
# 8) Efectos marginales por subgrupo (delta method)
# =============================================================

cat("\n=== 8. Efectos por subgrupo ideologico =====================\n")

if (!is.null(m_het)) {
  coefs <- coef(m_het)
  vcov_h <- vcov(m_het)
  efecto_endoso <- function(i) {
    coefs["tratamiento"] +
      coefs["tratamiento:ideologia"] * i
  }
  se_efecto <- function(i) {
    va  <- vcov_h["tratamiento", "tratamiento"]
    vb  <- vcov_h["tratamiento:ideologia",
                  "tratamiento:ideologia"]
    cab <- vcov_h["tratamiento",
                  "tratamiento:ideologia"]
    sqrt(va + i^2 * vb + 2 * i * cab)
  }
  # Escala 1-7 (nuestra encuesta): izquierda=2, centro=4, derecha=6
  subgrupos <- data.frame(
    etiqueta  = c("Izquierda", "Centro", "Derecha"),
    ideologia = c(2, 4, 6)
  ) %>%
    mutate(
      efecto    = sapply(ideologia, efecto_endoso),
      se        = sapply(ideologia, se_efecto),
      conf.low  = efecto - z * se,
      conf.high = efecto + z * se
    )
  print(kable(subgrupos, digits = 3,
              caption = "Efecto marginal por posicion ideologica"))
} else {
  subgrupos <- NULL
}


# =============================================================
# 9) Manipulation check (comprension del estimulo)
# =============================================================

cat("\n=== 9. Manipulation check ==================================\n")

if (!all(is.na(datos$check_visto))) {
  datos <- datos %>%
    mutate(check_ok = as.integer(check_visto == tratamiento))
  tabla_check <- datos %>%
    group_by(brazo) %>%
    summarise(
      n            = n(),
      tasa_correct = mean(check_ok, na.rm = TRUE),
      tasa_no_rec  = mean(is.na(check_visto)),
      .groups      = "drop"
    )
  print(kable(tabla_check, digits = 3,
              caption = "Tasa de manipulation check por brazo"))

  tasa_global <- mean(datos$check_ok, na.rm = TRUE)
  cat(sprintf("\nTasa global de check correcto: %.1f%%\n",
              100 * tasa_global))
  if (tasa_global < 0.70) {
    cat("ALERTA: bajo (<70%%). El estimulo puede no estar ",
        "siendo procesado por gran parte de la muestra.\n", sep = "")
  } else if (tasa_global < 0.85) {
    cat("Aceptable (70-85%%). Reporta como diagnostico.\n")
  } else {
    cat("OK: alto (>=85%%). El estimulo se procesa bien.\n")
  }
  cat("Nota: NO condicionar el ATE principal en check_ok ",
      "(Aronow-Baron-Pinson 2019).\n\n", sep = "")
} else {
  cat("(no hay manipulation check observado)\n\n")
}


# =============================================================
# 10) Ceiling y floor en la Likert
# =============================================================

cat("=== 10. Ceiling y floor en Likert ==========================\n")

tab_extr <- datos %>%
  group_by(brazo) %>%
  summarise(
    n        = n(),
    en_min   = mean(apoyo == ESCALA_MIN),
    en_max   = mean(apoyo == ESCALA_MAX),
    en_centr = mean(apoyo == 4),
    .groups  = "drop"
  )
print(kable(tab_extr, digits = 3,
            caption = "Proporcion en extremos de la Likert"))

prop_extr <- mean(datos$apoyo %in% c(ESCALA_MIN, ESCALA_MAX))
cat(sprintf("\nExtremos combinados (1 o 7): %.1f%%\n",
            100 * prop_extr))
if (prop_extr < 0.20) {
  cat("OK: distribucion balanceada, hay varianza para estimar el ATE.\n")
} else if (prop_extr < 0.40) {
  cat("ALERTA: 20-40%% en extremos, revisar sensibilidad del outcome.\n")
} else {
  cat("PROBLEMA: >40%% en extremos, el outcome esta comprimido.\n")
}


# =============================================================
# 11) Bootstrap del ATE
# =============================================================

cat("\n=== 11. Bootstrap del ATE ==================================\n")

boot_ate <- replicate(B_BOOT, {
  idx <- sample(seq_len(n_total), n_total, replace = TRUE)
  d   <- datos[idx, ]
  mean(d$apoyo[d$tratamiento == 1]) -
    mean(d$apoyo[d$tratamiento == 0])
})
ic_boot <- quantile(boot_ate, c(ALPHA / 2, 1 - ALPHA / 2),
                    na.rm = TRUE)
cat(sprintf("B = %d, media = %.4f, SE = %.4f, IC 95%% = [%.4f, %.4f]\n\n",
            B_BOOT, mean(boot_ate, na.rm = TRUE),
            sd(boot_ate, na.rm = TRUE),
            ic_boot[1], ic_boot[2]))


# =============================================================
# 12) Sensibilidad: jackknife
# =============================================================

cat("=== 12. Sensibilidad (jackknife) ===========================\n")

jk <- vapply(seq_len(n_total), function(i) {
  d <- datos[-i, ]
  mean(d$apoyo[d$tratamiento == 1]) -
    mean(d$apoyo[d$tratamiento == 0])
}, numeric(1))
cat(sprintf("ATE (original):      %.4f\n", ate))
cat(sprintf("ATE (min jackknife): %.4f\n", min(jk)))
cat(sprintf("ATE (max jackknife): %.4f\n", max(jk)))
cat(sprintf("Cambia signo? %s\n\n",
            if (any(sign(jk) != sign(ate) & sign(jk) != 0))
              "SI (fragil)" else "NO (estable)"))


# =============================================================
# 13) MDE + N requerido
# =============================================================

cat("=== 13. MDE + N requerido ==================================\n")

z_pow <- qnorm(0.80)
mde   <- (z + z_pow) * sqrt(v_t / n_t + v_c / n_c)
cat(sprintf("MDE (alpha=%.2f, poder=0.80): %.4f\n", ALPHA, mde))
cat(sprintf("Ratio ATE / MDE:              %.2f\n\n",
            abs(ate) / mde))

if (abs(ate) > 1e-6) {
  v_pool <- ((n_t - 1) * v_t + (n_c - 1) * v_c) /
            (n_t + n_c - 2)
  n_req  <- ceiling(2 * v_pool * ((z + z_pow) / ate)^2)
  cat(sprintf("N requerido por brazo:  %d\n", n_req))
  cat(sprintf("N total requerido:      %d\n", 2 * n_req))
  cat(sprintf("N actual por brazo:     %d\n\n",
              round((n_t + n_c) / 2)))
}


# =============================================================
# 14) Visualizaciones
# =============================================================

cat("=== 14. Visualizaciones ====================================\n")

paleta <- c("Sin endoso" = "#5A6472", "Con endoso MEF" = "#1E4266")

g1 <- ggplot(datos, aes(x = as.factor(apoyo), fill = brazo)) +
  geom_bar(position = "dodge", alpha = 0.85) +
  scale_fill_manual(values = paleta) +
  labs(title = "Distribucion del apoyo por brazo",
       subtitle = paste0("Endorsement experiment; n = ", n_total),
       x = "Apoyo (Likert 1-7)", y = "Frecuencia", fill = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
print(g1)

if (!is.null(subgrupos)) {
  g2 <- ggplot(subgrupos, aes(x = efecto, y = etiqueta)) +
    geom_vline(xintercept = 0, linetype = "dashed",
               color = "grey40") +
    geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                  width = 0.15, color = "#1E4266",
                  orientation = "y") +
    geom_point(size = 3.5, color = "#1E4266") +
    labs(title = "Efecto del endoso del MEF por ideologia",
         subtitle = "Efecto marginal (IC 95 %) por subgrupo",
         x = "Cambio en apoyo (Likert 1-7)", y = NULL) +
    theme_minimal(base_size = 11)
  print(g2)
}

g3 <- ggplot(tibble(ate_b = boot_ate), aes(x = ate_b)) +
  geom_histogram(bins = 30, fill = "#1E4266", alpha = 0.85) +
  geom_vline(xintercept = ate, color = "#8B2E1F",
             linewidth = 0.8) +
  geom_vline(xintercept = unname(ic_boot), linetype = "dashed",
             color = "#5A6472") +
  labs(title = "Distribucion bootstrap del ATE",
       subtitle = paste0("B = ", B_BOOT, "; linea roja = ATE"),
       x = "ATE bootstrap", y = "Frecuencia") +
  theme_minimal(base_size = 11)
print(g3)


# =============================================================
# 15) Tabla resumen consolidada
# =============================================================

cat("\n=== 15. Tabla resumen de todos los estimadores =============\n")

filas <- list(
  data.frame(metodo = "Aritmetico (m_1 - m_0)",
             estimado = ate, se = se_ate,
             ic_inf = ic_ate[1], ic_sup = ic_ate[2], p = p_ate)
)
if (!is.null(tt)) {
  filas[[length(filas) + 1]] <- data.frame(
    metodo = "t-test Welch", estimado = dif_tt, se = NA_real_,
    ic_inf = ic_tt[1], ic_sup = ic_tt[2], p = tt$p.value)
}
filas[[length(filas) + 1]] <- data.frame(
  metodo = "Permutation test", estimado = ate, se = NA_real_,
  ic_inf = NA_real_, ic_sup = NA_real_, p = p_perm)
filas[[length(filas) + 1]] <- data.frame(
  metodo = "Bootstrap percentil",
  estimado = mean(boot_ate, na.rm = TRUE),
  se = sd(boot_ate, na.rm = TRUE),
  ic_inf = ic_boot[1], ic_sup = ic_boot[2], p = NA_real_)
tid_cov <- tidy(m_cov, conf.int = TRUE) %>%
  filter(term == "tratamiento")
filas[[length(filas) + 1]] <- data.frame(
  metodo = "OLS sin interaccion",
  estimado = tid_cov$estimate, se = tid_cov$std.error,
  ic_inf = tid_cov$conf.low, ic_sup = tid_cov$conf.high,
  p = tid_cov$p.value)

if (!is.null(m_cov_int)) {
  tid_int <- tidy(m_cov_int, conf.int = TRUE) %>%
    filter(term == "tratamiento")
  filas[[length(filas) + 1]] <- data.frame(
    metodo = "OLS con interaccion (centrado)",
    estimado = tid_int$estimate, se = tid_int$std.error,
    ic_inf = tid_int$conf.low, ic_sup = tid_int$conf.high,
    p = tid_int$p.value)
}
tabla_resumen <- do.call(rbind, filas)
rownames(tabla_resumen) <- NULL
tabla_resumen$ic_inf <- unname(tabla_resumen$ic_inf)
tabla_resumen$ic_sup <- unname(tabla_resumen$ic_sup)
print(kable(tabla_resumen, digits = 4, row.names = FALSE,
            caption = "ATE por metodo"))


# =============================================================
# 16) Guia interpretativa
# =============================================================

cat("\n=== 16. Puntos para discutir con la clase ==================\n")
cat("
- El ATE aritmetico = diferencia de medias de apoyo entre brazos.
  Es lo que mide el 'efecto del endoso' del MEF sobre la propuesta.
- t-test Welch, permutation e IC bootstrap deberian coincidir en
  su conclusion sobre H0: ATE = 0.
- La regresion con ideologia como control suele apretar el IC.
  ATENCION: si el modelo omite la interaccion pero hay efecto
  heterogeneo real, el ATE se sesga cuando hay imbalance de
  ideologia entre brazos. Preferir el modelo con interaccion
  centrada en la media de ideologia para reportar el ATE.
- La INTERACCION tratamiento x ideologia es el hallazgo clave:
  si el coeficiente es positivo, el endoso amplifica el apoyo en
  la derecha y puede restarlo en la izquierda. Eso es POLARIZACION.
  Si es cero, el endoso es UNIFICADOR (mueve por igual a todos).
- El manipulation check reporta cuantos procesaron el estimulo.
  NO se usa para condicionar el ATE principal.
- Ceiling/floor >40%: la Likert esta comprimida, el ATE pierde
  poder. Considerar escala mas fina o outcome binario.
- MDE responde 'que efecto minimo era detectable con este n'.
- N requerido responde 'cuanto n necesitaria para detectar el ATE
  observado con poder 0.80'.
")
