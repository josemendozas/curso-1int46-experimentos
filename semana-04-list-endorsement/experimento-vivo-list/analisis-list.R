# =============================================================
# Analisis exhaustivo del experimento en vivo - 1INT46 Semana 4
# List experiment (copiar en examen universitario)
# Curso 1INT46 . Bloque 3 . FCCSS PUCP . 2026-2
# =============================================================
#
# Este script ejecuta TODOS los analisis que se pueden hacer
# sobre un list experiment con solo la variable n_items y el
# indicador de tratamiento:
#
#   1) Lectura y validacion.
#   2) Descriptivos y balance (n por brazo, test binomial de la
#      aleatorizacion, tabla de contingencia).
#   3) Estimador aritmetico pi_hat = bar Y_1 - bar Y_0
#      con SE analitico e IC 95%.
#   4) t-test de dos muestras (comparacion con SE analitico).
#   5) Permutation test (H0: pi = 0, no parametrico).
#   6) ictreg lineal (Blair-Imai 2012, metodo linear).
#   7) ictreg ML constrained vs no constrained (test de
#      "no design effect" via razon de verosimilitudes).
#   8) ictreg con covariable + predicted prevalence por subgrupo.
#   9) Diagnostico detallado de ceiling y floor.
#  10) Bootstrap no parametrico del pi_hat.
#  11) Sensibilidad: jackknife (dejar uno fuera) del pi_hat.
#  12) MDE analitico + N requerido para pi_hat observado.
#  13) Estimacion directa hipotetica vs list para ilustrar sesgo
#      por deseabilidad social.
#  14) Visualizaciones: distribucion por brazo, IC del efecto por
#      metodo, distribucion bootstrap.
#  15) Tabla resumen consolidada de todos los estimadores.
#  16) Guia interpretativa para discusion en clase.
#
# Como bajar el Excel (antes de correr este script):
#   - Abrir el Google Sheet donde caen las respuestas.
#   - Menu Archivo > Descargar > Microsoft Excel (.xlsx).
#   - Guardarlo con el nombre / ruta que apunta ARCHIVO_RESPUESTAS.
#
# Para testear el script antes de la clase con datos simulados,
# correr primero simular_ejemplo.R (deja un xlsx local).
# =============================================================


# ---- Configuracion ------------------------------------------

ARCHIVO_RESPUESTAS <- "Experimento_1.xlsx"
HOJA_RESPUESTAS    <- "semana04"
J                  <- 4       # numero de items no sensibles
B_BOOT             <- 500     # replicas bootstrap
ALPHA              <- 0.05    # nivel de significancia


# ---- Librerias ----------------------------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "broom", "ggplot2",
          "knitr", "scales")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(readxl)
library(dplyr)
library(tidyr)
library(broom)
library(ggplot2)
library(knitr)
library(scales)

# Paquete `list` (Blair-Imai 2012) opcional. Si no carga (falta
# arm/TMB/etc.), el analisis salta las secciones de ictreg y usa
# solo lm base para prevalencia con covariables.
usar_ictreg <- tryCatch({
  suppressPackageStartupMessages(library(list))
  TRUE
}, error = function(e) {
  message("Paquete 'list' no disponible: se omiten secciones ictreg (",
          conditionMessage(e), ").")
  FALSE
})

# En modo Rscript, evitar Rplots.pdf de basura.
if (!interactive()) grDevices::pdf(NULL)

set.seed(20260910)


# =============================================================
# 1) Lectura y validacion
# =============================================================

if (!file.exists(ARCHIVO_RESPUESTAS)) {
  stop("No encuentro '", ARCHIVO_RESPUESTAS, "'. Descargalo del ",
       "Sheet (Archivo > Descargar > Excel .xlsx) y actualiza ",
       "la ruta arriba, o corre primero simular_ejemplo.R.")
}

datos <- read_excel(ARCHIVO_RESPUESTAS, sheet = HOJA_RESPUESTAS) %>%
  mutate(
    tratamiento = as.integer(tratamiento),
    n_items     = as.integer(n_items)
  ) %>%
  filter(!is.na(tratamiento), !is.na(n_items))

# Validaciones basicas
stopifnot(
  all(datos$tratamiento %in% c(0, 1)),
  all(datos$n_items >= 0),
  all(datos$n_items[datos$tratamiento == 0] <= J),
  all(datos$n_items[datos$tratamiento == 1] <= J + 1)
)

n_total <- nrow(datos)
n_t     <- sum(datos$tratamiento == 1)
n_c     <- sum(datos$tratamiento == 0)

cat("=== 1. Lectura y validacion ================================\n")
cat(sprintf("Archivo:        %s\n", ARCHIVO_RESPUESTAS))
cat(sprintf("Hoja:           %s\n", HOJA_RESPUESTAS))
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
    media = mean(n_items),
    sd    = sd(n_items),
    min   = min(n_items),
    max   = max(n_items),
    .groups = "drop"
  )
print(kable(resumen, digits = 3, caption = "Descriptivos por brazo"))

# Balance de la aleatorizacion: p_t deberia estar cerca de 0.5.
# Test binomial exacto para H0: p_t = 0.5.
bt <- binom.test(n_t, n_total, p = 0.5)
cat(sprintf("\nProporcion en tratamiento: %.3f (IC95%%: [%.3f, %.3f])\n",
            n_t / n_total, bt$conf.int[1], bt$conf.int[2]))
cat(sprintf("Test binomial vs. 0.5 (H0: aleatorizacion balanceada): p = %.3f\n\n",
            bt$p.value))

# Tabla de contingencia tratamiento x n_items
tab_conting <- table(datos$brazo, datos$n_items)
cat("Tabla de contingencia (brazo x n_items):\n")
print(tab_conting)

# Balance de covariables entre brazos (si hay). Corre un test
# apropiado para cada covariable observada: chi2 para categoricas,
# t.test para numericas. Objetivo: verificar que la aleatorizacion
# no dejo desbalances sistematicos.
covariables_obs <- setdiff(names(datos),
  c("timestamp", "session_id", "tratamiento", "brazo", "n_items"))
if (length(covariables_obs) > 0) {
  cat("\nBalance de covariables entre brazos:\n")
  bal_filas <- lapply(covariables_obs, function(v) {
    x <- datos[[v]]
    if (is.numeric(x) && length(unique(x)) > 2) {
      tt_bal <- tryCatch(
        t.test(x ~ datos$tratamiento), error = function(e) NULL)
      if (!is.null(tt_bal)) {
        return(data.frame(covariable = v, test = "t.test",
          p = tt_bal$p.value, stringsAsFactors = FALSE))
      }
    } else {
      tbl <- table(x, datos$tratamiento)
      chi <- tryCatch(chisq.test(tbl),
        error = function(e) NULL, warning = function(w) NULL)
      if (!is.null(chi)) {
        return(data.frame(covariable = v, test = "chi2",
          p = chi$p.value, stringsAsFactors = FALSE))
      }
    }
    NULL
  })
  bal_tabla <- do.call(rbind, bal_filas)
  if (!is.null(bal_tabla)) {
    print(kable(bal_tabla, digits = 4, row.names = FALSE,
                caption = "Test de balance por covariable (p < 0.05 sugiere desbalance)"))
  }
} else {
  cat("\n(no hay covariables adicionales para chequear balance)\n")
}


# =============================================================
# 3) Estimador aritmetico con SE analitico e IC 95%
# =============================================================

cat("\n=== 3. Estimador aritmetico ================================\n")

m_t <- mean(datos$n_items[datos$tratamiento == 1])
m_c <- mean(datos$n_items[datos$tratamiento == 0])
v_t <- var(datos$n_items[datos$tratamiento == 1])
v_c <- var(datos$n_items[datos$tratamiento == 0])

pi_hat <- m_t - m_c
se_pi  <- sqrt(v_t / n_t + v_c / n_c)
z      <- qnorm(1 - ALPHA / 2)
ic_pi  <- pi_hat + c(-1, 1) * z * se_pi
p_pi   <- 2 * (1 - pnorm(abs(pi_hat / se_pi)))

cat(sprintf("pi_hat (prevalencia estimada): %.4f\n", pi_hat))
cat(sprintf("SE analitico:                  %.4f\n", se_pi))
cat(sprintf("IC 95%% (normal):               [%.4f, %.4f]\n",
            ic_pi[1], ic_pi[2]))
cat(sprintf("p-value (dos colas):           %.4f\n\n", p_pi))


# =============================================================
# 4) t-test (comparacion con SE analitico)
# =============================================================

cat("=== 4. t-test de dos muestras (Welch) ======================\n")

if (n_t >= 2 && n_c >= 2) {
  tt <- t.test(n_items ~ tratamiento, data = datos)
  # t.test devuelve estimate = (mean group 0, mean group 1) y
  # conf.int corresponde a mean0 - mean1. Invertimos el signo del
  # IC para reportar en la direccion mean1 - mean0 (= pi_hat).
  dif_tt <- unname(diff(tt$estimate))   # mean1 - mean0
  ic_tt  <- c(-tt$conf.int[2], -tt$conf.int[1])
  cat(sprintf("Diferencia (m_1 - m_0):    %.4f\n", dif_tt))
  cat(sprintf("IC 95%% del t-test:          [%.4f, %.4f]\n",
              ic_tt[1], ic_tt[2]))
  cat(sprintf("p-value:                    %.4f\n", tt$p.value))
  cat(sprintf("gl (Welch):                 %.2f\n\n",
              unname(tt$parameter)))
} else {
  cat("Muestra insuficiente para t-test.\n\n")
  tt <- NULL
  dif_tt <- NA_real_
  ic_tt  <- c(NA_real_, NA_real_)
}


# =============================================================
# 5) Permutation test (H0: pi = 0)
# =============================================================

cat("=== 5. Permutation test ====================================\n")

B_PERM <- 1000
perm_stats <- replicate(B_PERM, {
  trat_perm <- sample(datos$tratamiento)   # permuta el brazo
  mean(datos$n_items[trat_perm == 1]) -
    mean(datos$n_items[trat_perm == 0])
})
p_perm <- mean(abs(perm_stats) >= abs(pi_hat))
cat(sprintf("B = %d permutaciones\n", B_PERM))
cat(sprintf("pi_hat observado:       %.4f\n", pi_hat))
cat(sprintf("Media bajo H0:          %.4f\n", mean(perm_stats)))
cat(sprintf("p-value (dos colas):    %.4f\n\n", p_perm))


# =============================================================
# 6) ictreg lineal (Blair-Imai 2012, metodo linear)
# =============================================================

cat("=== 6. ictreg lineal (metodo linear) =======================\n")

df_ict <- as.data.frame(datos %>% select(n_items, tratamiento))

ict_linear <- NULL
if (usar_ictreg) {
  ict_linear <- tryCatch(
    ictreg(n_items ~ 1, data = df_ict,
           treat = "tratamiento", J = J, method = "lm"),
    error = function(e) { message("ictreg lm fallo: ",
                                  conditionMessage(e)); NULL }
  )
}

if (!is.null(ict_linear)) {
  s_lin <- summary(ict_linear)
  cat(sprintf("Prevalencia (intercept sensible): %.4f (SE %.4f)\n",
              s_lin$par.treat[1], s_lin$se.treat[1]))
  cat(sprintf("Prevalencia por item de control: %.4f\n",
              s_lin$par.control[1]))
  cat("Residual df:", s_lin$resid.df, "\n")
} else {
  cat("(no converge)\n")
}


# =============================================================
# 7) ictreg ML constrained vs no constrained + test design effect
# =============================================================

cat("\n=== 7. ictreg ML constrained vs no constrained =============\n")

if (usar_ictreg && n_total >= 40 && n_t >= 15 && n_c >= 15) {

  ict_ml <- tryCatch(
    ictreg(n_items ~ 1, data = df_ict,
           treat = "tratamiento", J = J,
           method = "ml", constrained = TRUE),
    error = function(e) { message("ictreg ml constrained fallo: ",
                                  conditionMessage(e)); NULL }
  )

  ict_ml_unc <- tryCatch(
    ictreg(n_items ~ 1, data = df_ict,
           treat = "tratamiento", J = J,
           method = "ml", constrained = FALSE),
    error = function(e) { message("ictreg ml no constrained fallo: ",
                                  conditionMessage(e)); NULL }
  )

  if (!is.null(ict_ml)) {
    # Transformar log-odds del intercept sensible a prevalencia.
    b_ml_logit  <- coef(ict_ml)[["sensitive.(Intercept)"]]
    se_ml_logit <- sqrt(vcov(ict_ml)[
      "sensitive.(Intercept)", "sensitive.(Intercept)"])
    prev_ml     <- plogis(b_ml_logit)
    ic_ml       <- plogis(b_ml_logit + c(-1, 1) * z * se_ml_logit)
    cat(sprintf("ML constrained    - prevalencia: %.4f  IC 95%%: [%.4f, %.4f]\n",
                prev_ml, ic_ml[1], ic_ml[2]))
  } else {
    prev_ml <- NA_real_
    ic_ml   <- c(NA_real_, NA_real_)
  }

  if (!is.null(ict_ml_unc)) {
    b_unc <- coef(ict_ml_unc)[["sensitive.(Intercept)"]]
    cat(sprintf("ML no constrained - prevalencia: %.4f\n",
                plogis(b_unc)))
  }

  # Test de "no design effect" via LR: si el constrained cabe
  # dentro del no constrained, LR = 2 * (ll_unc - ll_con) ~ chi2(1).
  # El objeto ictreg guarda la log-likelihood en $llik (no en logLik()).
  if (!is.null(ict_ml) && !is.null(ict_ml_unc) &&
      !is.null(ict_ml$llik) && !is.null(ict_ml_unc$llik)) {
    lr    <- 2 * (ict_ml_unc$llik - ict_ml$llik)
    df_lr <- length(coef(ict_ml_unc)) - length(coef(ict_ml))
    p_lr  <- if (df_lr > 0) 1 - pchisq(lr, df_lr) else NA_real_
    cat(sprintf("\nLR test (no design effect): stat=%.3f, df=%d, p=%.4f\n",
                lr, df_lr, p_lr))
    cat("Lectura: p bajo sugiere que los items no sensibles se ",
        "comportan distinto entre brazos (violacion del supuesto).\n",
        sep = "")
  } else {
    cat("\nLR test no disponible (falta llik en algun modelo).\n")
  }

} else {
  if (!usar_ictreg) {
    cat("Paquete 'list' no disponible; salteando seccion ML.\n")
  } else {
    cat(sprintf("Muestra chica (n=%d, t=%d, c=%d); salteando ML.\n",
                n_total, n_t, n_c))
  }
  ict_ml <- NULL
  ict_ml_unc <- NULL
  prev_ml <- NA_real_
  ic_ml   <- c(NA_real_, NA_real_)
}


# =============================================================
# 8) ictreg con covariable + predicted prevalence por subgrupo
# =============================================================

cat("\n=== 8. ictreg con covariable ===============================\n")

# Si el archivo trae 'carrera', 'anio' o 'sexo_sim' usamos esa;
# si no, simulamos una covariable Bernoulli(0.5) para ilustrar.
if ("carrera" %in% names(datos)) {
  covariable <- "carrera"
  df_ict_cov <- as.data.frame(datos %>%
    select(n_items, tratamiento, all_of(covariable)) %>%
    mutate(across(all_of(covariable), as.factor)))
} else if ("anio" %in% names(datos)) {
  covariable <- "anio"
  df_ict_cov <- as.data.frame(datos %>%
    select(n_items, tratamiento, all_of(covariable)) %>%
    mutate(anio = as.factor(anio)))
} else if ("sexo_sim" %in% names(datos)) {
  covariable <- "sexo_sim"
  df_ict_cov <- as.data.frame(datos %>%
    select(n_items, tratamiento, sexo_sim) %>%
    mutate(sexo_sim = as.factor(sexo_sim)))
} else {
  cat("(no hay covariables reales; simulo una interna Bernoulli(0.5) ",
      "solo para ilustrar el modelo)\n", sep = "")
  covariable <- "cov_sim"
  df_ict_cov <- df_ict %>%
    mutate(cov_sim = as.factor(rbinom(n_total, 1, 0.5)))
}

if (usar_ictreg && !is.null(ict_ml)) {
  # Preferimos linear (mas estable, coeficiente directo en escala
  # de prevalencia). Si falla, cae a ML no constrained.
  # Nota: usamos eval(parse()) porque predict.ictreg tiene un bug
  # cuando el modelo se construye con as.formula() en vez de
  # formula literal (retorna 'object of type symbol is not subsettable').
  fit_call <- paste0(
    "ictreg(n_items ~ ", covariable,
    ", data = df_ict_cov, treat = \"tratamiento\", J = J, ",
    "method = \"lm\")"
  )
  ict_cov <- tryCatch(
    eval(parse(text = fit_call)),
    error = function(e) { message("ictreg lm con cov fallo: ",
                                  conditionMessage(e)); NULL }
  )
  if (is.null(ict_cov)) {
    fit_call_ml <- paste0(
      "ictreg(n_items ~ ", covariable,
      ", data = df_ict_cov, treat = \"tratamiento\", J = J, ",
      "method = \"ml\", constrained = FALSE)"
    )
    ict_cov <- tryCatch(
      eval(parse(text = fit_call_ml)),
      error = function(e) { message("ictreg ml con cov fallo: ",
                                    conditionMessage(e)); NULL }
    )
  }
  if (!is.null(ict_cov)) {
    print(summary(ict_cov))
    # Predicted prevalence por nivel de la covariable. predict.ictreg
    # es picky con el factor de la covariable: hay que reconstruirlo
    # con levels() explicitos, no reusar el atributo del training.
    lvls <- levels(df_ict_cov[[covariable]])
    if (is.null(lvls)) lvls <- sort(unique(as.character(
      df_ict_cov[[covariable]])))
    nuevos <- data.frame(
      setNames(list(factor(lvls, levels = lvls)), covariable),
      tratamiento = 1L
    )
    pred <- tryCatch(
      predict(ict_cov, newdata = nuevos, se.fit = TRUE),
      error = function(e) {
        message("predict.ictreg fallo: ", conditionMessage(e)); NULL
      }
    )
    if (!is.null(pred) && !is.null(pred$fit) && length(pred$fit) > 0) {
      tabla_pred <- data.frame(
        nivel  = lvls,
        prev   = as.numeric(pred$fit),
        se     = as.numeric(pred$se.fit),
        stringsAsFactors = FALSE
      )
      tabla_pred$ic_inf <- tabla_pred$prev - z * tabla_pred$se
      tabla_pred$ic_sup <- tabla_pred$prev + z * tabla_pred$se
      cat(sprintf("\nPrevalencia predicha por nivel de '%s':\n",
                  covariable))
      print(kable(tabla_pred, digits = 4, row.names = FALSE))
    } else {
      cat("\n(No se pudo generar predicciones por nivel.)\n")
    }
  }
} else {
  if (!usar_ictreg) {
    cat("(paquete 'list' no disponible; se salta ictreg con covariable)\n")
  } else {
    cat("(no se corre porque el ML sin covariables no convergio)\n")
  }
  ict_cov <- NULL
}

# Fallback lm con covariable: prevalencia por nivel de la covariable
# via lm(n_items ~ tratamiento * covariable) y contrastes.
cat("\n=== 8b. Prevalencia por nivel (lm con interaccion) ==========\n")
fml_lm <- as.formula(paste0("n_items ~ tratamiento * ", covariable))
modelo_lm_cov <- tryCatch(lm(fml_lm, data = df_ict_cov),
  error = function(e) { message("lm con cov fallo: ",
                                conditionMessage(e)); NULL })
if (!is.null(modelo_lm_cov)) {
  lvls_lm <- levels(df_ict_cov[[covariable]])
  if (is.null(lvls_lm)) lvls_lm <- sort(unique(as.character(
    df_ict_cov[[covariable]])))
  newdf_t1 <- data.frame(setNames(list(factor(lvls_lm, levels = lvls_lm)),
                                  covariable),
                         tratamiento = 1L)
  newdf_t0 <- data.frame(setNames(list(factor(lvls_lm, levels = lvls_lm)),
                                  covariable),
                         tratamiento = 0L)
  p1 <- predict(modelo_lm_cov, newdata = newdf_t1, se.fit = TRUE)
  p0 <- predict(modelo_lm_cov, newdata = newdf_t0, se.fit = TRUE)
  prev_lm <- p1$fit - p0$fit
  se_lm   <- sqrt(p1$se.fit^2 + p0$se.fit^2)
  tabla_lm <- data.frame(
    nivel  = lvls_lm,
    prev   = as.numeric(prev_lm),
    se     = as.numeric(se_lm),
    ic_inf = as.numeric(prev_lm - z * se_lm),
    ic_sup = as.numeric(prev_lm + z * se_lm),
    stringsAsFactors = FALSE
  )
  print(kable(tabla_lm, digits = 4, row.names = FALSE))
}


# =============================================================
# 9) Diagnostico ceiling y floor
# =============================================================

cat("\n=== 9. Ceiling y floor =====================================\n")

diag_extremos <- datos %>%
  mutate(max_brazo = if_else(tratamiento == 1, J + 1L, J)) %>%
  group_by(brazo) %>%
  summarise(
    n         = n(),
    max_posib = max(max_brazo),
    en_cero   = mean(n_items == 0),
    en_max    = mean(n_items == max_brazo),
    .groups   = "drop"
  )
print(kable(diag_extremos, digits = 3,
            caption = "Proporcion en extremos por brazo (max_posib = J en control, J+1 en tratamiento)"))

prop_max_ctrl <- mean(datos$n_items[datos$tratamiento == 0] == J)
prop_min_ctrl <- mean(datos$n_items[datos$tratamiento == 0] == 0)
prop_extr_ctrl <- prop_max_ctrl + prop_min_ctrl

cat(sprintf("\nCeiling (control en J=%d): %.1f%%\n", J,
            100 * prop_max_ctrl))
cat(sprintf("Floor   (control en 0):   %.1f%%\n",
            100 * prop_min_ctrl))
cat(sprintf("Extremos combinados:      %.1f%%\n",
            100 * prop_extr_ctrl))

# Interpretacion como indicador de COMPRENSION de la tarea.
# Si mucho respondiente marca 0 o el maximo, hay riesgo de que
# no haya entendido la instruccion (marco por defecto, salto al
# maximo por descuido, o los items no sensibles no discriminan).
cat("\nInterpretacion como comprension del respondiente:\n")
if (prop_extr_ctrl < 0.10) {
  cat("  OK: menos de 10% en extremos; los items funcionan y ",
      "la tarea se comprende.\n", sep = "")
} else if (prop_extr_ctrl < 0.20) {
  cat("  ALERTA: entre 10% y 20% en extremos; revisar si ",
      "algun item no sensible tiene prevalencia muy alta o baja.\n",
      sep = "")
} else {
  cat("  PROBLEMA: mas de 20% en extremos. Posible confusion ",
      "sobre la tarea o mala eleccion de items no sensibles. ",
      "La estimacion del sensible pierde poder por reduccion de ",
      "varianza en el brazo control.\n", sep = "")
}
cat("Regla practica: si > 20%, revisar diseno de items no sensibles.\n")


# =============================================================
# 10) Bootstrap no parametrico del pi_hat
# =============================================================

cat("\n=== 10. Bootstrap del pi_hat ===============================\n")

boot_pi <- replicate(B_BOOT, {
  idx <- sample(seq_len(n_total), n_total, replace = TRUE)
  d   <- datos[idx, ]
  mean(d$n_items[d$tratamiento == 1]) -
    mean(d$n_items[d$tratamiento == 0])
})

ic_boot <- quantile(boot_pi, c(ALPHA / 2, 1 - ALPHA / 2),
                    na.rm = TRUE)
cat(sprintf("B = %d replicas\n", B_BOOT))
cat(sprintf("Media bootstrap:  %.4f\n", mean(boot_pi, na.rm = TRUE)))
cat(sprintf("SE bootstrap:     %.4f\n", sd(boot_pi,   na.rm = TRUE)))
cat(sprintf("IC 95%% percentil: [%.4f, %.4f]\n\n",
            ic_boot[1], ic_boot[2]))


# =============================================================
# 11) Sensibilidad: jackknife del brazo tratamiento
# =============================================================

cat("=== 11. Sensibilidad (jackknife) ===========================\n")

# Con datos discretos (0..J o 0..J+1) recortar por percentiles
# quita respondientes de forma arbitraria. Usamos jackknife:
# dejar uno fuera cada vez y recalcular pi_hat. Reportamos el
# rango de pi_hat y cuantas veces cambia el signo.

jk <- vapply(seq_len(n_total), function(i) {
  d <- datos[-i, ]
  mean(d$n_items[d$tratamiento == 1]) -
    mean(d$n_items[d$tratamiento == 0])
}, numeric(1))

cat(sprintf("pi_hat (original):        %.4f\n", pi_hat))
cat(sprintf("pi_hat (min jackknife):   %.4f\n", min(jk)))
cat(sprintf("pi_hat (max jackknife):   %.4f\n", max(jk)))
cat(sprintf("Amplitud del rango:       %.4f\n", max(jk) - min(jk)))
cat(sprintf("Cambia de signo al sacar 1?  %s\n\n",
            if (any(sign(jk) != sign(pi_hat) & sign(jk) != 0))
              "SI (estimacion fragil)" else "NO (estimacion estable)"))


# =============================================================
# 12) MDE analitico + N requerido para pi_hat observado
# =============================================================

cat("=== 12. MDE analitico + N requerido ========================\n")

# Para test de diferencia de medias a dos colas con poder 0.8:
# MDE = (z_{1-alpha/2} + z_{0.8}) * sqrt(v_t/n_t + v_c/n_c).
z_pow <- qnorm(0.80)
mde   <- (z + z_pow) * sqrt(v_t / n_t + v_c / n_c)
cat(sprintf("MDE (alpha=%.2f, poder=0.80): %.4f\n", ALPHA, mde))
cat(sprintf("Ratio pi_hat / MDE:           %.2f\n", pi_hat / mde))
cat("Lectura: si pi_hat > MDE, el estudio esta bien dotado ",
    "para detectarlo; si pi_hat < MDE, se requiere mas n.\n\n",
    sep = "")

# N requerido para detectar pi_hat observado con poder 0.80
# asumiendo asignacion 50/50 y varianzas iguales al pool actual.
# Formula: n_por_brazo = 2 * v_pooled * ((z + z_pow) / pi_hat)^2.
if (abs(pi_hat) > 1e-6) {
  v_pool     <- ((n_t - 1) * v_t + (n_c - 1) * v_c) /
                (n_t + n_c - 2)
  n_por_brazo <- ceiling(2 * v_pool * ((z + z_pow) / pi_hat)^2)
  cat(sprintf("N requerido por brazo para poder=0.80: %d\n",
              n_por_brazo))
  cat(sprintf("N total requerido:                     %d\n",
              2 * n_por_brazo))
  cat(sprintf("N actual por brazo (aprox):            %d\n",
              round((n_t + n_c) / 2)))
} else {
  cat("pi_hat cerca de cero; N requerido no acotado.\n")
}
cat("\n")


# =============================================================
# 13) Estimacion directa hipotetica vs. list
# =============================================================

cat("=== 13. Comparacion directa hipotetica vs. list ============\n")

# Si el archivo trae una columna 'directa' (0/1 = respuesta
# directa al item sensible), la usamos. Si no, ilustramos con
# un valor tipico de la literatura para el mismo tipo de item.
if ("directa" %in% names(datos)) {
  prev_directa   <- mean(datos$directa, na.rm = TRUE)
  fuente_directa <- "medida en este experimento"
  directa_es_real <- TRUE
} else {
  prev_directa   <- 0.10   # tipico en encuesta directa sobre copiar
  fuente_directa <- "REFERENCIA LITERARIA, no medida hoy"
  directa_es_real <- FALSE
}
cat(sprintf("Prevalencia via list experiment:  %.3f\n", pi_hat))
cat(sprintf("Prevalencia via pregunta directa: %.3f  (%s)\n",
            prev_directa, fuente_directa))
cat(sprintf("Diferencia (list - directa):      %.3f\n",
            pi_hat - prev_directa))
if (directa_es_real) {
  cat("Interpretacion: esta diferencia es una estimacion del sesgo ",
      "por deseabilidad social en este experimento.\n\n", sep = "")
} else {
  cat("AVISO: como la directa no se midio hoy, esta diferencia es ",
      "solo ilustrativa. Para inferir sesgo real habria que medir ",
      "la directa en la misma poblacion.\n\n", sep = "")
}


# =============================================================
# 14) Visualizaciones
# =============================================================

cat("=== 14. Visualizaciones ====================================\n")

paleta <- c("Control" = "#5A6472", "Tratamiento" = "#1E4266")

# 13a) Distribucion por brazo
g1 <- ggplot(datos, aes(x = as.factor(n_items), fill = brazo)) +
  geom_bar(position = "dodge", alpha = 0.85) +
  scale_fill_manual(values = paleta) +
  labs(
    title    = "Numero de items reportados por brazo",
    subtitle = paste0("List experiment (copiar en examen); n = ",
                      n_total),
    x = "Numero de items reportados", y = "Frecuencia", fill = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
print(g1)

# 13b) IC del efecto: todos los metodos disponibles
resumen_est <- tibble(
  metodo = "Aritmetico",
  est    = pi_hat,
  lwr    = ic_pi[1],
  upr    = ic_pi[2]
)
if (!is.null(tt)) {
  resumen_est <- bind_rows(resumen_est, tibble(
    metodo = "t-test",
    est    = dif_tt,
    lwr    = ic_tt[1],
    upr    = ic_tt[2]
  ))
}
resumen_est <- bind_rows(resumen_est, tibble(
  metodo = "Bootstrap",
  est    = mean(boot_pi, na.rm = TRUE),
  lwr    = unname(ic_boot[1]),
  upr    = unname(ic_boot[2])
))
if (!is.null(ict_linear)) {
  s_lin_g <- summary(ict_linear)
  resumen_est <- bind_rows(resumen_est, tibble(
    metodo = "ictreg linear",
    est    = as.numeric(s_lin_g$par.treat[1]),
    lwr    = as.numeric(s_lin_g$par.treat[1] -
               z * s_lin_g$se.treat[1]),
    upr    = as.numeric(s_lin_g$par.treat[1] +
               z * s_lin_g$se.treat[1])
  ))
}
if (!is.null(ict_ml)) {
  resumen_est <- bind_rows(resumen_est, tibble(
    metodo = "ictreg ML",
    est    = prev_ml,
    lwr    = ic_ml[1],
    upr    = ic_ml[2]
  ))
}

g2 <- ggplot(resumen_est,
             aes(x = metodo, y = est, ymin = lwr, ymax = upr)) +
  geom_pointrange(color = "#1E4266") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#5A6472") +
  labs(
    title    = "Prevalencia estimada por metodo",
    subtitle = paste0("Puntos = estimado, barras = IC 95%; n = ", n_total),
    x = NULL, y = "Prevalencia estimada"
  ) +
  theme_minimal(base_size = 11)
print(g2)

# 13c) Distribucion bootstrap
g3 <- ggplot(tibble(pi_boot = boot_pi), aes(x = pi_boot)) +
  geom_histogram(bins = 30, fill = "#1E4266", alpha = 0.85) +
  geom_vline(xintercept = pi_hat, color = "#8B2E1F", linewidth = 0.8) +
  geom_vline(xintercept = unname(ic_boot), linetype = "dashed",
             color = "#5A6472") +
  labs(
    title    = "Distribucion bootstrap del pi_hat",
    subtitle = paste0("B = ", B_BOOT, " replicas; linea roja = pi_hat"),
    x = "pi_hat bootstrap", y = "Frecuencia"
  ) +
  theme_minimal(base_size = 11)
print(g3)


# =============================================================
# 15) Tabla resumen consolidada
# =============================================================

cat("\n=== 15. Tabla resumen de todos los estimadores =============\n")

filas <- list(
  data.frame(metodo = "Aritmetico bar Y1 - bar Y0",
             estimado = pi_hat, se = se_pi,
             ic_inf = ic_pi[1], ic_sup = ic_pi[2], p = p_pi,
             stringsAsFactors = FALSE)
)

if (exists("tt") && !is.null(tt)) {
  filas[[length(filas) + 1]] <- data.frame(
    metodo = "t-test (Welch)",
    estimado = dif_tt,
    se = NA_real_,
    ic_inf = ic_tt[1], ic_sup = ic_tt[2],
    p = tt$p.value, stringsAsFactors = FALSE
  )
}

filas[[length(filas) + 1]] <- data.frame(
  metodo = "Permutation test",
  estimado = pi_hat,
  se = NA_real_,
  ic_inf = NA_real_, ic_sup = NA_real_, p = p_perm,
  stringsAsFactors = FALSE
)

filas[[length(filas) + 1]] <- data.frame(
  metodo = "Bootstrap (percentil)",
  estimado = mean(boot_pi, na.rm = TRUE),
  se = sd(boot_pi, na.rm = TRUE),
  ic_inf = ic_boot[1], ic_sup = ic_boot[2], p = NA_real_,
  stringsAsFactors = FALSE
)

if (!is.null(ict_ml)) {
  b_ml_logit  <- coef(ict_ml)[["sensitive.(Intercept)"]]
  se_ml_logit <- sqrt(vcov(ict_ml)[
    "sensitive.(Intercept)", "sensitive.(Intercept)"])
  filas[[length(filas) + 1]] <- data.frame(
    metodo = "ictreg ML (prev)",
    estimado = prev_ml,
    se = NA_real_,
    ic_inf = ic_ml[1], ic_sup = ic_ml[2],
    p = 2 * (1 - pnorm(abs(b_ml_logit / se_ml_logit))),
    stringsAsFactors = FALSE
  )
}

if (!is.null(ict_linear)) {
  s_lin <- summary(ict_linear)
  # ictreg lm devuelve coeficientes en s_lin$par.treat
  filas[[length(filas) + 1]] <- data.frame(
    metodo = "ictreg linear",
    estimado = s_lin$par.treat[1],
    se = s_lin$se.treat[1],
    ic_inf = s_lin$par.treat[1] - z * s_lin$se.treat[1],
    ic_sup = s_lin$par.treat[1] + z * s_lin$se.treat[1],
    p = 2 * (1 - pnorm(abs(s_lin$par.treat[1] / s_lin$se.treat[1]))),
    stringsAsFactors = FALSE
  )
}

tabla_resumen <- do.call(rbind, filas)
rownames(tabla_resumen) <- NULL
# Los IC del bootstrap traen nombres "2.5%" / "97.5%" heredados
# de quantile(); los limpiamos para que kable no los muestre raros.
tabla_resumen$ic_inf <- unname(tabla_resumen$ic_inf)
tabla_resumen$ic_sup <- unname(tabla_resumen$ic_sup)
print(kable(tabla_resumen, digits = 4, row.names = FALSE,
            caption = "Prevalencia estimada por metodo"))


# =============================================================
# 16) Guia interpretativa para la clase
# =============================================================

cat("\n=== 16. Puntos para discutir con la clase ==================\n")
cat("
- pi_hat es la MEJOR estimacion de la prevalencia real, no
  requiere que ningun respondiente admita nada directamente.
- Los 3 tests de significancia (t-test parametrico, permutation
  test no parametrico e IC bootstrap) deberian coincidir en su
  conclusion sobre H0: pi = 0. Divergencia = revisar supuestos.
- El LR test entre ictreg constrained vs no constrained chequea
  el supuesto de 'no design effect' (los items no sensibles se
  comportan igual entre brazos). Un p bajo cuestiona la validez.
- Comparar la magnitud de pi_hat con la 'prevalencia directa'
  tipica de la literatura. La diferencia es una estimacion
  cruda del sesgo por deseabilidad social.
- El ancho del IC dice cuanta incertidumbre queda. Con n de
  clase (usualmente 40-100), los IC suelen ser anchos.
- MDE responde: que efecto minimo era detectable con este n?
  N requerido responde: cuanto n necesitaria para detectar el
  efecto real observado?
- Ceiling / floor > 20% sugiere que los items no sensibles no
  estan bien elegidos y la varianza esta comprimida.
- El bootstrap y el ictreg ML deberian coincidir con el
  estimador aritmetico cuando los supuestos se cumplen.
- Con covariables se puede estimar la prevalencia por
  subgrupo (predicted prevalence), aunque el poder cae rapido.
")
