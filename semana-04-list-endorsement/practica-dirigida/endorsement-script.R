# =============================================================
# Endorsement experiment - VERSION DOCENTE (solucion)
# Curso 1INT46 - Bloque III - Semana 4
#
# Solucion completa del ejercicio ejercicio-endorsement.R.
# Simulamos un endorsement experiment al estilo Bullock-Imai-
# Shapiro (2011). Contexto: propuesta de reducir el subsidio al
# gas domestico en el Peru, con endoso del MEF vs. sin endoso.
# Estimamos el efecto del endoso y su heterogeneidad por
# ideologia.
# =============================================================


# ---- 0. Paquetes y semilla ------------------------------------

pkgs <- c("dplyr", "tidyr", "tibble", "ggplot2", "broom", "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(broom)
library(knitr)

set.seed(1946)


# ---- 1. Parametros del diseno ---------------------------------

n         <- 600     # tamano de muestra
mu_0      <- 3.5     # apoyo base al reducir el subsidio (Likert 1-7)
tau       <- 0.5     # efecto promedio del endoso del MEF
beta_ideo <- 0.3     # efecto marginal de ideologia sobre apoyo
beta_int  <- 0.4     # interaccion endoso x ideologia
sigma     <- 1.2     # desviacion estandar del ruido individual


# ---- 2. Simular covariables -----------------------------------

datos <- tibble(
  id            = 1:n,
  edad          = round(rnorm(n, mean = 42, sd = 14)),
  ideologia_raw = rnorm(n, mean = 0, sd = 1.2)
) %>%
  mutate(
    edad      = pmax(18, pmin(80, edad)),
    ideologia = pmax(-3, pmin(3, ideologia_raw))
  )

cat("Resumen ideologia:\n"); print(summary(datos$ideologia))


# ---- 3. Aleatorizacion 50/50 ----------------------------------

datos <- datos %>%
  mutate(
    tratamiento = sample(c(0, 1), n(), replace = TRUE),
    brazo       = if_else(tratamiento == 1, "Con endoso MEF",
                          "Sin endoso")
  )

cat("\nDistribucion por brazo:\n"); print(table(datos$brazo))


# ---- 4. Simular apoyo Likert 1-7 ------------------------------

# Modelo generador:
#   apoyo = mu_0 + tau * T + beta_ideo * ideo
#         + beta_int * T * ideo + N(0, sigma^2)

datos <- datos %>%
  mutate(
    apoyo_raw = mu_0 +
                tau       * tratamiento +
                beta_ideo * ideologia +
                beta_int  * tratamiento * ideologia +
                rnorm(n(), 0, sigma),
    apoyo     = pmax(1, pmin(7, round(apoyo_raw)))
  )

cat("\nApoyo por brazo:\n")
datos %>%
  group_by(brazo) %>%
  summarise(n = n(), media = mean(apoyo), sd = sd(apoyo),
            .groups = "drop") %>%
  kable(digits = 3) %>% print()


# ---- 5. Manipulation check simulado ---------------------------

# 15% de los respondientes falla el check (no recuerda si vio o
# no el endoso). NO se usa para condicionar el ATE principal
# (Aronow, Baron y Pinson 2019), solo se reporta.

datos <- datos %>%
  mutate(
    error_recall = rbinom(n(), 1, 0.15),
    check_visto  = if_else(error_recall == 1,
                           1L - tratamiento, tratamiento),
    check_ok     = as.integer(check_visto == tratamiento)
  )

cat("\nTasa de check por brazo:\n")
datos %>%
  group_by(brazo) %>%
  summarise(tasa_check = mean(check_ok), .groups = "drop") %>%
  kable(digits = 3) %>% print()


# ---- 6. Analisis principal: efecto promedio del endoso --------

# 6a) t-test ingenuo
test_medias <- t.test(apoyo ~ tratamiento, data = datos)
# Invertimos signo para reportar en direccion (m1 - m0).
cat("\nt-test (m_1 - m_0):\n")
cat(sprintf("  Diferencia: %.4f\n", -unname(diff(test_medias$estimate))))
cat(sprintf("  IC 95%%:     [%.4f, %.4f]\n",
            -test_medias$conf.int[2], -test_medias$conf.int[1]))
cat(sprintf("  p-value:    %.4f\n", test_medias$p.value))

# 6b) Regresion con covariables (mas precisa)
modelo_ate <- lm(apoyo ~ tratamiento + edad + ideologia,
                 data = datos)
cat("\nATE con covariables (lm):\n")
tidy(modelo_ate, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3) %>% print()


# ---- 7. Manipulation check + ATE restringido ------------------

modelo_check <- lm(
  apoyo ~ tratamiento + edad + ideologia,
  data = filter(datos, check_ok == 1)
)
cat("\nATE restringido a check_ok == 1 (INFORMATIVO, no reemplaza ATE principal):\n")
tidy(modelo_check, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3) %>% print()


# ---- 8. Heterogeneidad por ideologia --------------------------

modelo_het <- lm(apoyo ~ tratamiento * ideologia + edad,
                 data = datos)
cat("\nModelo con interaccion:\n")
tidy(modelo_het, conf.int = TRUE) %>% kable(digits = 3) %>% print()


# ---- 9. Efectos por subgrupo ideologico -----------------------

coefs    <- coef(modelo_het)
vcov_het <- vcov(modelo_het)

efecto_endoso <- function(ideo) {
  coefs["tratamiento"] +
    coefs["tratamiento:ideologia"] * ideo
}

se_efecto <- function(ideo) {
  va  <- vcov_het["tratamiento", "tratamiento"]
  vb  <- vcov_het["tratamiento:ideologia",
                  "tratamiento:ideologia"]
  cab <- vcov_het["tratamiento", "tratamiento:ideologia"]
  sqrt(va + ideo^2 * vb + 2 * ideo * cab)
}

subgrupos <- data.frame(
  etiqueta  = c("Izquierda", "Centro", "Derecha"),
  ideologia = c(-2, 0, 2)
) %>%
  mutate(
    efecto    = sapply(ideologia, efecto_endoso),
    se        = sapply(ideologia, se_efecto),
    conf.low  = efecto - 1.96 * se,
    conf.high = efecto + 1.96 * se
  )
cat("\nEfectos por subgrupo ideologico:\n")
kable(subgrupos, digits = 3) %>% print()


# ---- 10. Forest plot ------------------------------------------

grafico <- ggplot(subgrupos, aes(x = efecto, y = etiqueta)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "grey40") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                width = 0.15, color = "#1E4266",
                orientation = "y") +
  geom_point(size = 3.5, color = "#1E4266") +
  labs(
    title    = "Efecto del endoso del MEF por posicion ideologica",
    subtitle = "Efecto marginal (IC 95 %) por posicion ideologica",
    x        = "Cambio en apoyo (escala 1-7)",
    y        = NULL
  ) +
  theme_minimal() +
  theme(panel.grid.major.y = element_blank())
print(grafico)


# ---- 11. Interpretacion ---------------------------------------

cat("\n=== Interpretacion ===\n")
cat("Con beta_int > 0 el modelo simula polarizacion: el endoso\n")
cat("del MEF aumenta el apoyo entre quienes ya son de derecha y\n")
cat("puede restar apoyo entre quienes son de izquierda.\n")


# ---- 12. Cierre ------------------------------------------------

cat("\nSolucion docente completada. La comparacion con la version\n")
cat("con blancos (ejercicio-endorsement.R) permite ver donde los\n")
cat("alumnos suelen trabarse: modelo latente con interaccion,\n")
cat("delta method para efectos marginales, forest plot.\n")
