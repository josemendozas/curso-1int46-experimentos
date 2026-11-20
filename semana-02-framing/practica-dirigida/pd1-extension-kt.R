# =============================================================
# PD1 - Extension: Equivalence framing (Kahneman-Tversky)
# Curso 1INT46 - Bloque II - Semana 2
# Diseño de un split-ballot con MARCOS MATEMATICAMENTE EQUIVALENTES
#
# Objetivo: simular el experimento de la enfermedad asiatica
# de Tversky y Kahneman (1981) adaptado a un contexto peruano,
# aleatorizar, estimar la reversion de preferencias y comparar
# con los porcentajes originales del paper.
#
# Diferencia clave con el PD1 principal:
#   - PD1 (Rasinski): wording SUSTANTIVAMENTE distinto entre brazos
#     ("asistencia social" vs "familias en pobreza"). Outcome Likert.
#   - PD1 extension (KT): wording LOGICAMENTE EQUIVALENTE entre brazos
#     ("salvar 200 de 600" vs "morir 400 de 600"). Outcome binario.
#
# Como correrlo: abrir en RStudio, ejecutar seccion por seccion.
# =============================================================


# ---- 0. Paquetes y semilla ------------------------------------

pkgs <- c("dplyr", "tidyr", "ggplot2", "broom", "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(knitr)

set.seed(1946)   # Fundacion FCCSS. Cambiar para replicar con otra realizacion.


# ---- 1. Parametros del diseño ---------------------------------

# Tema: brote de una enfermedad rara en el Peru (por ejemplo un
# brote severo de dengue). 600 personas estan en riesgo. Se
# proponen dos programas de salud publica; el respondiente elige
# uno. La eleccion se aleatoriza en dos marcos matematicamente
# equivalentes.
#
# Marco POSITIVO (ganancias, tratamiento = 0):
#   Programa A: se salvan 200 personas con certeza.
#   Programa B: 1/3 de probabilidad de salvar a las 600, 2/3 de
#               no salvar a ninguna.
#
# Marco NEGATIVO (perdidas, tratamiento = 1):
#   Programa C: mueren 400 personas con certeza.
#   Programa D: 1/3 de probabilidad de que nadie muera, 2/3 de
#               que mueran las 600.
#
# A y C son matematicamente identicos (200 sobreviven), lo mismo
# B y D (loteria con la misma distribucion). Prospect theory
# predice: en marco positivo domina la opcion segura (aversion
# al riesgo en ganancias); en marco negativo domina la loteria
# (preferencia por riesgo en perdidas). Reversion de preferencias.

n         <- 500          # tamaño de muestra total
p_arries_positivo <- 0.28 # prob de elegir la loteria en marco positivo
p_arries_negativo <- 0.78 # prob de elegir la loteria en marco negativo

# Estos porcentajes replican los resultados del paper original
# de Tversky y Kahneman (1981): marco positivo 72%/28% (segura/
# loteria), marco negativo 22%/78% (segura/loteria).


# ---- 2. Aleatorizacion 50/50 ----------------------------------

datos <- tibble(id = 1:n) %>%
  mutate(
    tratamiento = sample(c(0, 1), n(), replace = TRUE),
    marco = if_else(tratamiento == 1, "negativo (perdidas)",
                                       "positivo (ganancias)")
  )

# Verificar que la aleatorizacion produjo ~50/50
table(datos$marco)


# ---- 3. Simular la eleccion binaria ---------------------------

# La variable dependiente 'arriesgada' es 1 si el respondiente
# elige la loteria (B en marco positivo, D en marco negativo),
# 0 si elige la opcion segura (A o C).

datos <- datos %>%
  mutate(
    p_arries = if_else(tratamiento == 1, p_arries_negativo,
                                          p_arries_positivo),
    arriesgada = rbinom(n(), 1, prob = p_arries)
  )

# Ver la distribucion cruda por brazo
datos %>%
  group_by(marco) %>%
  summarise(
    n = n(),
    pct_arriesgada = mean(arriesgada),
    pct_segura     = 1 - mean(arriesgada),
    .groups = "drop"
  ) %>%
  kable(digits = 3)


# ---- 4. Analisis 1: diferencia de proporciones ----------------

# La forma mas directa de estimar el efecto en un outcome
# binario es un test de diferencia de proporciones.

tabla_2x2 <- table(datos$tratamiento, datos$arriesgada)
print(tabla_2x2)

test_prop <- prop.test(
  x = tabla_2x2[, 2],    # numero de "arriesgada = 1" por brazo
  n = rowSums(tabla_2x2) # tamaño de cada brazo
)
print(test_prop)


# ---- 5. Analisis 2: regresion LPM (linear probability model) --

# Regresar el outcome binario sobre el tratamiento con OLS.
# El coeficiente se interpreta directamente como el cambio en
# la probabilidad de elegir la loteria por pasar del marco
# positivo al negativo.

modelo_lpm <- lm(arriesgada ~ tratamiento, data = datos)

tidy(modelo_lpm, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3)

summary(modelo_lpm)


# ---- 6. Analisis 3: regresion logistica -----------------------

# Alternativa mas apropiada para un outcome binario. El
# coeficiente esta en log-odds; para interpretarlo en escala
# de probabilidad calculamos efectos marginales.

modelo_logit <- glm(arriesgada ~ tratamiento,
                     data = datos, family = binomial(link = "logit"))

# Coeficiente en log-odds
tidy(modelo_logit, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3)

# Odds ratio (mas intuitivo)
tidy(modelo_logit, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(term == "tratamiento") %>%
  select(term, odds_ratio = estimate, conf.low, conf.high, p.value) %>%
  kable(digits = 3)

# Efecto marginal promedio (cambio en probabilidad predicha)
prob_control <- mean(predict(modelo_logit,
                              newdata = datos %>% mutate(tratamiento = 0),
                              type = "response"))
prob_tratado <- mean(predict(modelo_logit,
                              newdata = datos %>% mutate(tratamiento = 1),
                              type = "response"))
cat("\nEfecto marginal promedio (delta probabilidad):",
    round(prob_tratado - prob_control, 3), "\n")


# ---- 7. Tabla consolidada -------------------------------------

# Nota: la diferencia estimada de proporciones y el coeficiente
# del LPM deben coincidir casi exactamente (son numericamente
# equivalentes bajo aleatorizacion simple).

resultados <- bind_rows(
  tibble(
    modelo    = "Diferencia de proporciones",
    estimate  = as.numeric(test_prop$estimate[2] - test_prop$estimate[1]),
    conf.low  = -test_prop$conf.int[2],
    conf.high = -test_prop$conf.int[1],
    p.value   = test_prop$p.value
  ),
  tidy(modelo_lpm, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    mutate(modelo = "LPM (OLS)") %>%
    select(modelo, estimate, conf.low, conf.high, p.value)
)

cat("\n=== Resultados PD1 extension (equivalence framing) ===\n")
kable(resultados, digits = 3)


# ---- 8. Comparacion con Tversky y Kahneman (1981) -------------

# El paper original reporto:
#   Marco positivo: 72% Programa A (segura), 28% Programa B (loteria)
#   Marco negativo: 22% Programa C (segura), 78% Programa D (loteria)
#   => Reversion de ~50 puntos porcentuales en la eleccion de la loteria

cat("\n--- Comparacion con Kahneman-Tversky (1981) ---\n")
cat("KT reporto: marco positivo 28% arriesgada, marco negativo 78% arriesgada\n")
cat("KT reporto: diferencia = +50 puntos porcentuales\n\n")

cat("Nuestros datos simulados:\n")
datos %>%
  group_by(marco) %>%
  summarise(pct_arriesgada = round(100 * mean(arriesgada), 1),
            .groups = "drop") %>%
  print()

cat("Diferencia observada:",
    round(100 * (mean(datos$arriesgada[datos$tratamiento == 1]) -
                 mean(datos$arriesgada[datos$tratamiento == 0])), 1),
    "puntos porcentuales\n")


# ---- 9. Visualizacion -----------------------------------------

# Barras apiladas: proporcion de eleccion por brazo, mostrando
# la reversion de preferencias entre marcos.

datos_grafico <- datos %>%
  mutate(eleccion = if_else(arriesgada == 1,
                             "Loteria (arriesgada)",
                             "Opcion segura")) %>%
  count(marco, eleccion) %>%
  group_by(marco) %>%
  mutate(prop = n / sum(n))

grafico <- ggplot(datos_grafico,
                   aes(x = marco, y = prop, fill = eleccion)) +
  geom_col(width = 0.6, alpha = 0.85) +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold", size = 5) +
  scale_fill_manual(values = c("Loteria (arriesgada)" = "#8B2E1F",
                                "Opcion segura"       = "#1E4266")) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title    = "Reversion de preferencias segun el marco",
    subtitle = paste0("Enfermedad asiatica adaptada (n = ", n,
                       "); efecto simulado ~50 pp"),
    x        = NULL,
    y        = "Proporcion de respondientes",
    fill     = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"))

print(grafico)


# ---- 10. Interpretacion pedagogica ----------------------------

cat("\n--- Puntos para discutir en clase ---\n")
cat("1. La eleccion cambia ~50 pp entre marcos, aunque los desenlaces\n")
cat("   MATEMATICOS son identicos. Es lo que motivo prospect theory.\n\n")
cat("2. Este es EQUIVALENCE framing puro, distinto del PD1 (Rasinski)\n")
cat("   donde 'asistencia social' vs 'familias en pobreza' NO son\n")
cat("   logicamente equivalentes.\n\n")
cat("3. La interpretacion cambia: aca hay violacion de racionalidad\n")
cat("   estricta (el mismo hecho evaluado distinto por como se enmarca).\n")
cat("   En Rasinski, no hay tal violacion (pesos distintos a considerandos\n")
cat("   distintos).\n\n")
cat("4. El outcome binario requiere metodos distintos al PD1 (prop.test,\n")
cat("   LPM, logit) pero la logica causal es la misma: aleatorizar,\n")
cat("   comparar, interpretar en escala natural.\n\n")


# ---- 11. Ejercicios sugeridos ---------------------------------

# Ejercicio A: mover los parametros hacia efectos mas realistas
# Los porcentajes de KT son de un experimento con estudiantes de
# Stanford. En Peru con una muestra mas heterogenea el efecto
# puede ser mas chico. Probar con p_arries_positivo = 0.35 y
# p_arries_negativo = 0.65 y reejecutar.

# Ejercicio B: cambiar la enfermedad por otro contexto binario
# Ej: politica de seguridad ("evitar 200 asaltos" vs "aceptar
# 400 asaltos"), politica ambiental, etc. Diseñar los brazos
# manteniendo equivalencia matematica.

# Ejercicio C: agregar heterogeneidad por educacion
# La literatura sugiere que respondientes con mayor educacion
# son menos susceptibles al framing. Simular una educacion
# categorica y agregar la interaccion tratamiento * educacion.

# Ejercicio D: pretest de fortaleza de marco
# Chong y Druckman (2007) enfatizan la fortaleza del marco.
# Diseñar un pretest breve (5 respondientes) donde se pregunte
# "¿que tan convincente te parece este programa?" antes de
# correr el experimento principal.


# ---- Cierre ---------------------------------------------------
cat("\nPD1 extension completada. Notar que aunque los desenlaces\n")
cat("son identicos, la eleccion cambia. Ese es el framing effect.\n")
