# =============================================================
# Practica Dirigida 1
# Curso 1INT46 - Bloque II - Semana 2
# Diseño de un split-ballot con datos simulados
#
# Objetivo: simular un experimento de encuesta con framing
# welfare-like vs assistance-like, aleatorizar, analizar el
# efecto causal, verificar balance y hacer manipulation check.
#
# Como correrlo: abrir en RStudio, ejecutar seccion por seccion
# (Cmd/Ctrl + Enter). Cada seccion esta comentada para que sepas
# que hace y por que.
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


# ---- 1. Parámetros del diseño ---------------------------------

# Estos parámetros son los "verdaderos" que el modelo debe recuperar.
# En un experimento real no los conocemos: los estimamos.

n     <- 500     # tamaño de muestra total
mu_0  <- 4.0     # media de apoyo bajo control (escala 1-7)
tau   <- 0.6     # efecto verdadero del tratamiento
sigma <- 1.5     # desviacion estandar del ruido individual


# ---- 2. Generar la muestra base -------------------------------

# Cada respondiente tiene edad y educacion como covariables.
# Estas se generan antes de asignar tratamiento (asi la aleatorizacion
# es independiente de las covariables).

datos <- tibble(
  id        = 1:n,
  edad      = round(rnorm(n, mean = 40, sd = 12)),
  educacion = sample(
    c("Basica", "Secundaria", "Superior"),
    n, replace = TRUE,
    prob = c(0.30, 0.45, 0.25)
  )
) %>%
  mutate(
    edad = pmax(18, pmin(80, edad))   # truncar a rango adulto realista
  )

# Verificar la muestra base
summary(datos$edad)
table(datos$educacion)


# ---- 3. Aleatorizacion 50/50 ----------------------------------

# Cada respondiente recibe la version A (control) o B (tratamiento)
# con probabilidad 0.5, independiente de sus covariables.

datos <- datos %>%
  mutate(
    tratamiento = sample(c(0, 1), n(), replace = TRUE),
    version = if_else(
      tratamiento == 1,
      "familias en pobreza",
      "asistencia social"
    )
  )

# Verificar que la aleatorizacion produjo ~50/50
table(datos$version)


# ---- 4. Simular las respuestas --------------------------------

# El modelo generador es:
#   apoyo = mu_0 + tau * tratamiento + ruido
# donde ruido ~ N(0, sigma^2).
# Truncamos entre 1 y 7 para respetar la escala Likert.

datos <- datos %>%
  mutate(
    apoyo_latente = mu_0 + tau * tratamiento + rnorm(n(), 0, sigma),
    apoyo         = pmax(1, pmin(7, round(apoyo_latente)))
  )

# Distribucion del outcome por brazo
datos %>%
  group_by(version) %>%
  summarise(
    n     = n(),
    media = mean(apoyo),
    sd    = sd(apoyo),
    .groups = "drop"
  ) %>%
  kable(digits = 3)


# ---- 5. Analisis: comparacion de medias -----------------------

# Primer estimador ingenuo: diferencia simple de medias.

test_medias <- t.test(apoyo ~ tratamiento, data = datos)
print(test_medias)

# Reporte tidy
tidy(test_medias) %>%
  select(estimate, conf.low, conf.high, p.value) %>%
  kable(digits = 3)


# ---- 6. Analisis: regresion con covariables -------------------

# Segundo estimador: regresion lineal con covariables.
# El coeficiente de tratamiento sigue estimando el efecto causal
# (bajo aleatorizacion), pero con intervalo de confianza mas apretado
# porque la varianza residual es menor.

modelo <- lm(apoyo ~ tratamiento + edad + educacion, data = datos)

tidy(modelo, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3)

# Ver el modelo completo si lo necesitas
summary(modelo)


# ---- 7. Verificar balance de covariables ----------------------

# Si la aleatorizacion funciono, los grupos deben tener covariables
# balanceadas en promedio. Diferencias grandes sugieren problemas.

balance <- datos %>%
  group_by(version) %>%
  summarise(
    edad_media    = mean(edad),
    edad_sd       = sd(edad),
    prop_basica   = mean(educacion == "Basica"),
    prop_secund   = mean(educacion == "Secundaria"),
    prop_superior = mean(educacion == "Superior"),
    .groups = "drop"
  )
kable(balance, digits = 3)


# ---- 8. Manipulation check simulado --------------------------

# En un experimento real, agregariamos una pregunta que verifica
# que el respondiente leyo el estimulo. Aqui simulamos que 90%
# procesaron el estimulo correctamente.

datos <- datos %>%
  mutate(check_ok = rbinom(n(), 1, prob = 0.9))

# Analisis restringido a quienes pasaron el check
modelo_check <- lm(
  apoyo ~ tratamiento + edad + educacion,
  data = filter(datos, check_ok == 1)
)

tidy(modelo_check, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3)


# ---- 9. Tabla consolidada de resultados -----------------------

# Nota: t.test(apoyo ~ tratamiento) reporta mean(grupo 0) - mean(grupo 1),
# entonces su estimate viene con signo opuesto al del coeficiente de
# tratamiento en las regresiones OLS. Invertimos el signo (y las cotas
# del IC) para que las tres filas hablen del mismo estimando: el efecto
# del tratamiento sobre el apoyo.
resultados <- bind_rows(
  tidy(test_medias, conf.int = TRUE) %>%
    mutate(
      modelo = "T-test",
      estimate = -estimate,
      conf_low_nuevo = -conf.high,
      conf_high_nuevo = -conf.low,
      conf.low = conf_low_nuevo,
      conf.high = conf_high_nuevo
    ) %>%
    select(-conf_low_nuevo, -conf_high_nuevo),
  tidy(modelo, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    mutate(modelo = "OLS + covariables"),
  tidy(modelo_check, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    mutate(modelo = "OLS restringido a check_ok")
) %>%
  select(modelo, estimate, conf.low, conf.high, p.value)

cat("\n=== Resultados PD1 ===\n")
kable(resultados, digits = 3)


# ---- 10. Visualizacion ----------------------------------------

grafico <- ggplot(datos, aes(x = version, y = apoyo, fill = version)) +
  geom_boxplot(alpha = 0.6) +
  stat_summary(
    fun = mean, geom = "point",
    shape = 23, size = 3, fill = "white"
  ) +
  scale_fill_manual(values = c("#5A6472", "#1E4266")) +
  labs(
    title    = "Apoyo declarado por version del estimulo",
    subtitle = paste0("n = ", n, "; efecto verdadero tau = ", tau),
    x        = NULL,
    y        = "Apoyo (escala 1-7)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(grafico)


# ---- 11. Ejercicios sugeridos ---------------------------------

# Ejercicio A: cambiar la semilla
# set.seed(9999); reejecutar desde la seccion 2 y comparar

# Ejercicio B: mas potencia, menor efecto
# n <- 2000; tau <- 0.2; reejecutar y ver si sigue significativo

# Ejercicio C: heterogeneidad
# modelo_het <- lm(apoyo ~ tratamiento * educacion + edad, data = datos)
# tidy(modelo_het) %>%
#   filter(grepl("tratamiento", term))

# Ejercicio D: adaptar el script a tu propia pregunta de investigacion
# (para el proyecto grupal 1)


# ---- Cierre ---------------------------------------------------
cat("\nPD1 completada. Guarda este script y adaptalo para tu proyecto.\n")
