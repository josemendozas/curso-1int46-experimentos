# =============================================================
# Practica Dirigida 1 - VERSION EJERCICIO
# Curso 1INT46 - Bloque II - Semana 2
# Diseño de un split-ballot con datos simulados
#
# Objetivo: completar los blancos (___) para simular un
# experimento de encuesta con framing welfare-like vs
# assistance-like, aleatorizar, analizar el efecto causal,
# verificar balance y hacer manipulation check.
#
# Instrucciones:
# - Reemplaza cada ___ con el codigo que corresponda.
# - Antes de cada blanco hay un comentario # HINT: que te
#   dice que hacer y que funcion usar.
# - Al final de cada seccion hay un comentario # CHECK:
#   con lo que deberias observar si lo hiciste bien.
# - Si te trabas, pregunta al docente. No mires el script
#   completo (pd1-script.R) hasta terminar tu intento.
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

# HINT: fija los cuatro parametros del diseño.
# n = tamaño de muestra (500), mu_0 = media de apoyo en control (4.0),
# tau = efecto verdadero del tratamiento (0.6),
# sigma = desviacion estandar del ruido individual (1.5).
# Asigna cada valor con el operador <-.
n     <- ___
mu_0  <- ___
tau   <- ___
sigma <- ___

# CHECK: al ejecutar n te debe mostrar 500; tau te debe mostrar 0.6.


# ---- 2. Generar la muestra base -------------------------------

# Cada respondiente tiene edad y educacion como covariables.
# Estas se generan antes de asignar tratamiento (asi la aleatorizacion
# es independiente de las covariables).

# HINT: crea un tibble con id (1:n), edad y educacion.
# - id: enteros de 1 hasta n. Usa 1:n
# - edad: rnorm(n, mean = 40, sd = 12) redondeado con round().
# - educacion: sample() sobre c("Basica","Secundaria","Superior"),
#   tamaño n, replace = TRUE, prob = c(0.30, 0.45, 0.25).
datos <- tibble(
  id        = ___,
  edad      = ___,
  educacion = sample(
    c("Basica", "Secundaria", "Superior"),
    ___, replace = ___,
    prob = ___
  )
) %>%
  mutate(
    # HINT: truncar edad al rango 18-80 usando pmax y pmin.
    # pmax(a, x) devuelve el maximo elemento a elemento entre a y x;
    # pmin(b, x) devuelve el minimo. Combinados generan el clipping.
    edad = ___
  )

# Verificar la muestra base
summary(datos$edad)
table(datos$educacion)

# CHECK: summary(datos$edad) debe estar entre 18 y 80.
# table(datos$educacion) debe tener aproximadamente 150, 225 y 125.


# ---- 3. Aleatorizacion 50/50 ----------------------------------

# Cada respondiente recibe la version A (control) o B (tratamiento)
# con probabilidad 0.5, independiente de sus covariables.

datos <- datos %>%
  mutate(
    # HINT: crea un vector de tratamiento aleatorio 0/1 de longitud n().
    # Usa sample(x, size, replace). x = c(0, 1), size = n(), replace = TRUE.
    tratamiento = ___,
    # HINT: crea la variable version segun tratamiento.
    # Si tratamiento == 1 -> "familias en pobreza",
    # si tratamiento == 0 -> "asistencia social".
    # Usa if_else(condicion, valor_si_TRUE, valor_si_FALSE).
    version = ___
  )

# Verificar que la aleatorizacion produjo ~50/50
table(datos$version)

# CHECK: table(datos$version) debe dar aproximadamente 250 en cada grupo
# (puede variar +/- 25 por azar).


# ---- 4. Simular las respuestas --------------------------------

# El modelo generador es:
#   apoyo = mu_0 + tau * tratamiento + ruido
# donde ruido ~ N(0, sigma^2).
# Truncamos entre 1 y 7 para respetar la escala Likert.

datos <- datos %>%
  mutate(
    # HINT: apoyo latente = mu_0 + tau * tratamiento + ruido normal.
    # El ruido se genera con rnorm(n(), mean = 0, sd = sigma).
    apoyo_latente = ___,
    # HINT: truncar apoyo_latente al rango 1-7 y redondear a entero.
    # Usa pmax(1, ...) para no bajar de 1, pmin(7, ...) para no pasar de 7,
    # y round() para llevar a entero. Anida las funciones.
    apoyo         = ___
  )

# Distribucion del outcome por brazo
# HINT: agrupar datos por version, resumir con n(), mean(apoyo), sd(apoyo),
# y pasar a kable(digits = 3). Encadena con %>%.
datos %>%
  group_by(___) %>%
  summarise(
    n     = ___,
    media = ___,
    sd    = ___,
    .groups = "drop"
  ) %>%
  kable(digits = 3)

# CHECK: la media en "familias en pobreza" debe ser aproximadamente
# 0.6 mayor que en "asistencia social" (con ruido; espera algo cerca de
# 0.3-0.9 de diferencia).


# ---- 5. Analisis: comparacion de medias -----------------------

# Primer estimador ingenuo: diferencia simple de medias.

# HINT: usa t.test() con la formula apoyo ~ tratamiento y data = datos.
# Guarda el resultado en test_medias.
test_medias <- ___
print(test_medias)

# Reporte tidy
# HINT: pasar test_medias a tidy(), luego seleccionar las columnas
# estimate, conf.low, conf.high, p.value, y pasarlo a kable(digits = 3).
tidy(test_medias) %>%
  select(___) %>%
  kable(digits = 3)

# CHECK: el estimate debe ser negativo si mide grupo 0 - grupo 1,
# con magnitud cerca de 0.6. El p.value debe ser < 0.05.


# ---- 6. Analisis: regresion con covariables -------------------

# Segundo estimador: regresion lineal con covariables.
# El coeficiente de tratamiento sigue estimando el efecto causal
# (bajo aleatorizacion), pero con intervalo de confianza mas apretado
# porque la varianza residual es menor.

# HINT: ajusta lm() con formula apoyo ~ tratamiento + edad + educacion,
# data = datos. Guarda en modelo.
modelo <- ___

# HINT: tidy(modelo, conf.int = TRUE) para tabla ordenada,
# luego filter para quedarnos solo con la fila term == "tratamiento",
# y kable(digits = 3).
tidy(modelo, conf.int = TRUE) %>%
  filter(___) %>%
  kable(digits = 3)

# Ver el modelo completo si lo necesitas
summary(modelo)

# CHECK: el coeficiente de tratamiento debe ser cercano a 0.6 (tau)
# y el intervalo de confianza mas angosto que el del t-test simple.


# ---- 7. Verificar balance de covariables ----------------------

# Si la aleatorizacion funciono, los grupos deben tener covariables
# balanceadas en promedio. Diferencias grandes sugieren problemas.

# HINT: agrupar datos por version y resumir con:
# - edad_media    = mean(edad)
# - edad_sd       = sd(edad)
# - prop_basica   = mean(educacion == "Basica")
# - prop_secund   = mean(educacion == "Secundaria")
# - prop_superior = mean(educacion == "Superior")
# Guarda el resultado en balance.
balance <- datos %>%
  group_by(___) %>%
  summarise(
    edad_media    = ___,
    edad_sd       = ___,
    prop_basica   = ___,
    prop_secund   = ___,
    prop_superior = ___,
    .groups = "drop"
  )
kable(balance, digits = 3)

# CHECK: las edades medias y proporciones educativas deben ser muy
# similares entre las dos versiones (diferencia < 2 años y < 0.05).


# ---- 8. Manipulation check simulado --------------------------

# En un experimento real, agregariamos una pregunta que verifica
# que el respondiente leyo el estimulo. Aqui simulamos que 90%
# procesaron el estimulo correctamente.

datos <- datos %>%
  # HINT: crea check_ok como Bernoulli con probabilidad 0.9.
  # Usa rbinom(n(), size = 1, prob = 0.9).
  mutate(check_ok = ___)

# Analisis restringido a quienes pasaron el check
# HINT: mismo lm() que en la seccion 6 pero con data = filter(datos, check_ok == 1).
modelo_check <- lm(
  ___,
  data = ___
)

tidy(modelo_check, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3)

# CHECK: el coeficiente restringido a check_ok == 1 puede ser algo
# mayor o similar al del modelo completo (el filtro reduce ruido).


# ---- 9. Tabla consolidada de resultados -----------------------

# HINT: combinar tres tibbles con bind_rows():
# 1) tidy(test_medias, conf.int = TRUE) con columna extra modelo = "T-test"
# 2) tidy(modelo, conf.int = TRUE) filtrado a term == "tratamiento",
#    con modelo = "OLS + covariables"
# 3) tidy(modelo_check, conf.int = TRUE) filtrado a term == "tratamiento",
#    con modelo = "OLS restringido a check_ok"
#
# OJO CON EL SIGNO: t.test(apoyo ~ tratamiento) reporta la diferencia
# como mean(grupo 0) - mean(grupo 1), es decir con signo opuesto al del
# coeficiente de la regresion. Antes del bind_rows, en la fila del T-test,
# invierte estimate y las cotas del IC:
#   mutate(estimate = -estimate,
#          conf_low_nuevo = -conf.high,
#          conf_high_nuevo = -conf.low,
#          conf.low = conf_low_nuevo, conf.high = conf_high_nuevo)
# Asi las tres filas hablan del mismo estimando y coinciden en signo.
#
# Luego seleccionar modelo, estimate, conf.low, conf.high, p.value.
resultados <- bind_rows(
  tidy(test_medias, conf.int = TRUE) %>%
    mutate(
      modelo = ___,
      estimate = ___,
      conf_low_nuevo = ___,
      conf_high_nuevo = ___,
      conf.low = conf_low_nuevo,
      conf.high = conf_high_nuevo
    ) %>%
    select(-conf_low_nuevo, -conf_high_nuevo),
  tidy(modelo, conf.int = TRUE) %>%
    filter(___) %>%
    mutate(modelo = ___),
  tidy(modelo_check, conf.int = TRUE) %>%
    filter(___) %>%
    mutate(modelo = ___)
) %>%
  select(___)

cat("\n=== Resultados PD1 ===\n")
kable(resultados, digits = 3)

# CHECK: tres filas, una por modelo. Los tres estimates deben ser
# positivos y de magnitud parecida (cerca de 0.6). Si el T-test te sale
# con signo opuesto a las regresiones, es porque olvidaste invertirlo.


# ---- 10. Visualizacion ----------------------------------------

# HINT: boxplot con ggplot.
# - aes(x = version, y = apoyo, fill = version).
# - geom_boxplot(alpha = 0.6).
# - stat_summary con fun = mean, geom = "point", shape = 23, size = 3, fill = "white".
# - scale_fill_manual(values = c("#5A6472", "#1E4266")).
# - labs con title "Apoyo declarado por version del estimulo",
#   subtitle mostrando n y tau, x = NULL, y = "Apoyo (escala 1-7)".
# - theme_minimal() y theme(legend.position = "none").
grafico <- ggplot(datos, aes(x = ___, y = ___, fill = ___)) +
  geom_boxplot(alpha = ___) +
  stat_summary(
    fun = ___, geom = "point",
    shape = 23, size = 3, fill = "white"
  ) +
  scale_fill_manual(values = ___) +
  labs(
    title    = ___,
    subtitle = paste0("n = ", n, "; efecto verdadero tau = ", tau),
    x        = NULL,
    y        = ___
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(grafico)

# CHECK: dos cajas visibles, la del tratamiento ligeramente mas arriba.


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
