# =============================================================
# Practica Dirigida 3 - VERSION EJERCICIO
# Curso 1INT46 - Bloque IV - Semana 6
# Diseño y analisis de un A/B test con recordatorios SMS
#
# INSTRUCCIONES:
#  - Reemplaza cada '___' con el codigo que corresponde.
#  - Antes de cada blank tienes un comentario '# HINT:' que
#    explica que debe hacer la linea y que funcion R usar.
#  - Al final de cada seccion hay un '# CHECK:' con la
#    verificacion que debes correr.
#  - No modifiques las secciones de librerias, set.seed ni los
#    comentarios de seccion (los '# ----').
#
# La base ya viene lista en datos_pd3.csv (mismo directorio).
# Ver generar-datos.R si te interesa como se construyo.
#
# Docente: Jose Antonio Mendoza Sanchez, PUCP 2026-2.
# =============================================================


# ---- 0. Paquetes y semilla ------------------------------------

pkgs <- c("dplyr", "tidyr", "ggplot2", "broom", "knitr",
          "sandwich", "lmtest", "readr", "AER")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(
  missing, repos = "https://cran.r-project.org"
)

library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(knitr)
library(sandwich)
library(lmtest)
library(readr)
library(AER)

set.seed(1946)


# ---- 1. Cargar la base ----------------------------------------

# HINT: usa read_csv() del paquete readr para leer el archivo
# "datos_pd3.csv" que esta en el mismo directorio. Pasa el argumento
# show_col_types = FALSE para no ver el mensaje de tipos.
datos <- ___

# Columnas esperadas:
#   cliente_id           id unico
#   edad, ingreso        covariables demograficas
#   ciudad               Lima / Piura / Trujillo / Arequipa
#   experiencia_bancaria nueva / media / alta
#   asignacion (Z)       0 = control, 1 = brazo tratamiento
#   recibio_sms (D)      0 = no recibio SMS, 1 = si lo recibio
#   logro_meta (Y)       0 = no alcanzo meta, 1 = si la alcanzo

cat("N total:", nrow(datos), "\n")
glimpse(datos)

# CHECK: debe imprimir 10000 filas y 8 columnas.


# ---- 2. Balance por brazo -------------------------------------

cat("\n== Distribucion asignacion x recepcion ==\n")
# HINT: cuenta cuantos clientes hay en cada combinacion de
# asignacion y recibio_sms. Usa count() de dplyr.
datos %>%
  ___ %>%
  print()

cat("\n== Compliance en brazo tratamiento ==\n")
# HINT: filtra los clientes con asignacion == 1 y calcula la
# media de recibio_sms. Extraela con pull() a una variable
# escalar llamada p_compliance.
p_compliance <- datos %>%
  filter(___) %>%
  summarise(tasa = mean(___)) %>%
  pull(tasa)
cat("p_compliance =", round(p_compliance, 3), "\n")

# CHECK: p_compliance debe estar cerca de 0.85.

cat("\n== Balance de covariables por brazo ==\n")
# HINT: agrupa por asignacion y calcula n, edad promedio,
# ingreso promedio, porcentaje en Lima, porcentaje con
# experiencia nueva, porcentaje con experiencia alta.
datos %>%
  group_by(___) %>%
  summarise(
    n = n(),
    edad_prom = ___,
    ingreso_prom = ___,
    pct_lima = ___,
    pct_exp_nueva = ___,
    pct_exp_alta = ___
  ) %>%
  kable(digits = 3)

# CHECK: los promedios deben ser casi identicos entre brazos
# (aleatorizacion 50/50 con n=10000 debe balancear bien).


# ---- 3. Estimador ITT (intent-to-treat) -----------------------

cat("\n=== ESTIMADOR ITT ===\n")

# Comparacion simple de medias
# HINT: agrupa por asignacion y calcula la media de logro_meta
# (columna logro) y el tamaño del grupo (columna n).
itt_simple <- datos %>%
  group_by(asignacion) %>%
  ___
print(itt_simple)

# Regresion OLS con controles
# HINT: ajusta un lm con logro_meta como respuesta y como
# predictores: asignacion, edad, log(ingreso), as.factor(ciudad)
# y as.factor(experiencia_bancaria). data = datos.
mod_itt <- ___

cat("\nOLS con controles (coeficiente de asignacion):\n")
# HINT: pasa mod_itt por tidy(..., conf.int = TRUE), quedate con
# la fila term == "asignacion" y muestra con kable(digits = 4).
tidy(mod_itt, conf.int = TRUE) %>%
  ___ %>%
  kable(digits = 4)

# CHECK: el coeficiente de asignacion deberia rondar 0.05 (menor
# que tau_verdadero = 0.06 porque el compliance no es perfecto),
# con IC 95% positivo y p-valor pequeño.


# ---- 4. Estimador TOT (con instrumento) -----------------------

cat("\n=== ESTIMADOR TOT ===\n")

# Metodo 1: TOT = ITT / p_compliance (Bloom 1984)
# HINT: extrae el coeficiente "asignacion" de mod_itt con
# coef(mod_itt)["asignacion"].
itt_hat <- ___
# HINT: la formula del TOT bajo cumplimiento monotono es
# ITT dividido por la tasa de compliance.
tot_bloom <- ___
cat(sprintf("ITT estimado    : %.4f\n", itt_hat))
cat(sprintf("Compliance      : %.4f\n", p_compliance))
cat(sprintf("TOT = ITT / p   : %.4f\n", tot_bloom))

# Metodo 2: IV/2SLS explicito con AER::ivreg
# HINT: la sintaxis de ivreg es
#   ivreg(Y ~ D + X | Z + X, data = ...)
# donde D es la variable endogena (recibio_sms), Z es el
# instrumento (asignacion), y X son las covariables.
# La formula debe repetir las covariables a los dos lados de "|".
mod_tot <- ___

cat("\nIV/2SLS (AER::ivreg), coeficiente de recibio_sms:\n")
tidy(mod_tot, conf.int = TRUE) %>%
  filter(term == "recibio_sms") %>%
  kable(digits = 4)

# CHECK: los dos metodos deben dar valores casi identicos.
# tot_bloom deberia ser aproximadamente itt_hat / 0.85 y
# acercarse a tau_verdadero = 0.06.


# ---- 5. Heterogeneidad por experiencia bancaria ---------------

cat("\n=== HETEROGENEIDAD (ITT por subgrupo) ===\n")

# HINT: agrupa por experiencia_bancaria y asignacion, calcula
# media de logro_meta y n. Luego usa pivot_wider con
# names_from = asignacion, values_from = c(logro, n). Crea
# la columna brecha_itt = logro_1 - logro_0.
datos %>%
  group_by(___, ___) %>%
  summarise(logro = mean(logro_meta), n = n(), .groups = "drop") %>%
  ___ %>%
  mutate(brecha_itt = ___) %>%
  kable(digits = 3)

# HINT: ajusta un lm con la interaccion asignacion x
# experiencia_bancaria mas las otras covariables. Usa el
# operador "*" para incluir efectos principales e interaccion.
mod_het <- ___

cat("\nInteraccion asignacion x experiencia_bancaria:\n")
tidy(mod_het, conf.int = TRUE) %>%
  filter(grepl("asignacion", term)) %>%
  kable(digits = 4)

# CHECK: la brecha_itt en el subgrupo "nueva" deberia ser la
# mas grande (recuerda que agregamos 0.03 extra en la
# simulacion del outcome para experiencia nueva).


# ---- 6. Calculo de tamaño de muestra --------------------------

cat("\n=== POWER CALC ===\n")

# HINT: usa power.prop.test() con p1 = 0.30, p2 = 0.36
# (efecto verdadero 6 pp bajo compliance perfecto),
# sig.level = 0.05, power = 0.80. La funcion devuelve una
# lista; el n por brazo esta en el elemento $n.
pc <- ___
cat("n requerido por brazo (compliance perfecto):",
    ceiling(pc$n), "\n")
cat("n total (compliance perfecto):",
    ceiling(pc$n) * 2, "\n")

# HINT: repite el calculo pero ahora con p2 = 0.30 + 0.06 *
# p_compliance (el efecto ITT baja porque no todos reciben).
pc_c <- ___
cat("n requerido por brazo (compliance 85%):",
    ceiling(pc_c$n), "\n")
cat("n total (compliance 85%):",
    ceiling(pc_c$n) * 2, "\n")

# CHECK: el n con compliance imperfecto debe ser mayor que el
# n con compliance perfecto (los mismos efectos verdaderos
# requieren mas muestra cuando hay ruido en la exposicion).


# ---- 7. Visualizacion -----------------------------------------

# HINT: reproduce el grafico de barras. Agrupa por
# experiencia_bancaria y asignacion, calcula logro (mean) y
# se = sqrt(p*(1-p)/n). Crea columna brazo con ifelse().
# Grafica ggplot con x = experiencia_bancaria, y = logro,
# fill = brazo. Usa geom_col(position = position_dodge(width = 0.8),
# width = 0.7) y geom_errorbar con ymin/ymax = logro +/- 1.96*se.
# Colores: c("#5A6472", "#1E4266"). Titulo y ejes en español.
grafico <- datos %>%
  group_by(experiencia_bancaria, asignacion) %>%
  summarise(
    logro = mean(logro_meta),
    se = sqrt(logro * (1 - logro) / n()),
    .groups = "drop"
  ) %>%
  mutate(brazo = ifelse(asignacion == 1, "Tratamiento", "Control")) %>%
  ggplot(aes(x = experiencia_bancaria, y = logro, fill = brazo)) +
  ___ +
  ___ +
  scale_fill_manual(values = c("#5A6472", "#1E4266")) +
  labs(
    title = "Tasa de logro de meta por brazo y experiencia bancaria",
    x = "Experiencia bancaria",
    y = "Proporcion que alcanzo la meta",
    fill = NULL
  ) +
  theme_minimal()

print(grafico)

# CHECK: el grafico debe mostrar tres pares de barras (una por
# nivel de experiencia bancaria), con la barra "Tratamiento"
# mas alta que "Control" en los tres, y la brecha visualmente
# mayor en "nueva".

cat("\n=== PD3 ejercicio completada ===\n")
