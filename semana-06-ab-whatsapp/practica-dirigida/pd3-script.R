# =============================================================
# Practica Dirigida 3
# Curso 1INT46 - Bloque IV - Semana 6
# Diseño y analisis de un A/B test con recordatorios SMS
#
# Escenario: caja microfinanciera peruana lanza un piloto a la
# Karlan et al. 2016. Aleatoriza al 50% a recibir un SMS mensual
# durante 6 meses. Compliance imperfecto (~85%). El outcome es
# haber alcanzado la meta de ahorro declarada.
#
# La base ya viene lista en datos_pd3.csv. Ver generar-datos.R
# si te interesa como se construyo.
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

datos <- read_csv("datos_pd3.csv", show_col_types = FALSE)

# Columnas:
#   cliente_id           id unico
#   edad, ingreso        covariables demograficas
#   ciudad               Lima / Piura / Trujillo / Arequipa
#   experiencia_bancaria nueva / media / alta
#   asignacion (Z)       0 = control, 1 = brazo tratamiento
#   recibio_sms (D)      0 = no recibio SMS, 1 = si lo recibio
#   logro_meta (Y)       0 = no alcanzo meta, 1 = si la alcanzo

cat("N total:", nrow(datos), "\n")
glimpse(datos)


# ---- 2. Balance por brazo -------------------------------------

cat("\n== Distribucion asignacion x recepcion ==\n")
datos %>%
  count(asignacion, recibio_sms) %>%
  print()

cat("\n== Compliance en brazo tratamiento ==\n")
p_compliance <- datos %>%
  filter(asignacion == 1) %>%
  summarise(tasa = mean(recibio_sms)) %>%
  pull(tasa)
cat("p_compliance =", round(p_compliance, 3), "\n")

cat("\n== Balance de covariables por brazo ==\n")
datos %>%
  group_by(asignacion) %>%
  summarise(
    n = n(),
    edad_prom = mean(edad),
    ingreso_prom = mean(ingreso),
    pct_lima = mean(ciudad == "Lima"),
    pct_exp_nueva = mean(experiencia_bancaria == "nueva"),
    pct_exp_alta = mean(experiencia_bancaria == "alta")
  ) %>%
  kable(digits = 3)


# ---- 3. Estimador ITT (intent-to-treat) -----------------------

cat("\n=== ESTIMADOR ITT ===\n")

# Comparacion simple de medias
itt_simple <- datos %>%
  group_by(asignacion) %>%
  summarise(logro = mean(logro_meta), n = n(), .groups = "drop")
print(itt_simple)

# Regresion OLS con controles
mod_itt <- lm(
  logro_meta ~ asignacion + edad + log(ingreso) +
    as.factor(ciudad) + as.factor(experiencia_bancaria),
  data = datos
)
cat("\nOLS con controles (coeficiente de asignacion):\n")
tidy(mod_itt, conf.int = TRUE) %>%
  filter(term == "asignacion") %>%
  kable(digits = 4)


# ---- 4. Estimador TOT (con instrumento) -----------------------

cat("\n=== ESTIMADOR TOT ===\n")

# Metodo 1: TOT = ITT / p_compliance (Bloom 1984)
itt_hat <- coef(mod_itt)["asignacion"]
tot_bloom <- itt_hat / p_compliance
cat(sprintf("ITT estimado    : %.4f\n", itt_hat))
cat(sprintf("Compliance      : %.4f\n", p_compliance))
cat(sprintf("TOT = ITT / p   : %.4f\n", tot_bloom))

# Metodo 2: IV/2SLS explicito
# Z = asignacion instrumenta a D = recibio_sms
mod_tot <- ivreg(
  logro_meta ~ recibio_sms + edad + log(ingreso) +
    as.factor(ciudad) + as.factor(experiencia_bancaria) |
    asignacion + edad + log(ingreso) +
    as.factor(ciudad) + as.factor(experiencia_bancaria),
  data = datos
)
cat("\nIV/2SLS (AER::ivreg), coeficiente de recibio_sms:\n")
tidy(mod_tot, conf.int = TRUE) %>%
  filter(term == "recibio_sms") %>%
  kable(digits = 4)


# ---- 5. Heterogeneidad por experiencia bancaria ---------------

cat("\n=== HETEROGENEIDAD (ITT por subgrupo) ===\n")

datos %>%
  group_by(experiencia_bancaria, asignacion) %>%
  summarise(logro = mean(logro_meta), n = n(), .groups = "drop") %>%
  pivot_wider(names_from = asignacion, values_from = c(logro, n)) %>%
  mutate(brecha_itt = logro_1 - logro_0) %>%
  kable(digits = 3)

# Interaccion en regresion
mod_het <- lm(
  logro_meta ~ asignacion * experiencia_bancaria +
    edad + log(ingreso) + as.factor(ciudad),
  data = datos
)
cat("\nInteraccion asignacion x experiencia_bancaria:\n")
tidy(mod_het, conf.int = TRUE) %>%
  filter(grepl("asignacion", term)) %>%
  kable(digits = 4)


# ---- 6. Calculo de tamaño de muestra --------------------------

cat("\n=== POWER CALC ===\n")

# Para detectar tau = 0.06 sobre baseline p0 = 0.30 con
# alpha = 0.05 y potencia 0.80:
pc <- power.prop.test(
  p1 = 0.30, p2 = 0.36,
  sig.level = 0.05, power = 0.80
)
cat("n requerido por brazo (compliance perfecto):",
    ceiling(pc$n), "\n")
cat("n total (compliance perfecto):",
    ceiling(pc$n) * 2, "\n")

# Con compliance del 85% el efecto ITT baja a ~5.1 pp,
# por lo que el n requerido sube.
pc_c <- power.prop.test(
  p1 = 0.30, p2 = 0.30 + 0.06 * p_compliance,
  sig.level = 0.05, power = 0.80
)
cat("n requerido por brazo (compliance 85%):",
    ceiling(pc_c$n), "\n")
cat("n total (compliance 85%):",
    ceiling(pc_c$n) * 2, "\n")


# ---- 7. Visualizacion -----------------------------------------

grafico <- datos %>%
  group_by(experiencia_bancaria, asignacion) %>%
  summarise(
    logro = mean(logro_meta),
    se = sqrt(logro * (1 - logro) / n()),
    .groups = "drop"
  ) %>%
  mutate(brazo = ifelse(asignacion == 1, "Tratamiento", "Control")) %>%
  ggplot(aes(x = experiencia_bancaria, y = logro, fill = brazo)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = logro - 1.96 * se, ymax = logro + 1.96 * se),
    position = position_dodge(width = 0.8), width = 0.2
  ) +
  scale_fill_manual(values = c("#5A6472", "#1E4266")) +
  labs(
    title = "Tasa de logro de meta por brazo y experiencia bancaria",
    x = "Experiencia bancaria",
    y = "Proporcion que alcanzo la meta",
    fill = NULL
  ) +
  theme_minimal()

print(grafico)

cat("\n=== PD3 completada ===\n")
