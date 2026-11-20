# ============================================================
# Curso 1INT46 - Bloque IV - Semana 6 - PD3
# Generador de la base para el ejercicio de A/B test SMS ahorro
#
# NOTA PARA EL ALUMNO: no necesitas correr este script.
# La base ya viene lista en datos_pd3.csv. Este archivo queda
# solo para dejar transparente el proceso generador (DGP).
#
# Escenario: caja microfinanciera peruana lanza un piloto de
# recordatorios SMS a clientes con cuenta de ahorro programado
# con meta declarada. Aleatoriza al 50% a recibir un SMS mensual
# durante 6 meses. Compliance imperfecto (85%). Efecto verdadero
# del recordatorio: 6 pp sobre la probabilidad de alcanzar la
# meta, con 3 pp adicionales para clientes con experiencia
# bancaria "nueva" (mayor beneficio marginal).
# ============================================================

library(dplyr)
library(tidyr)
library(readr)

set.seed(1946)

n <- 10000

# --- Muestra base ---
datos <- tibble(
  cliente_id = 1:n,
  edad = round(rnorm(n, 38, 12)),
  ingreso = round(rlnorm(n, log(1500), 0.7)),
  ciudad = sample(
    c("Lima", "Piura", "Trujillo", "Arequipa"),
    n, replace = TRUE,
    prob = c(0.55, 0.15, 0.15, 0.15)
  ),
  experiencia_bancaria = sample(
    c("nueva", "media", "alta"),
    n, replace = TRUE,
    prob = c(0.35, 0.45, 0.20)
  )
) %>%
  mutate(edad = pmax(18, pmin(75, edad)))

# --- Aleatorizacion 50/50 (asignacion = Z) ---
datos <- datos %>%
  mutate(
    asignacion = sample(c(0, 1), n(), replace = TRUE)
  )

# --- Compliance: 85% de los asignados recibe el SMS (D) ---
datos <- datos %>%
  mutate(
    recibio_sms = ifelse(
      asignacion == 1,
      rbinom(n(), 1, 0.85),
      0
    )
  )

# --- Outcome (Y): probabilidad de alcanzar la meta a 6 meses ---
# Efecto verdadero del SMS = 6 pp, +3 pp adicional en experiencia nueva.
# Base = 30% de logro sin tratamiento; efectos por experiencia y ciudad.
lp <- with(datos,
  0.30 +
    0.06 * recibio_sms +
    0.03 * recibio_sms * (experiencia_bancaria == "nueva") -
    0.02 * (experiencia_bancaria == "alta") +
    0.01 * (ciudad == "Lima") +
    rnorm(nrow(datos), 0, 0.05)
)

datos$logro_meta <- rbinom(n, 1, pmax(0.01, pmin(0.99, lp)))

# --- Guardar ---
write_csv(
  datos,
  "datos_pd3.csv"
)

# --- Verificacion rapida ---
cat("N total:", nrow(datos), "\n")
cat("Asignados a tratamiento:", sum(datos$asignacion), "\n")
cat("Compliance efectivo:",
    round(mean(datos$recibio_sms[datos$asignacion == 1]), 3), "\n")
cat("Logro promedio | Z=0:",
    round(mean(datos$logro_meta[datos$asignacion == 0]), 3), "\n")
cat("Logro promedio | Z=1:",
    round(mean(datos$logro_meta[datos$asignacion == 1]), 3), "\n")
cat("ITT observado:",
    round(
      mean(datos$logro_meta[datos$asignacion == 1]) -
        mean(datos$logro_meta[datos$asignacion == 0]),
      3
    ), "\n")
