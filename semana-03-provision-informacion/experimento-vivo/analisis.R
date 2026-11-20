# =============================================================
# Analisis del experimento en vivo - 1INT46 Semana 3
# Information provision (pobreza / INEI)
# Curso 1INT46 . Bloque 2 . FCCSS PUCP . 2026-2
# =============================================================
#
# Este script:
#   1) lee las respuestas desde el Excel descargado del Sheet,
#   2) estima: primera etapa (creencia), ITT (apoyo),
#      manipulation check, e IV (creencia -> apoyo),
#   3) grafica los resultados para proyectar en clase.
#
# Como bajar el Excel (antes de correr este script):
#   - Abrir el Google Sheet donde caen las respuestas.
#   - Menu Archivo > Descargar > Microsoft Excel (.xlsx).
#   - Guardarlo con el nombre / ruta que apunta ARCHIVO_RESPUESTAS.
# =============================================================


# ---- Configuracion ------------------------------------------

ARCHIVO_RESPUESTAS <- "respuestas-simuladas.xlsx"
HOJA_RESPUESTAS   <- "semana03"
VALOR_OFICIAL     <- 27.6


# ---- Librerias ----------------------------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "broom", "ggplot2", "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(readxl)
library(dplyr)
library(tidyr)
library(broom)
library(ggplot2)
library(knitr)


# ---- 1. Leer y limpiar --------------------------------------

if (!file.exists(ARCHIVO_RESPUESTAS)) {
  stop("No encuentro '", ARCHIVO_RESPUESTAS, "'. Descargalo del Sheet ",
       "(Archivo > Descargar > Excel .xlsx) y actualiza la ruta arriba.")
}

datos <- read_excel(ARCHIVO_RESPUESTAS, sheet = HOJA_RESPUESTAS) %>%
  mutate(
    tratamiento = as.integer(tratamiento),
    prior       = as.numeric(prior),
    posterior   = as.numeric(posterior),
    apoyo       = as.integer(apoyo),
    check_ok    = as.integer(check_ok)
  ) %>%
  filter(!is.na(prior), !is.na(posterior), !is.na(apoyo))

cat("N total de respuestas validas:", nrow(datos), "\n\n")
cat("Distribucion por brazo:\n")
print(table(datos$brazo))


# ---- 2. Descriptivos ----------------------------------------

resumen <- datos %>%
  group_by(brazo) %>%
  summarise(
    n           = n(),
    prior_m     = mean(prior),
    posterior_m = mean(posterior),
    apoyo_m     = mean(apoyo),
    .groups = "drop"
  )
cat("\nDescriptivos por brazo:\n")
print(kable(resumen, digits = 2))


# ---- 3. Primera etapa: efecto en la creencia ----------------

mod_prim <- lm(posterior ~ tratamiento, data = datos)
cat("\n=== Primera etapa: posterior ~ tratamiento ===\n")
tidy(mod_prim, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>%
  print()


# ---- 4. ITT: efecto en el apoyo -----------------------------

mod_itt <- lm(apoyo ~ tratamiento, data = datos)
cat("\n=== ITT: apoyo ~ tratamiento ===\n")
tidy(mod_itt, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>%
  print()


# ---- 5. IV: efecto de la creencia sobre el apoyo ------------
#
# 2SLS "a mano" con dos lm() para no depender del paquete AER.
# El coeficiente puntual es identico al que daria ivreg(); el SE
# de la segunda etapa NO es el correcto (no ajusta por la
# incertidumbre de la primera). Para clase sirve; para paper se
# corregiria con ivreg o fixest.

if (nrow(datos) >= 30) {
  et1 <- lm(posterior ~ tratamiento, data = datos)
  datos$posterior_hat <- fitted(et1)
  et2 <- lm(apoyo ~ posterior_hat, data = datos)

  cat("\n=== IV (2SLS a mano): apoyo ~ posterior_hat ===\n")
  tidy(et2, conf.int = TRUE) %>%
    filter(term == "posterior_hat") %>%
    select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
    kable(digits = 4) %>%
    print()

  # Wald equivalente: ITT_Y / primera_etapa
  wald <- coef(lm(apoyo ~ tratamiento, data = datos))["tratamiento"] /
          coef(et1)["tratamiento"]
  cat("\nEstimador de Wald (ITT / primera etapa) =", round(wald, 4), "\n")
} else {
  cat("\nMuestra chica (< 30) para IV; salteando.\n")
}


# ---- 6. Manipulation check ----------------------------------

cat("\n=== Manipulation check por brazo ===\n")
datos %>%
  group_by(brazo) %>%
  summarise(
    n            = n(),
    check_ok_pct = 100 * mean(check_ok),
    .groups = "drop"
  ) %>%
  kable(digits = 1) %>%
  print()


# ---- 7. Robustez: solo quienes pasaron el manipulation check ---
#
# Filtrar por check_ok rompe la aleatorizacion (los que pasan el
# check pueden ser distintos entre brazos). Pero sirve para ver si
# el efecto se hace mas nitido entre quienes efectivamente
# procesaron la senal. Compara este bloque contra el ITT de arriba.

datos_r <- filter(datos, check_ok == 1)

cat("\n--- Robustez: submuestra check_ok == 1 ---\n")
cat("N restringido:", nrow(datos_r), "de", nrow(datos), "\n")
print(table(datos_r$brazo))

cat("\nDescriptivos restringidos:\n")
datos_r %>%
  group_by(brazo) %>%
  summarise(
    n           = n(),
    prior_m     = mean(prior),
    posterior_m = mean(posterior),
    apoyo_m     = mean(apoyo),
    .groups = "drop"
  ) %>%
  kable(digits = 2) %>% print()

cat("\n=== Primera etapa (restringida a check_ok == 1) ===\n")
lm(posterior ~ tratamiento, data = datos_r) %>%
  tidy(conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>% print()

cat("\n=== ITT (restringida a check_ok == 1) ===\n")
lm(apoyo ~ tratamiento, data = datos_r) %>%
  tidy(conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>% print()


# ---- 8. Grafico: prior vs posterior por brazo ---------------

paleta <- c("Control" = "#5A6472", "Info INEI" = "#1E4266")

grafico <- datos %>%
  select(brazo, prior, posterior) %>%
  pivot_longer(c(prior, posterior), names_to = "momento", values_to = "creencia") %>%
  mutate(momento = factor(momento, levels = c("prior", "posterior"),
                          labels = c("Prior", "Posterior"))) %>%
  ggplot(aes(x = creencia, fill = brazo, color = brazo)) +
  geom_density(alpha = 0.35, linewidth = 0.6) +
  geom_vline(xintercept = VALOR_OFICIAL, linetype = "dashed",
             color = "#8B2E1F") +
  facet_wrap(~ momento, ncol = 2) +
  scale_fill_manual(values = paleta) +
  scale_color_manual(values = paleta) +
  labs(
    title    = "Creencia sobre la tasa de pobreza (prior vs posterior)",
    subtitle = paste0("Experimento en vivo 1INT46 semana 3; n = ", nrow(datos),
                      "; linea roja = valor INEI ", VALOR_OFICIAL, "%"),
    x        = "Creencia (%)",
    y        = "Densidad",
    fill = NULL, color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))

print(grafico)

# ggsave("creencias-por-brazo.png", grafico, width = 7, height = 3.5)


# ---- 9. Puntos para discutir en clase -----------------------

cat("\nPuntos a discutir con los alumnos:\n")
cat("- Signo y magnitud del efecto en la creencia vs. lo esperado.\n")
cat("- Ancho del IC dado el N real recolectado.\n")
cat("- Comparar magnitud del efecto en creencia vs. en apoyo (patron Kuziemko).\n")
cat("- Tasa de manipulation check por brazo: capto la senal quien debia?\n")
cat("- Comparacion con la PC1 simulada (n=800, w=0.55, beta_policy=0.038).\n")
