# =============================================================
# Analisis del experimento en vivo — 1INT46 Semana 2
# Curso 1INT46 · Bloque 2 · FCCSS PUCP · 2026-2
# =============================================================
#
# Este script:
#   1) lee las respuestas desde un archivo Excel que descargaste
#      manualmente desde Google Sheets,
#   2) analiza el efecto del framing sobre el apoyo declarado
#      con la misma logica del PD1 (t-test + regresion + check),
#   3) grafica los resultados.
#
# Como bajar el Excel (antes de correr este script):
#   - Abri el Google Sheet donde caen las respuestas.
#   - Menu Archivo > Descargar > Microsoft Excel (.xlsx).
#   - Movelo a la MISMA carpeta donde esta este script,
#     y renombralo a "respuestas.xlsx".
# =============================================================


# ---- Configuracion ------------------------------------------

# Ruta al archivo que descargaste desde Google Sheets.
# Por defecto lo busca en la misma carpeta del script con nombre
# "respuestas.xlsx". Si lo pusiste en otro lugar o con otro nombre,
# reemplaza el string entre comillas.
ARCHIVO_RESPUESTAS <- "Experimento_1.xlsx"


# ---- Librerias ----------------------------------------------

pkgs <- c("readxl", "dplyr", "tidyr", "broom", "ggplot2", "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(readxl)     # leer .xlsx
library(dplyr)
library(tidyr)
library(broom)
library(ggplot2)
library(knitr)


# ---- 1. Leer y limpiar --------------------------------------

if (!file.exists(ARCHIVO_RESPUESTAS)) {
  stop("No encuentro '", ARCHIVO_RESPUESTAS, "' en la carpeta de trabajo. ",
       "Descargalo desde Google Sheets (Archivo > Descargar > Excel .xlsx) ",
       "y ponelo en la misma carpeta que este script.")
}

datos <- read_excel(ARCHIVO_RESPUESTAS) %>%
  mutate(
    tratamiento = as.integer(tratamiento),
    apoyo       = as.integer(apoyo),
    check_ok    = as.integer(check_ok)
  )

cat("N total de respuestas:", nrow(datos), "\n\n")
cat("Distribucion por brazo:\n")
print(table(datos$version))


# ---- 2. Descriptivos ----------------------------------------

resumen <- datos %>%
  group_by(version) %>%
  summarise(
    n           = n(),
    media_apoyo = mean(apoyo),
    sd_apoyo    = sd(apoyo),
    .groups = "drop"
  )
cat("\nDescriptivos por brazo:\n")
print(kable(resumen, digits = 3))


# ---- 3. T-test (diferencia de medias) -----------------------

test_medias <- t.test(apoyo ~ tratamiento, data = datos)
print(test_medias)


# ---- 4. Regresion OLS ---------------------------------------

# Sin covariables (equivalente a t-test bajo homocedasticidad).
# El experimento en vivo no recoge covariables, asi que aca solo
# tenemos el estimador simple. Si en el futuro agregas demograficos
# al shiny, este bloque se extiende con:
#   lm(apoyo ~ tratamiento + edad + educacion, data = datos)
modelo_simple <- lm(apoyo ~ tratamiento, data = datos)
summary(modelo_simple)


# ---- 5. Tabla consolidada -----------------------------------

# Nota: t.test reporta mean(0) - mean(1). Invertimos signo y
# cotas del IC para que las dos filas hablen del mismo estimando
# (el efecto del tratamiento sobre el apoyo).
resultados <- bind_rows(
  tidy(test_medias, conf.int = TRUE) %>%
    mutate(
      modelo    = "T-test",
      estimate  = -estimate,
      cl_new    = -conf.high,
      ch_new    = -conf.low,
      conf.low  = cl_new,
      conf.high = ch_new
    ) %>%
    select(-cl_new, -ch_new),
  tidy(modelo_simple, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    mutate(modelo = "OLS simple")
) %>%
  select(modelo, estimate, conf.low, conf.high, p.value)

cat("\n=== Resultados experimento en vivo 1INT46 ===\n")
print(kable(resultados, digits = 3))


# ---- 6. Manipulation check ----------------------------------

tasa_check <- datos %>%
  group_by(version) %>%
  summarise(
    n            = n(),
    tasa_correcta = mean(check_ok),
    .groups = "drop"
  )
cat("\nManipulation check por brazo:\n")
print(kable(tasa_check, digits = 3))

# Analisis restringido a quienes pasaron el check
datos_check <- datos %>% filter(check_ok == 1)
if (nrow(datos_check) >= 20) {
  modelo_check <- lm(apoyo ~ tratamiento, data = datos_check)
  cat("\nEfecto restringido a check_ok == 1 (n =",
      nrow(datos_check), "):\n")
  tidy(modelo_check, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    select(estimate, conf.low, conf.high, p.value) %>%
    kable(digits = 3) %>%
    print()
} else {
  cat("\nMuestra restringida al check demasiado chica (< 20).\n")
}


# ---- 7. Visualizacion ---------------------------------------

grafico <- ggplot(datos, aes(x = version, y = apoyo, fill = version)) +
  geom_boxplot(alpha = 0.6, width = 0.5) +
  stat_summary(
    fun = mean, geom = "point",
    shape = 23, size = 3, fill = "white"
  ) +
  scale_fill_manual(values = c("#5A6472", "#1E4266")) +
  labs(
    title    = "Apoyo declarado por version del estimulo",
    subtitle = paste0("Experimento en vivo, curso 1INT46; n = ",
                      nrow(datos)),
    x        = NULL,
    y        = "Apoyo (escala 1-7)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(grafico)

# Guardar el grafico si queres mostrarlo despues:
# ggsave("apoyo-por-version.png", grafico, width = 6, height = 4)


# ---- 8. Reflexion pedagogica --------------------------------

cat("\nPuntos a discutir en clase con los alumnos:\n")
cat("- Signo y magnitud del efecto vs. lo que esperabamos por Rasinski.\n")
cat("- Ancho del intervalo de confianza dada la n real recolectada.\n")
cat("- Tasa del manipulation check por brazo: se procesa parejo?\n")
cat("- Comparacion con la simulacion del PD1 (donde tau = 0.6 es conocido).\n")
