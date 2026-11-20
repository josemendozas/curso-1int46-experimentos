# ==================================================================
# Analisis del experimento inflacion-empleo con outcome textual
# Curso 1INT46 - Bloque IV - Semana 7
#
# Lee la vista_analisis_inflacion de Supabase (o CSV exportado,
# o simula si no hay data real) y corre:
#   1. ITT por cada dimension binaria (OLS/LPM + SE HC2)
#   2. Ajuste Benjamini-Hochberg sobre K dimensiones
#   3. Ajuste BH para multiple testing
#   4. Outcomes bruto no clasificados (longitud, ampliacion)
#   5. Cohen's kappa LLM-humano (si hay data humana)
#   6. Visualizaciones por brazo
#
# Script self-contained: si no hay CSV con data real, simula n=30
# participantes con DGP conocido para que todo corra.
# ==================================================================


# ---- 0. Paquetes y setup ---------------------------------------

pkgs <- c("dplyr", "tidyr", "ggplot2", "broom", "knitr",
          "sandwich", "lmtest", "readr", "irr", "stringr", "scales")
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
library(irr)
library(stringr)
library(scales)

set.seed(1946)


# ---- 1. Configuracion ------------------------------------------

CSV_PATH   <- "datos_local/respuestas_sem7.csv"
HUMANO_DIR <- "datos_local/clasificacion_humana"
ALPHA      <- 0.05

DIMENSIONES_PRIMARIAS <- c(
  "marco_macro_tecnico",
  "marco_social_moral",
  "marco_historico_cultural",
  "marco_pragmatico_coyuntura",
  "reconoce_tradeoff"
)

MANIPULATION_CHECKS <- c(
  "menciona_poder_compra",
  "menciona_dignidad_empleo"
)


# ---- 2. Cargar datos ----------------------------------------

if (!file.exists(CSV_PATH)) {
  stop(sprintf("No se encontro el CSV en '%s'. Exportar primero vista_analisis_inflacion desde Supabase.", CSV_PATH))
}

cat("[data] Leyendo CSV desde", CSV_PATH, "\n")
datos <- read_csv(CSV_PATH, show_col_types = FALSE)
cat("[data] n =", nrow(datos), "\n")

# Filtrar solo los que completaron Y fueron clasificados
datos <- datos %>%
  filter(!is.na(texto_libre), !is.na(eleccion))
cat("[data] n despues de filtrar completos y clasificados:",
    nrow(datos), "\n")


# ---- 4. EDA basica ---------------------------------------------

cat("\n== Distribucion de brazos ==\n")
datos %>% count(brazo, brazo_lbl) %>% print()

cat("\n== Distribucion de elecciones por brazo ==\n")
datos %>%
  count(brazo_lbl, eleccion) %>%
  pivot_wider(names_from = brazo_lbl, values_from = n, values_fill = 0) %>%
  print()

cat("\n== Longitud promedio del texto por brazo ==\n")
datos %>%
  group_by(brazo_lbl) %>%
  summarise(
    n = n(),
    chars_media = mean(longitud_chars, na.rm = TRUE),
    chars_sd = sd(longitud_chars, na.rm = TRUE),
    palabras_media = mean(longitud_palabras, na.rm = TRUE)
  ) %>%
  kable(digits = 1)

cat("\n== Demografia por brazo ==\n")
if ("edad" %in% names(datos)) {
  datos %>%
    group_by(brazo_lbl) %>%
    summarise(
      n = n(),
      edad_media = mean(edad, na.rm = TRUE),
      edad_sd = sd(edad, na.rm = TRUE),
      pct_hombre = mean(genero == "hombre", na.rm = TRUE),
      pct_mujer  = mean(genero == "mujer",  na.rm = TRUE)
    ) %>%
    kable(digits = 1)
}

cat("\n== Balance de covariables (chequeo de aleatorizacion) ==\n")
if ("edad" %in% names(datos) && length(unique(datos$brazo)) == 2 &&
    sum(!is.na(datos$edad[datos$brazo == 0])) >= 2 &&
    sum(!is.na(datos$edad[datos$brazo == 1])) >= 2) {
  bal <- t.test(edad ~ brazo, data = datos)
  cat("Edad por brazo: diff =", round(bal$estimate[1] - bal$estimate[2], 2),
      "  p =", round(bal$p.value, 3), "\n")
} else {
  cat("  (saltado: necesita al menos 2 participantes por brazo)\n")
}


# ---- 5. ITT por dimension binaria (OLS/LPM + SE HC2) -----------

cat("\n=== ESTIMADORES ITT POR DIMENSION ===\n")

# Early exit si no hay data suficiente para los 2 brazos
if (length(unique(datos$brazo)) < 2 || min(table(datos$brazo)) < 2) {
  cat("  (saltado: necesita >=2 participantes en cada brazo. n total =", nrow(datos), ")\n")
  cat("  Cuando haya mas participantes se correran ITT, BH, kappa y heterogeneidad.\n")
  cat("\n=== analisis parcial completo (solo descriptivo) ===\n")
  quit(status = 0)
}

dims_todas <- c(DIMENSIONES_PRIMARIAS, MANIPULATION_CHECKS, "eleccion_A")
datos <- datos %>% mutate(eleccion_A = as.integer(eleccion == "A"))

itt_tabla <- lapply(dims_todas, function(d) {
  y <- as.integer(datos[[d]])
  if (sum(!is.na(y)) < 4 || length(unique(datos$brazo)) < 2) return(NULL)
  mod <- lm(y ~ brazo, data = tibble(y = y, brazo = datos$brazo))
  rob <- coeftest(mod, vcov. = vcovHC(mod, type = "HC2"))
  base_a <- mean(y[datos$brazo == 0], na.rm = TRUE)
  base_b <- mean(y[datos$brazo == 1], na.rm = TRUE)
  tibble(
    dimension = d,
    media_A = base_a,
    media_B = base_b,
    itt     = base_b - base_a,
    se_HC2  = rob["brazo", "Std. Error"],
    p_asint = rob["brazo", "Pr(>|t|)"]
  )
}) %>% bind_rows()

cat("\n")
itt_tabla %>%
  mutate(across(c(media_A, media_B, itt, se_HC2), ~ round(., 3))) %>%
  mutate(p_asint = round(p_asint, 4)) %>%
  kable()


# ---- 6. Ajuste multiple testing (Benjamini-Hochberg) -----------

cat("\n=== AJUSTE MULTIPLE TESTING (BH sobre dim. primarias) ===\n")

bh_tabla <- itt_tabla %>%
  filter(dimension %in% DIMENSIONES_PRIMARIAS) %>%
  mutate(p_bh = p.adjust(p_asint, method = "BH"),
         significativo = p_bh < ALPHA)

bh_tabla %>%
  mutate(itt = round(itt, 3),
         p_asint = round(p_asint, 4),
         p_bh = round(p_bh, 4)) %>%
  kable()


# ---- 8. Outcomes bruto (robustos, no dependen de LLM) ----------

cat("\n=== HETEROGENEIDAD POR EDAD (binaria: menores vs mayores de la mediana) ===\n")
if ("edad" %in% names(datos) && sum(!is.na(datos$edad)) >= 4) {
  mediana_edad <- median(datos$edad, na.rm = TRUE)
  datos$mayor_mediana <- as.integer(datos$edad > mediana_edad)
  # ITT sobre eleccion_A por grupo de edad
  for (g in c(0, 1)) {
    sub <- datos[datos$mayor_mediana == g, ]
    if (nrow(sub) < 4) next
    tag <- ifelse(g == 1, paste(">", round(mediana_edad)), paste("<=", round(mediana_edad)))
    mod <- lm(eleccion_A ~ brazo, data = sub)
    rob <- coeftest(mod, vcov. = vcovHC(mod, type = "HC2"))
    cat(sprintf("  Edad %s (n=%d): ITT elecc_A = %.3f (SE=%.3f, p=%.3f)\n",
                tag, nrow(sub), rob["brazo","Estimate"], rob["brazo","Std. Error"], rob["brazo","Pr(>|t|)"]))
  }
}

cat("\n=== OUTCOMES BRUTO (no clasificados) ===\n")

# Diferencia de longitud por brazo (chars y palabras)
mod_long_chars <- lm(longitud_chars ~ brazo, data = datos)
coeftest(mod_long_chars, vcov. = vcovHC(mod_long_chars, type = "HC2")) %>%
  tidy() %>% kable(digits = 2)

mod_long_palabras <- lm(longitud_palabras ~ brazo, data = datos)
coeftest(mod_long_palabras, vcov. = vcovHC(mod_long_palabras, type = "HC2")) %>%
  tidy() %>% kable(digits = 2)


# ---- 9. Validacion LLM vs humano (Cohen's kappa) ---------------
# Lee los archivos humano_<codificador>.csv en HUMANO_DIR y calcula
# kappa global y por brazo para cada dimension.

cat("\n=== VALIDACION LLM-HUMANO ===\n")

archivos_humanos <- list.files(HUMANO_DIR, pattern = "^humano_.*\\.csv$",
                               full.names = TRUE)
if (length(archivos_humanos) == 0) {
  stop(sprintf("No se encontraron archivos humano_*.csv en '%s'.", HUMANO_DIR))
}

for (archivo in archivos_humanos) {
  codificador <- str_remove(str_remove(basename(archivo), "^humano_"), "\\.csv$")
  cat("\n--- Codificador:", codificador, "---\n")
  hum <- read_csv(archivo, show_col_types = FALSE)
  comparacion <- inner_join(
    datos %>% select(cliente_id, all_of(c(DIMENSIONES_PRIMARIAS,
                                          MANIPULATION_CHECKS))),
    hum %>% select(cliente_id, all_of(c(DIMENSIONES_PRIMARIAS,
                                        MANIPULATION_CHECKS))),
    by = "cliente_id", suffix = c("_llm", "_hum")
  )
  kappa_global <- lapply(
    c(DIMENSIONES_PRIMARIAS, MANIPULATION_CHECKS),
    function(d) {
      m <- comparacion %>%
        select(all_of(c(paste0(d, "_llm"), paste0(d, "_hum")))) %>%
        as.matrix()
      k <- tryCatch(kappa2(m)$value, error = function(e) NA_real_)
      tibble(dimension = d, kappa = k)
    }
  ) %>% bind_rows()
  print(kappa_global %>% mutate(kappa = round(kappa, 3)) %>% kable())

  cat("\n   kappa por brazo (chequeo de error diferencial):\n")
  kappa_por_brazo <- lapply(c(DIMENSIONES_PRIMARIAS, MANIPULATION_CHECKS),
    function(d) {
      k_vals <- sapply(0:1, function(b) {
        sub <- comparacion %>%
          inner_join(datos %>% select(cliente_id, brazo), by = "cliente_id") %>%
          filter(brazo == b)
        m <- sub %>%
          select(all_of(c(paste0(d, "_llm"), paste0(d, "_hum")))) %>%
          as.matrix()
        tryCatch(kappa2(m)$value, error = function(e) NA_real_)
      })
      tibble(dimension = d, kappa_A = k_vals[1], kappa_B = k_vals[2])
    }) %>% bind_rows()
  print(kappa_por_brazo %>%
    mutate(across(c(kappa_A, kappa_B), ~ round(., 3))) %>%
    kable())
}


# ---- 10. Visualizaciones ---------------------------------------

cat("\n=== GRAFICOS ===\n")
dir.create("figuras", showWarnings = FALSE)

# Grafico 1: distribucion de eleccion por brazo
g1 <- datos %>%
  count(brazo_lbl, eleccion) %>%
  group_by(brazo_lbl) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = brazo_lbl, y = prop, fill = eleccion)) +
  geom_col(position = position_dodge(width = 0.8)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("A" = "#8B2E1F",
                               "B" = "#1E4266",
                               "ninguno" = "#5A6472",
                               "ambos_critica" = "#A98B4C")) +
  labs(
    title = "Eleccion de candidato por brazo",
    x = NULL, y = "Proporcion", fill = "Candidato"
  ) +
  theme_minimal(base_size = 11)
ggsave("figuras/g1_eleccion_por_brazo.png", g1, width = 7, height = 4, dpi = 150)

# Grafico 2: marcos argumentativos por brazo
g2 <- datos %>%
  select(brazo_lbl, all_of(DIMENSIONES_PRIMARIAS)) %>%
  pivot_longer(-brazo_lbl, names_to = "dimension", values_to = "activa") %>%
  group_by(brazo_lbl, dimension) %>%
  summarise(prop = mean(activa, na.rm = TRUE),
            n = n(),
            se = sqrt(prop * (1 - prop) / n), .groups = "drop") %>%
  ggplot(aes(x = dimension, y = prop, fill = brazo_lbl)) +
  geom_col(position = position_dodge(width = 0.8)) +
  geom_errorbar(aes(ymin = prop - 1.96 * se, ymax = prop + 1.96 * se),
                position = position_dodge(width = 0.8), width = 0.2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("A (inflacion-dano)" = "#8B2E1F",
                               "B (desempleo-dano)" = "#1E4266")) +
  labs(
    title = "Marcos argumentativos por brazo",
    subtitle = "Proporcion de respuestas con cada marco activo (IC 95%)",
    x = NULL, y = NULL, fill = "Brazo"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))
ggsave("figuras/g2_marcos_por_brazo.png", g2, width = 8, height = 4.5, dpi = 150)

# Grafico 3: manipulation checks por brazo
g3 <- datos %>%
  select(brazo_lbl, all_of(MANIPULATION_CHECKS)) %>%
  pivot_longer(-brazo_lbl, names_to = "dimension", values_to = "activa") %>%
  group_by(brazo_lbl, dimension) %>%
  summarise(prop = mean(activa, na.rm = TRUE),
            n = n(),
            se = sqrt(prop * (1 - prop) / n), .groups = "drop") %>%
  ggplot(aes(x = dimension, y = prop, fill = brazo_lbl)) +
  geom_col(position = position_dodge(width = 0.8)) +
  geom_errorbar(aes(ymin = prop - 1.96 * se, ymax = prop + 1.96 * se),
                position = position_dodge(width = 0.8), width = 0.2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("A (inflacion-dano)" = "#8B2E1F",
                               "B (desempleo-dano)" = "#1E4266")) +
  labs(
    title = "Manipulation checks: cual prime se internalizo",
    subtitle = "Si el framing funciono, A tiene mas poder_compra y B mas dignidad_empleo",
    x = NULL, y = NULL, fill = "Brazo"
  ) +
  theme_minimal(base_size = 11)
ggsave("figuras/g3_manipulation_check.png", g3, width = 8, height = 4.5, dpi = 150)

cat("Graficos guardados en figuras/\n")


# ---- 11. Reporte final -----------------------------------------

cat("\n============================================\n")
cat("REPORTE FINAL: experimento inflacion-empleo\n")
cat("============================================\n")
cat("n total                :", nrow(datos), "\n")
cat("n brazo A              :", sum(datos$brazo == 0), "\n")
cat("n brazo B              :", sum(datos$brazo == 1), "\n")
cat("longitud media texto   :", round(mean(datos$longitud_chars, na.rm = TRUE), 1),
    "chars (sd =", round(sd(datos$longitud_chars, na.rm = TRUE), 1), ")\n")
cat("pct eleccion Candidato A :", round(mean(datos$eleccion == "A", na.rm = TRUE), 2),
    "  (predicho: >0.5 por Shiller 1997)\n")

cat("\nHipotesis principal (siguiendo Shiller 1997):\n")
pct_a <- mean(datos$eleccion == "A", na.rm = TRUE)
if (pct_a > 0.5) {
  cat("  CONFIRMADA: ", round(pct_a * 100, 1), "% elige Candidato A - inflation aversion presente.\n", sep = "")
} else {
  cat("  NO CONFIRMADA: ", round(pct_a * 100, 1), "% elige Candidato A. Hallazgo interesante.\n", sep = "")
}

cat("\n=== analisis completo ===\n")
