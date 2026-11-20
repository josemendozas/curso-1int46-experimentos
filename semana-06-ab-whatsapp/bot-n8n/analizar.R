# =============================================================
# Curso 1INT46 - Bloque IV - Semana 6
# Bot Karlan por WhatsApp - Analisis en R (autonomo, local)
#
# Este script lee un CSV local con los datos de la vista_analisis.
# Si el CSV no existe, genera automaticamente 500 participantes
# simulados con DGP tipo Karlan para que el script SIEMPRE corra.
#
# Outcomes (fieles a Karlan et al. 2016):
#   - deposito_real (binario: cumplio meta o no)
#   - monto_ahorrado (numerico, soles auto-reportados)
#   - ratio_logro = monto_ahorrado / meta_ahorro
#
# Para usar con datos reales del piloto:
#   Correr antes 'bajar_de_supabase.R' que reemplaza el CSV local
#   con el snapshot actual de Supabase.
# =============================================================


# ---- 0. Paquetes -------------------------------------------

pkgs <- c("dplyr", "tidyr", "broom", "knitr", "ggplot2")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(
  missing, repos = "https://cran.r-project.org"
)

library(dplyr)
library(tidyr)
library(broom)
library(knitr)
library(ggplot2)

set.seed(1946)


# ---- 1. Localizar (o generar) el CSV -----------------------

CSV_PATH <- "datos_local/vista_analisis.csv"
dir.create("datos_local", showWarnings = FALSE)

if (!file.exists(CSV_PATH)) {
  cat("CSV no encontrado. Generando 500 participantes simulados...\n")

  # DGP calibrado a Karlan et al. (2016):
  #  - meta declarada ~ lognormal alrededor de S/. 500
  #  - control: ratio base ~ 0.75 (ahorra 75% de la meta en promedio)
  #  - tratamiento: efecto verdadero +8 pp en ratio
  #  - heterogeneidad chica por experiencia bancaria
  N <- 500

  sim <- tibble(
    cliente_id = sprintf("SIM%04d", seq_len(N)),
    telefono = sprintf("+51900000%03d", seq_len(N)),
    brazo = sample(c(0, 1), N, replace = TRUE),
    ciudad = sample(
      c("Lima", "Piura", "Trujillo", "Arequipa"),
      N, replace = TRUE, prob = c(0.55, 0.15, 0.15, 0.15)
    ),
    experiencia_bancaria = sample(
      c("nueva", "media", "alta"),
      N, replace = TRUE, prob = c(0.35, 0.45, 0.20)
    ),
    meta_ahorro = round(rlnorm(N, log(500), 0.4))
  ) %>%
    mutate(
      brazo_lbl = ifelse(brazo == 0, "A (control)", "B (tratamiento)"),
      ratio_real = pmax(0, 0.75 +
                          0.08 * brazo +
                          0.05 * (experiencia_bancaria == "nueva") +
                          rnorm(N, 0, 0.20)),
      monto_ahorrado = round(meta_ahorro * ratio_real),
      deposito_real = as.integer(monto_ahorrado >= meta_ahorro),
      nodo = "completo_final",
      completo = 1L,
      fecha_ultimo = as.character(Sys.time()),
      fecha_cierre = NA_character_
    ) %>%
    select(-ratio_real)

  write.csv(sim, CSV_PATH, row.names = FALSE)
  cat(sprintf("Simulados %d participantes -> %s\n", nrow(sim), CSV_PATH))
}


# ---- 2. Cargar y preparar ----------------------------------

datos <- read.csv(CSV_PATH) %>%
  as_tibble() %>%
  mutate(
    ratio_logro = ifelse(!is.na(monto_ahorrado) & !is.na(meta_ahorro) &
                           meta_ahorro > 0,
                         monto_ahorrado / meta_ahorro, NA_real_),
    delta_soles = monto_ahorrado - meta_ahorro
  )

cat("\n== Muestra cargada ==\n")
cat("Fuente         :", CSV_PATH, "\n")
cat("N total        :", nrow(datos), "\n")
cat("Brazo A (control)   :", sum(datos$brazo == 0, na.rm = TRUE), "\n")
cat("Brazo B (tratamiento):", sum(datos$brazo == 1, na.rm = TRUE), "\n")


# ---- 3. Balance por brazo ----------------------------------

cat("\n== Balance de covariables por brazo ==\n")
balance <- datos %>%
  filter(!is.na(brazo)) %>%
  group_by(brazo, brazo_lbl) %>%
  summarise(
    n = n(),
    meta_media = mean(meta_ahorro, na.rm = TRUE),
    pct_lima = mean(ciudad == "Lima", na.rm = TRUE),
    pct_nueva = mean(experiencia_bancaria == "nueva", na.rm = TRUE),
    .groups = "drop"
  )
print(kable(balance, digits = 3))


# ---- 4. ITT sobre deposito_real (binario) ------------------

cat("\n== ITT sobre deposito_real (cumplio meta 0/1) ==\n")

dt <- datos %>% filter(!is.na(deposito_real), !is.na(brazo))
cat("N con outcome medido:", nrow(dt), "de", nrow(datos), "\n\n")

if (nrow(dt) > 0) {
  tasa <- dt %>%
    group_by(brazo, brazo_lbl) %>%
    summarise(n = n(), tasa = mean(deposito_real), .groups = "drop")
  print(kable(tasa, digits = 4))

  if (all(c(0, 1) %in% dt$brazo) && nrow(dt) >= 2) {
    cat("\nITT (LPM) simple:\n")
    itt <- lm(deposito_real ~ brazo, data = dt)
    tidy(itt, conf.int = TRUE) %>%
      filter(term == "brazo") %>%
      kable(digits = 4) %>% print()

    cat("\nITT con covariables (ciudad + exp bancaria + log(meta)):\n")
    itt2 <- lm(deposito_real ~ brazo + factor(ciudad) +
                 factor(experiencia_bancaria) + log(meta_ahorro),
               data = dt)
    tidy(itt2, conf.int = TRUE) %>%
      filter(term == "brazo") %>%
      kable(digits = 4) %>% print()
  }
}


# ---- 5. ITT sobre monto_ahorrado (numerico) ----------------

cat("\n== ITT sobre monto_ahorrado (soles) ==\n")

dm <- datos %>% filter(!is.na(monto_ahorrado), !is.na(brazo))
cat("N con monto medido:", nrow(dm), "\n\n")

if (nrow(dm) > 0) {
  m <- dm %>% group_by(brazo, brazo_lbl) %>%
    summarise(n = n(),
              media = mean(monto_ahorrado),
              mediana = median(monto_ahorrado),
              sd = sd(monto_ahorrado),
              .groups = "drop")
  print(kable(m, digits = 1))

  if (all(c(0, 1) %in% dm$brazo) && nrow(dm) >= 2) {
    cat("\nITT sobre monto ahorrado:\n")
    itt <- lm(monto_ahorrado ~ brazo, data = dm)
    tidy(itt, conf.int = TRUE) %>%
      filter(term == "brazo") %>%
      kable(digits = 2) %>% print()
  }
}


# ---- 6. ITT sobre ratio_logro (normalizado) ----------------

cat("\n== ITT sobre ratio_logro (monto / meta) ==\n")

dr <- datos %>% filter(!is.na(ratio_logro), !is.na(brazo))
cat("N con ratio calculable:", nrow(dr), "\n\n")

if (nrow(dr) > 0) {
  r <- dr %>% group_by(brazo, brazo_lbl) %>%
    summarise(n = n(),
              ratio_medio = mean(ratio_logro),
              ratio_mediano = median(ratio_logro),
              .groups = "drop")
  print(kable(r, digits = 3))

  if (all(c(0, 1) %in% dr$brazo) && nrow(dr) >= 2) {
    cat("\nITT sobre ratio:\n")
    itt <- lm(ratio_logro ~ brazo, data = dr)
    tidy(itt, conf.int = TRUE) %>%
      filter(term == "brazo") %>%
      kable(digits = 4) %>% print()
  }
}


# ---- 7. Grafico ---------------------------------------------

if (nrow(dm) >= 4 && all(c(0, 1) %in% dm$brazo)) {
  g <- dm %>%
    ggplot(aes(x = brazo_lbl, y = monto_ahorrado, fill = brazo_lbl)) +
    geom_boxplot(alpha = 0.6, outlier.alpha = 0.4) +
    scale_fill_manual(values = c("#5A6472", "#1E4266")) +
    labs(
      title = "Karlan por WhatsApp: monto ahorrado por brazo",
      subtitle = sprintf("N = %d (fuente: %s)", nrow(dm), CSV_PATH),
      x = NULL, y = "S/. ahorrado"
    ) +
    theme_minimal() +
    theme(legend.position = "none")

  ggsave("datos_local/resultados.png", g,
         width = 8, height = 5, dpi = 150)
  cat("\nGrafico guardado en datos_local/resultados.png\n")
}


# ---- 8. Guardar snapshot completo -------------------------

write.csv(datos, "datos_local/resultados.csv", row.names = FALSE)
cat("Snapshot guardado en datos_local/resultados.csv\n")

cat("\n=== Analisis completo ===\n")
