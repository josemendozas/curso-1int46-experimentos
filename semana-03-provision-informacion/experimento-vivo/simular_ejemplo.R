# =============================================================
# Muestra simulada de ejemplo para probar el analisis.R
# Simula ~60 respuestas (tipico de una clase que reenvia).
# Genera respuestas-simuladas.xlsx en esta carpeta y corre
# los mismos modelos del analisis.R sobre esa muestra.
# =============================================================

set.seed(20260903)

# ---- Librerias ----------------------------------------------

pkgs <- c("dplyr", "tibble", "tidyr", "broom", "ggplot2", "knitr", "AER",
          "writexl", "googlesheets4")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tibble)
library(tidyr)
library(broom)
library(ggplot2)
library(knitr)
library(AER)
library(writexl)
library(googlesheets4)


# ---- Parametros de la simulacion ----------------------------

n              <- 60      # respondientes esperados en clase
valor_oficial  <- 27.6
prior_mu       <- 45      # sobreestimacion tipica
prior_sigma    <- 18
w              <- 0.55    # peso del prior en el posterior tratado
sigma_belief   <- 6
alpha_policy   <- 3.20
beta_policy    <- 0.038
sigma_policy   <- 1.10
prob_check_ok  <- 0.80

# ---- Simular respuestas -------------------------------------

t0 <- as.POSIXct("2026-09-03 18:20:00")

datos <- tibble(
  session_id  = sprintf("s_%d_%06d",
                        as.integer(t0) + seq_len(n) * 45,
                        sample.int(1e6, n)),
  timestamp   = format(t0 + seq_len(n) * 45, "%Y-%m-%d %H:%M:%S"),
  tratamiento = sample(c(0, 1), n, replace = TRUE)
) %>%
  mutate(
    brazo       = if_else(tratamiento == 1, "Info INEI", "Control"),
    prior_raw   = rnorm(n, prior_mu, prior_sigma),
    prior       = pmax(0, pmin(100, round(prior_raw, 0))),
    post_raw    = if_else(
      tratamiento == 1,
      w * prior + (1 - w) * valor_oficial + rnorm(n, 0, sigma_belief),
      prior + rnorm(n, 0, sigma_belief)
    ),
    posterior   = pmax(0, pmin(100, round(post_raw, 0))),
    apoyo_lat   = alpha_policy + beta_policy * posterior + rnorm(n, 0, sigma_policy),
    apoyo       = pmax(1, pmin(7, round(apoyo_lat)))
  ) %>%
  select(-prior_raw, -post_raw, -apoyo_lat)

# Manipulation check
opciones_check <- c("27,6 %", "42 %", "15 %", "No recuerdo")
datos <- datos %>%
  mutate(
    correcto = rbinom(n(), 1, prob_check_ok),
    check = case_when(
      tratamiento == 1 & correcto == 1 ~ "27,6 %",
      tratamiento == 1 & correcto == 0 ~ sample(c("42 %", "15 %", "No recuerdo"),
                                                 n(), replace = TRUE,
                                                 prob = c(0.4, 0.3, 0.3)),
      tratamiento == 0 ~ sample(opciones_check, n(), replace = TRUE,
                                prob = c(0.15, 0.20, 0.15, 0.50))
    ),
    check_ok = as.integer(check == "27,6 %")
  ) %>%
  select(-correcto)

# Ordenar columnas como en el Sheet
datos <- datos %>%
  select(timestamp, session_id, tratamiento, brazo,
         prior, posterior, apoyo, check, check_ok)

# ---- Guardar como Excel -------------------------------------

ruta <- "respuestas-simuladas.xlsx"
write_xlsx(list(semana03 = datos), ruta)
cat("Guardado local:", ruta, "\n")


# ---- Sincronizar con el Sheet online y con /Documents -------

SHEET_ID             <- "TU_SHEET_ID"
SHEET_TAB            <- "semana03"
SERVICE_ACCOUNT_JSON <- "service-account.json"
RUTA_DOCUMENTS       <- "Experimento_1.xlsx"

# Solo si hay una cuenta de servicio propia; si no, se trabaja con el xlsx local
if (file.exists(SERVICE_ACCOUNT_JSON)) {
  gs4_auth(path = SERVICE_ACCOUNT_JSON)
  sheet_write(datos, ss = SHEET_ID, sheet = SHEET_TAB)
  cat("Sheet online sobrescrito: hoja", SHEET_TAB, "\n")
}

file.copy(ruta, RUTA_DOCUMENTS, overwrite = TRUE)
cat("Xlsx copiado a:", RUTA_DOCUMENTS, "\n\n")


# ---- Corre los mismos modelos que analisis.R -----------------

VALOR_OFICIAL <- 27.6

cat("N total de respuestas validas:", nrow(datos), "\n\n")
cat("Distribucion por brazo:\n")
print(table(datos$brazo))


# Descriptivos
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


# Primera etapa
mod_prim <- lm(posterior ~ tratamiento, data = datos)
cat("\n=== Primera etapa: posterior ~ tratamiento ===\n")
tidy(mod_prim, conf.int = TRUE) %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>% print()


# ITT
mod_itt <- lm(apoyo ~ tratamiento, data = datos)
cat("\n=== ITT: apoyo ~ tratamiento ===\n")
tidy(mod_itt, conf.int = TRUE) %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 3) %>% print()


# IV
mod_iv <- ivreg(apoyo ~ posterior | tratamiento, data = datos)
cat("\n=== IV: apoyo ~ posterior | tratamiento ===\n")
tidy(mod_iv, conf.int = TRUE) %>%
  filter(term == "posterior") %>%
  select(term, estimate, std.error, conf.low, conf.high, p.value) %>%
  kable(digits = 4) %>% print()


# Manipulation check
cat("\n=== Manipulation check por brazo ===\n")
datos %>%
  group_by(brazo) %>%
  summarise(
    n            = n(),
    check_ok_pct = 100 * mean(check_ok),
    .groups = "drop"
  ) %>%
  kable(digits = 1) %>% print()


# Grafico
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
    subtitle = paste0("Muestra simulada de ejemplo; n = ", nrow(datos),
                      "; linea roja = INEI ", VALOR_OFICIAL, "%"),
    x = "Creencia (%)", y = "Densidad", fill = NULL, color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))

ggsave("ejemplo-creencias.png",
       grafico, width = 7, height = 3.5, dpi = 300)
cat("\nGrafico guardado: ejemplo-creencias.png\n")
