# =============================================================
# Ejercicio - Information provision experiment simulado
# Curso 1INT46 - Bloque II - Semana 3
#
# Simula un experimento estilo Haaland-Roth-Wohlfart (2023):
#   - Prior sobre pobreza monetaria en Peru.
#   - Tratamiento: recibir el dato oficial INEI (27.6 %).
#   - Outcomes: posterior (creencia), policy (apoyo), 3 mecanismos.
# =============================================================


# ---- 0. Paquetes y semilla ------------------------------------

pkgs <- c("dplyr", "tidyr", "tibble", "ggplot2", "broom", "knitr")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(broom)
library(knitr)

set.seed(1946)


# ---- 1. Parametros del diseno ---------------------------------

n              <- 800
valor_oficial  <- 27.6     # INEI 2024 pobreza monetaria (%)
w              <- 0.5      # peso del prior en el posterior de tratados
beta_policy    <- 0.03     # efecto de posterior (pp) sobre apoyo (1-7)
sigma_belief   <- 5
sigma_policy   <- 0.8
prob_check_t   <- 0.80     # tratados que aciertan el manipulation check
prob_check_c   <- 0.10     # control que "adivina" el 27.6 % sin verlo


# ---- 2. Prior heterogeneo -------------------------------------
#
# El prior es la creencia ANTES del tratamiento. Lo modelamos como
# normal alrededor de 40 % (sobreestimacion tipica de la pobreza).

datos <- tibble(
  id        = 1:n,
  edad      = round(rnorm(n, mean = 40, sd = 12)),
  prior_raw = rnorm(n, mean = 40, sd = 20)
) %>%
  mutate(
    edad  = pmax(18, pmin(80, edad)),
    prior = pmax(0, pmin(100, prior_raw))
  )

cat("Resumen del prior:\n")
print(summary(datos$prior))


# ---- 3. Aleatorizacion 50/50 ----------------------------------

datos <- datos %>%
  mutate(
    tratamiento = sample(c(0, 1), n(), replace = TRUE),
    brazo       = if_else(tratamiento == 1, "Info INEI", "Control")
  )

cat("\nDistribucion por brazo:\n")
print(table(datos$brazo))


# ---- 4. Posterior (belief updating estilizado) ----------------
#
# Control:      posterior = prior + ruido
# Tratamiento:  posterior = w * prior + (1 - w) * info + ruido
# Con w = 0.5 el tratado pondera igual su prior y la senal INEI.

datos <- datos %>%
  mutate(
    posterior_raw = if_else(
      tratamiento == 1,
      w * prior + (1 - w) * valor_oficial + rnorm(n(), 0, sigma_belief),
      prior + rnorm(n(), 0, sigma_belief)
    ),
    posterior = pmax(0, pmin(100, posterior_raw))
  )

cat("\nDescriptivos de la creencia por brazo:\n")
datos %>%
  group_by(brazo) %>%
  summarise(
    n            = n(),
    prior_m      = mean(prior),
    posterior_m  = mean(posterior),
    posterior_sd = sd(posterior),
    .groups = "drop"
  ) %>%
  kable(digits = 2) %>% print()


# ---- 5. Outcome principal: apoyo a politica redistributiva ----
#
# policy = 4 + beta_policy * posterior + ruido, en escala 1-7.
# beta_policy = 0.03 => 10 pp mas de creencia mueven apoyo +0.3 pt.

datos <- datos %>%
  mutate(
    policy_raw = 4 + beta_policy * posterior + rnorm(n(), 0, sigma_policy),
    policy     = pmax(1, pmin(7, round(policy_raw)))
  )

cat("\nApoyo promedio por brazo:\n")
datos %>%
  group_by(brazo) %>%
  summarise(n = n(), policy_m = mean(policy), .groups = "drop") %>%
  kable(digits = 3) %>% print()


# ---- 6. Belief updating: primera etapa ------------------------
#
# posterior ~ tratamiento + prior + tratamiento:prior
# - Coef de tratamiento: shift promedio hacia el valor oficial.
# - Coef de la interaccion: mayor actualizacion entre priors altos.

modelo_belief <- lm(posterior ~ tratamiento * prior, data = datos)
cat("\n=== Primera etapa (posterior) ===\n")
tidy(modelo_belief, conf.int = TRUE) %>%
  kable(digits = 3) %>% print()


# ---- 7. ITT sobre policy --------------------------------------

modelo_itt <- lm(policy ~ tratamiento, data = datos)
cat("\n=== ITT sobre policy ===\n")
tidy(modelo_itt, conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3) %>% print()


# ---- 8. IV / 2SLS: efecto de la creencia sobre policy ---------
#
# Usamos tratamiento como IV para posterior. El coeficiente es el
# efecto causal de mover 1 pp la creencia sobre el apoyo, entre
# los compliers (los que actualizan su B por causa de T).
#
# 2SLS "a mano" con dos lm() para no depender del paquete AER:
#   1a etapa: posterior_hat = a + b * tratamiento
#   2a etapa: policy = c + d * posterior_hat
# El punto d es identico al que daria ivreg(); el SE de la
# segunda etapa NO es el correcto porque no ajusta por la
# incertidumbre de la primera. Para clase alcanza.

et1_iv <- lm(posterior ~ tratamiento, data = datos)
datos$posterior_hat <- fitted(et1_iv)
et2_iv <- lm(policy ~ posterior_hat, data = datos)

cat("\n=== IV (2SLS a mano): policy ~ posterior_hat ===\n")
tidy(et2_iv, conf.int = TRUE) %>%
  filter(term == "posterior_hat") %>%
  kable(digits = 4) %>% print()

# Wald equivalente: ITT_Y / primera_etapa
wald_iv <- coef(lm(policy ~ tratamiento, data = datos))["tratamiento"] /
           coef(et1_iv)["tratamiento"]
cat("\nEstimador de Wald (ITT / primera etapa) =", round(wald_iv, 4), "\n")


# ---- 9. Heterogeneidad por distancia al valor oficial ---------
#
# Prediccion clave (Cavallo et al. 2017; Haaland et al. 2023):
# actualizan mas quienes tenian prior mas lejos del valor oficial.

datos <- datos %>%
  mutate(
    distancia = abs(prior - valor_oficial),
    gap       = posterior - prior,
    alta_dist = as.integer(distancia > 15)
  )

modelo_het <- lm(gap ~ tratamiento * alta_dist, data = datos)
cat("\n=== Heterogeneidad: gap ~ tratamiento * alta_dist ===\n")
tidy(modelo_het, conf.int = TRUE) %>%
  kable(digits = 3) %>% print()


# ---- 10. Grafico prior vs posterior ---------------------------

grafico <- ggplot(datos, aes(x = prior, y = posterior, color = brazo)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey40") +
  geom_hline(yintercept = valor_oficial, linetype = "dotted", color = "#8B2E1F") +
  geom_point(alpha = 0.5, size = 1.6) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_color_manual(values = c("Control" = "#5A6472", "Info INEI" = "#1E4266")) +
  labs(
    title    = "Belief updating por brazo",
    subtitle = paste0("Diagonal = sin actualizacion; horizontal roja = valor INEI ",
                      valor_oficial, " %"),
    x        = "Prior (%)",
    y        = "Posterior (%)",
    color    = "Brazo"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(grafico)


# ---- 11. Manipulation check simulado --------------------------
#
# Los tratados aciertan la cifra con probabilidad prob_check_t; el
# control con prob_check_c (baja, casi todos marcan "No recuerdo").
# El check NO entra en las regresiones principales: sirve solo para
# validar que la senal llego a quien debia.

datos <- datos %>%
  mutate(
    check_ok = if_else(
      tratamiento == 1,
      rbinom(n(), 1, prob_check_t),
      rbinom(n(), 1, prob_check_c)
    )
  )

cat("\n=== Manipulation check por brazo ===\n")
datos %>%
  group_by(brazo) %>%
  summarise(
    n            = n(),
    check_ok_pct = 100 * mean(check_ok),
    .groups = "drop"
  ) %>%
  kable(digits = 1) %>% print()


# ---- 12. Robustez: filtrar por check_ok (BAD CONTROL) ---------
#
# Restringir a check_ok == 1 rompe la aleatorizacion. El control
# que "pasa" el check es una submuestra rara (gente que ya sabia
# la cifra), y deja de ser comparable con el tratado. Este bloque
# EXISTE PARA DEMOSTRAR EL ERROR, no para reportarlo como resultado.

datos_r <- filter(datos, check_ok == 1)
cat("\nSubmuestra restringida a check_ok == 1: N =", nrow(datos_r),
    "de", nrow(datos), "\n")
print(table(datos_r$brazo))

cat("\n=== Primera etapa (restringida - NO INTERPRETABLE) ===\n")
lm(posterior ~ tratamiento, data = datos_r) %>%
  tidy(conf.int = TRUE) %>%
  filter(term == "tratamiento") %>%
  kable(digits = 3) %>% print()


# ---- 13. LATE con check_ok como tratamiento endogeno ----------
#
# Ruta correcta para hablar del "efecto entre atendedores": tratamos
# check_ok como D endogena y usamos la asignacion (tratamiento) como
# instrumento. El coeficiente es el efecto de haber procesado la
# senal sobre policy, entre los compliers.
#
# 2SLS a mano con dos lm(): primera etapa predice check_ok con
# tratamiento; segunda etapa regresa policy sobre el check_ok predicho.

et1_late <- lm(check_ok ~ tratamiento, data = datos)
datos$check_hat <- fitted(et1_late)
et2_late <- lm(policy ~ check_hat, data = datos)

cat("\n=== LATE (2SLS a mano): policy ~ check_hat ===\n")
tidy(et2_late, conf.int = TRUE) %>%
  filter(term == "check_hat") %>%
  kable(digits = 3) %>% print()

# Wald manual: LATE = ITT_Y / ITT_D
itt_y <- coef(lm(policy   ~ tratamiento, data = datos))["tratamiento"]
itt_d <- coef(et1_late)["tratamiento"]
cat("\nLATE (Wald manual) =", round(itt_y / itt_d, 4),
    "  |  ITT_Y =", round(itt_y, 4),
    "  ITT_D =", round(itt_d, 4), "\n")


# ---- 14. Outcomes secundarios (mecanismos) --------------------
#
# En papers reales, ademas del outcome principal se miden outcomes
# secundarios para diagnosticar el mecanismo. Aca simulamos 3:
#   - atribucion: circunstancias vs esfuerzo (1-7, mas alto = circ.)
#   - confianza_estado: confianza en gasto publico (1-7)
#   - indignacion: intensidad emocional ante la cifra (1-7)
# El tratamiento mueve atribucion e indignacion, pero no confianza.

datos <- datos %>%
  mutate(
    atribucion_raw       = 4   + 0.02 * posterior + rnorm(n(), 0, 0.9),
    atribucion           = pmax(1, pmin(7, round(atribucion_raw))),
    confianza_estado_raw = 3.5 +                     rnorm(n(), 0, 1.0),
    confianza_estado     = pmax(1, pmin(7, round(confianza_estado_raw))),
    indignacion_raw      = 3   + 0.03 * posterior + rnorm(n(), 0, 1.0),
    indignacion          = pmax(1, pmin(7, round(indignacion_raw)))
  )


# ---- 15. ITT en paralelo + correccion Bonferroni --------------
#
# Cada outcome (principal + secundarios) es su propio modelo ITT
# contra la misma asignacion. Con k tests, ajustamos el p-value
# por Bonferroni (p_adj = min(1, p * k)) para no reportar falsos
# positivos por pescar en muchos tests.

outcomes <- c("policy", "atribucion", "confianza_estado", "indignacion")

tabla_itt <- lapply(outcomes, function(y) {
  form <- as.formula(paste(y, "~ tratamiento"))
  mod  <- lm(form, data = datos)
  tidy(mod, conf.int = TRUE) %>%
    filter(term == "tratamiento") %>%
    mutate(outcome = y) %>%
    select(outcome, estimate, std.error, conf.low, conf.high, p.value)
}) %>% bind_rows()

k <- length(outcomes)
tabla_itt <- tabla_itt %>%
  mutate(
    p_bonferroni = pmin(1, p.value * k),
    signif_005   = p.value      < 0.05,
    signif_bonf  = p_bonferroni < 0.05
  )

cat("\n=== ITT sobre principal + secundarios (k =", k, ") ===\n")
kable(tabla_itt, digits = 3) %>% print()


# ---- 16. Ejercicios sugeridos ---------------------------------
#
# A. Cambiar w a 0.2 (mayor peso a la senal). El shift crece y la
#    primera etapa se hace mas nitida.
# B. Subir sigma_policy a 2 y ver como se pierde poder en el IV.
# C. Incluir edad como covariable en el ITT y verificar que el
#    coeficiente de tratamiento no cambia (aleatorizacion).
# D. Cambiar prob_check_t a 0.4 (bajo compliance): el LATE se
#    infla y su IC crece. Discutir cuando el LATE deja de ser util.
# E. Simular 8 outcomes secundarios en vez de 3. Comparar cuantos
#    resultan "significativos" con y sin Bonferroni.


# ---- Cierre ---------------------------------------------------
cat("\nEjercicio de information provision completado.\n")
