# =============================================================
# Practica Dirigida 2
# Curso 1INT46 - Bloque III - Semana 4
# Analisis de un list experiment simulado
#
# Objetivo: simular un list experiment sobre compra de votos,
# aleatorizar, analizar con la aritmetica basica y con el
# paquete `list` de Blair e Imai.
#
# Como correrlo: abrir en RStudio, ejecutar seccion por seccion.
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

# Paquete `list` (Blair-Imai 2012) opcional: si no esta instalado
# o no puede cargarse (falta arm/TMB/etc.), el script salta las
# secciones de ictreg y usa solo lm base para todo lo demas.
usar_ictreg <- tryCatch({
  suppressPackageStartupMessages(library(list))
  TRUE
}, error = function(e) {
  message("Paquete 'list' no disponible: se omiten las secciones ictreg (",
          conditionMessage(e), ").")
  FALSE
})

set.seed(1946)


# ---- 1. Parámetros del diseño ---------------------------------

# Contexto: list experiment sobre compra de votos en elecciones
# municipales peruanas, replicando el diseño de Gonzalez-Ocantos
# et al 2012 en Nicaragua.

n         <- 1000             # tamaño total
n_items_ns <- 4               # items no sensibles (J)
prev_true <- 0.25             # prevalencia verdadera de compra de votos

# Item sensible: "Recibi dinero o regalo de un candidato a cambio
# de mi voto en las ultimas elecciones."


# ---- 2. Generar la muestra base -------------------------------

datos <- tibble(
  id      = 1:n,
  edad    = round(rnorm(n, 40, 12)),
  educ    = sample(c("Basica", "Secundaria", "Superior"),
                   n, replace = TRUE,
                   prob = c(0.35, 0.40, 0.25)),
  urbano  = rbinom(n, 1, 0.65),
  region  = sample(c("Lima", "Norte", "Sur", "Centro"),
                   n, replace = TRUE,
                   prob = c(0.35, 0.25, 0.22, 0.18))
) %>%
  mutate(edad = pmax(18, pmin(75, edad)))


# ---- 3. Simular respuestas a items no sensibles ---------------

# Cada item no sensible tiene una probabilidad de aplicar entre
# 0.30 y 0.70. Los items son independientes entre si.

prob_ns <- c(0.65, 0.55, 0.40, 0.30)  # frecuencias variadas

for (j in 1:n_items_ns) {
  datos[[paste0("ns_", j)]] <- rbinom(n, 1, prob_ns[j])
}

datos <- datos %>%
  mutate(count_ns = ns_1 + ns_2 + ns_3 + ns_4)


# ---- 4. Simular quien recibe compra de votos ------------------

# Modelo latente: la prevalencia es mas alta entre no urbanos
# y menos educados (heterogeneidad realista).

lp <- with(datos,
  qlogis(prev_true) +
    -0.5 * (educ == "Superior") +
    -0.6 * urbano +
     0.4 * (region == "Sur")
)
datos$compra_voto <- rbinom(n, 1, plogis(lp))


# ---- 5. Aleatorizacion y outcome del list experiment ----------

# Cada respondiente es asignado al azar al brazo control o
# tratamiento. En control se reportan los 4 items no sensibles;
# en tratamiento se agrega el item sensible.

datos <- datos %>%
  mutate(
    tratamiento = sample(c(0, 1), n(), replace = TRUE),
    y_reportado = count_ns + tratamiento * compra_voto
  )


# ---- 6. Aritmetica basica: prevalencia agregada ---------------

medias <- datos %>%
  group_by(tratamiento) %>%
  summarise(
    n = n(),
    media = mean(y_reportado),
    sd = sd(y_reportado),
    .groups = "drop"
  )
kable(medias, digits = 3)

pi_hat <- medias$media[medias$tratamiento == 1] -
           medias$media[medias$tratamiento == 0]
cat(sprintf("\nPrevalencia estimada (aritmetica basica): %.3f\n", pi_hat))
cat(sprintf("Verdadera prevalencia: %.3f\n", mean(datos$compra_voto)))

# t-test sobre la diferencia.
# Nota: t.test compara group0 vs group1, o sea reporta mean0 - mean1.
# Invertimos el signo para reportar en la direccion mean1 - mean0
# (= pi_hat, sentido natural del list experiment).
tt <- t.test(y_reportado ~ tratamiento, data = datos)
ic_tt <- c(-tt$conf.int[2], -tt$conf.int[1])
cat(sprintf("t-test p-value: %.5f\n", tt$p.value))
cat(sprintf("IC 95%% para pi_hat (m1 - m0): [%.3f, %.3f]\n",
            ic_tt[1], ic_tt[2]))


# ---- 7. Analisis con paquete list y covariables ---------------

# ictreg estima el modelo con covariables usando ML.
# Formula: y_reportado ~ covariables ; treat = "tratamiento", J = 4

# ictreg necesita un data.frame plano (no tibble) con solo las columnas
# que va a usar. Preparamos un df limpio con las columnas necesarias.

df_ict <- as.data.frame(datos %>%
  mutate(
    superior = as.integer(educ == "Superior"),
    sur      = as.integer(region == "Sur")
  ) %>%
  select(y_reportado, edad, urbano, superior, sur, tratamiento))

modelo_lista <- NULL
if (usar_ictreg) {
  modelo_lista <- tryCatch(
    ictreg(
      y_reportado ~ edad + urbano + superior + sur,
      data        = df_ict,
      treat       = "tratamiento",
      J           = n_items_ns,
      method      = "ml",
      constrained = TRUE   # mas estable en muestras chicas
    ),
    error = function(e) { message("ictreg ML fallo: ",
                                  conditionMessage(e)); NULL }
  )
}

if (!is.null(modelo_lista)) {
  cat("\n=== Resultado ictreg (paquete list) ===\n")
  print(summary(modelo_lista))
} else {
  cat("\n(ictreg no disponible; se usa lm con interaccion tratamiento x covariables)\n")
}

# Fallback con lm base: modelo lineal con interaccion trat x cov.
# El coeficiente de tratamiento en cada perfil es la prevalencia
# estimada del item sensible para ese perfil (linear list estimator).
modelo_lm_list <- lm(
  y_reportado ~ tratamiento * (edad + urbano + superior + sur),
  data = df_ict
)
cat("\n=== Modelo lm con interaccion tratamiento x covariables ===\n")
print(summary(modelo_lm_list)$coefficients)


# ---- 8. Predicted probabilities por subgrupo ------------------

# Vamos a estimar prevalencia predicha para dos tipos:
# (a) hombre rural, sin superior, Sur
# (b) mujer urbana, con superior, Lima

nuevos <- data.frame(
  edad        = c(35, 35),
  urbano      = c(0, 1),
  superior    = c(0, 1),
  sur         = c(1, 0),
  tratamiento = c(1, 1)
)

# Predecir prevalencia del item sensible por perfil.
# Preferimos ictreg si esta disponible; si no, usamos el fallback
# con lm y contrastes: prev(perfil) = fitted(T=1, perfil) - fitted(T=0, perfil).
z95 <- qnorm(0.975)
if (!is.null(modelo_lista)) {
  predicciones <- predict(modelo_lista, newdata = nuevos, se.fit = TRUE)
  cat("\nPrevalencia predicha por perfil (ictreg):\n")
  resultado <- data.frame(
    urbano   = nuevos$urbano,
    superior = nuevos$superior,
    sur      = nuevos$sur,
    prev     = as.numeric(predicciones$fit),
    se       = as.numeric(predicciones$se.fit),
    ic_inf   = as.numeric(predicciones$fit - z95 * predicciones$se.fit),
    ic_sup   = as.numeric(predicciones$fit + z95 * predicciones$se.fit)
  )
  print(resultado, digits = 3)
} else {
  cat("\nPrevalencia predicha por perfil (lm fallback):\n")
  nuevos_t1 <- transform(nuevos, tratamiento = 1)
  nuevos_t0 <- transform(nuevos, tratamiento = 0)
  pred_t1 <- predict(modelo_lm_list, newdata = nuevos_t1, se.fit = TRUE)
  pred_t0 <- predict(modelo_lm_list, newdata = nuevos_t0, se.fit = TRUE)
  prev <- pred_t1$fit - pred_t0$fit
  se   <- sqrt(pred_t1$se.fit^2 + pred_t0$se.fit^2)
  resultado <- data.frame(
    urbano   = nuevos$urbano,
    superior = nuevos$superior,
    sur      = nuevos$sur,
    prev     = as.numeric(prev),
    se       = as.numeric(se),
    ic_inf   = as.numeric(prev - z95 * se),
    ic_sup   = as.numeric(prev + z95 * se)
  )
  print(resultado, digits = 3)
}


# ---- 9. Ceiling y floor effects -------------------------------

# Ver distribucion de y_reportado en cada brazo
cat("\nDistribucion de y_reportado por brazo:\n")
tabla <- with(datos, table(y_reportado, tratamiento))
print(tabla)

# Proporcion en el maximo (ceiling potencial en el brazo control)
prop_max_ctrl <- mean(datos$y_reportado[datos$tratamiento == 0] == n_items_ns)
cat(sprintf("\nProporcion en el maximo (control): %.3f\n", prop_max_ctrl))

# Proporcion en el minimo (floor potencial)
prop_min_ctrl <- mean(datos$y_reportado[datos$tratamiento == 0] == 0)
cat(sprintf("Proporcion en el minimo (control):  %.3f\n", prop_min_ctrl))

# Un ceiling / floor alto (> 20%) sugiere revisar el diseño


# ---- 10. Visualizacion ----------------------------------------

grafico <- ggplot(datos, aes(x = as.factor(y_reportado),
                              fill = as.factor(tratamiento))) +
  geom_bar(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("#5A6472", "#1E4266"),
                    name = "Brazo",
                    labels = c("Control (4 items)", "Tratamiento (5 items)")) +
  labs(
    title = "Distribucion del outcome por brazo",
    subtitle = paste0("n = ", n, "; prevalencia verdadera = ", prev_true),
    x = "Numero de items reportados",
    y = "Frecuencia"
  ) +
  theme_minimal()

print(grafico)


# ---- 11. Ejercicios sugeridos ---------------------------------

# Ejercicio A: subir prev_true a 0.50 y ver como se ensancha el
#              intervalo de confianza del estimador.

# Ejercicio B: bajar n a 300 y ver como sube la varianza.

# Ejercicio C: forzar ceiling agregando a los items no sensibles
#              prob_ns todos > 0.9 y ver como se sesga la
#              estimacion hacia abajo.

# Ejercicio D: extender el modelo con una interaccion tratamiento
#              x educacion para explorar heterogeneidad.


# ---- Cierre ---------------------------------------------------
cat("\nPD2 completada. El paquete `list` estima la prevalencia con\n")
cat("covariables; la aritmetica basica da solo el promedio.\n")
