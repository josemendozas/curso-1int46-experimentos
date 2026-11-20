# =============================================================
# Práctica Dirigida 5 - Curso 1INT46 - Bloque VI - Semanas 12 y 13
# Conjoint de elección (CBC) con datos simulados
#
# ¿Qué valoran los egresados al elegir entre dos ofertas de trabajo?
# Base: pd5-datos-simulados.xlsx (en esta misma carpeta).
# 300 personas, 8 tareas, 2 ofertas por tarea, 5 atributos.
# Como los datos son simulados, conocemos las valoraciones
# verdaderas y podemos ver si el modelo las recupera.
#
# Pasos:
#   1. Datos
#   2. Limpieza C1-C4                    base -> base_limpia
#   3. Descriptivo: % de veces elegido por nivel
#   4. Logit condicional
#   5. Importancia de cada atributo
#   6. Valor en soles (WTP) con IC
#   7. AMCE por regresión lineal
#   8. Comparación con la verdad
# =============================================================

pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "survival", "sandwich")
faltan <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan, repos = "https://cran.r-project.org")

library(readxl)     # read_excel()
library(dplyr)
library(tidyr)
library(ggplot2)
library(survival)    # clogit()
library(sandwich)    # vcovCL(): errores estándar por persona


# ---- 1. Datos ------------------------------------------------

base <- read_excel("pd5-datos-simulados.xlsx")
T_tareas <- 8
head(base)    # una fila por oferta (2 por tarea), mismo formato que la app

# Atributos y niveles. El primer nivel de cada uno es la referencia.
niveles <- list(
  sueldo       = c(2500, 3000, 3500, 4000),          # soles al mes
  contrato     = c("Honorarios", "Planilla"),
  modalidad    = c("Presencial", "Híbrido", "Remoto"),
  sector       = c("Estado", "Privado", "ONG"),
  capacitacion = c("No", "Sí")
)

# Columnas del modelo: una por valoración
codificar <- function(d) {
  d %>% mutate(sueldo_mil = sueldo / 1000,
               planilla = as.integer(contrato == "Planilla"),
               hibrido  = as.integer(modalidad == "Híbrido"),
               remoto   = as.integer(modalidad == "Remoto"),
               privado  = as.integer(sector == "Privado"),
               ong      = as.integer(sector == "ONG"),
               capacitacion_si = as.integer(capacitacion == "Sí"))
}
X_cols <- c("sueldo_mil", "planilla", "hibrido", "remoto", "privado", "ong", "capacitacion_si")

# Valoraciones verdaderas con las que se simuló la base (en un estudio
# real no se conocen). Sueldo: por cada 1000 soles; las demás, frente
# al nivel de referencia.
beta_verdadero <- c(sueldo_mil = 0.90, planilla = 0.80, hibrido = 0.50,
                    remoto = 0.30, privado = 0.20, ong = -0.20,
                    capacitacion = 0.40)


# ---- 2. Limpieza C1-C4 ---------------------------------------

# C1. Duplicados: se borra la fila repetida (la persona se queda)
base <- base %>% distinct(session_id, tarea, alternativa, .keep_all = TRUE)

# C2. Incompletos: menos de 8 tareas
c2 <- base %>% group_by(session_id) %>% summarise(t = n_distinct(tarea)) %>%
  filter(t < T_tareas) %>% pull(session_id)

# C3. Velocidad: mediana de tiempo por tarea menor a 3 segundos
c3 <- base %>% distinct(session_id, tarea, tiempo_tarea_seg) %>% group_by(session_id) %>%
  summarise(t = median(tiempo_tarea_seg)) %>% filter(t < 3) %>% pull(session_id)

# C4. Posición: eligió la misma oferta (A o B) en todas las tareas
c4 <- base %>% filter(elegida == 1) %>% group_by(session_id) %>%
  summarise(fijo = n_distinct(alternativa) == 1 & n() == T_tareas) %>%
  filter(fijo) %>% pull(session_id)

cat(sprintf("Excluidos: C2 = %d, C3 = %d, C4 = %d\n", length(c2), length(c3), length(c4)))
base_limpia <- base %>% filter(!session_id %in% c(c2, c3, c4)) %>%
  mutate(tarea_id = paste(session_id, tarea, sep = "_")) %>% codificar()
cat(sprintf("Personas tras C1-C4: %d\n", n_distinct(base_limpia$session_id)))


# ---- 3. Descriptivo: % de veces elegido por nivel --------------

# Solo descriptivo: sin modelo ni intervalos. Para leerlo: con 2 ofertas
# por tarea, el promedio es 50%
media_marginal <- base_limpia %>%
  pivot_longer(c(sueldo, contrato, modalidad, sector, capacitacion),
               names_to = "atributo", values_to = "nivel",
               values_transform = as.character) %>%
  group_by(atributo, nivel) %>% summarise(pct_elegida = 100 * mean(elegida), .groups = "drop")
print(media_marginal, n = Inf)


# ---- 4. Logit condicional ------------------------------------

# Cada tarea es un grupo (strata): se compara solo dentro de la tarea
fit <- clogit(elegida ~ sueldo_mil + planilla + hibrido + remoto + privado + ong +
                capacitacion_si + strata(tarea_id), data = base_limpia)
summary(fit)

b <- coef(fit); V <- vcov(fit)
res <- data.frame(termino = names(b), beta = b,
                  li = b - 1.96 * sqrt(diag(V)), ls = b + 1.96 * sqrt(diag(V)))
print(res %>% mutate(across(where(is.numeric), ~ round(.x, 2))), row.names = FALSE)

# Probabilidad de elegir A en una tarea de ejemplo
p_eleccion <- function(xA, xB) { vA <- sum(b * xA); vB <- sum(b * xB); exp(vA) / (exp(vA) + exp(vB)) }
# Orden de los valores, igual que X_cols: sueldo_mil, planilla, hibrido,
# remoto, privado, ong, capacitacion_si
# A: 3000, planilla, presencial, Estado, sin capacitación
# B: 3500, honorarios, remoto, Privado, con capacitación
round(p_eleccion(c(3.0, 1, 0, 0, 0, 0, 0), c(3.5, 0, 0, 1, 1, 0, 1)), 2)


# ---- 5. Importancia de cada atributo -------------------------

# Rango = diferencia entre el mejor y el peor nivel; importancia = % del total
bb <- unname(b)
rango <- c(sueldo       = abs(bb[1]) * (4 - 2.5),        # de 2500 a 4000
           contrato     = abs(bb[2]),
           modalidad    = diff(range(c(0, bb[3], bb[4]))),
           sector       = diff(range(c(0, bb[5], bb[6]))),
           capacitacion = abs(bb[7]))
round(100 * rango / sum(rango), 1)


# ---- 6. Valor en soles (WTP) con IC --------------------------

# Valor de a = beta_a / beta_sueldo (x 1000 porque el sueldo va en miles).
# Error estándar por el método delta.
wtp <- function(a) {
  r  <- b[a] / b["sueldo_mil"]
  g  <- c(1 / b["sueldo_mil"], -b[a] / b["sueldo_mil"]^2)           # derivadas
  se <- sqrt(t(g) %*% V[c(a, "sueldo_mil"), c(a, "sueldo_mil")] %*% g)
  data.frame(termino = a, soles = 1000 * r, li = 1000 * (r - 1.96 * se),
             ls = 1000 * (r + 1.96 * se))
}
tabla_wtp <- do.call(rbind, lapply(X_cols[-1], wtp))
print(tabla_wtp %>% mutate(across(where(is.numeric), ~ round(.x))), row.names = FALSE)


# ---- 7. AMCE por regresión lineal -------------------------------

# elegida (0/1) sobre los niveles de cada atributo; errores estándar
# agrupados por persona (cada persona responde 8 tareas)
amce_datos <- base_limpia %>% mutate(sueldo = factor(sueldo),
                                     across(c(contrato, modalidad, sector, capacitacion),
                                            ~ factor(.x, levels = niveles[[cur_column()]])))
fit_amce <- lm(elegida ~ sueldo + contrato + modalidad + sector + capacitacion, data = amce_datos)
se_cl <- sqrt(diag(vcovCL(fit_amce, cluster = ~ session_id)))
amce <- data.frame(termino = names(coef(fit_amce)), amce = 100 * coef(fit_amce),
                   li = 100 * (coef(fit_amce) - 1.96 * se_cl),
                   ls = 100 * (coef(fit_amce) + 1.96 * se_cl))[-1, ]     # sin constante
print(amce %>% mutate(across(where(is.numeric), ~ round(.x, 1))), row.names = FALSE)

# Gráfico (es la figura de las slides, sección AMCE)
etiquetas <- c(sueldo3000 = "Sueldo 3000 (vs 2500)", sueldo3500 = "Sueldo 3500 (vs 2500)",
               sueldo4000 = "Sueldo 4000 (vs 2500)", contratoPlanilla = "Planilla (vs honorarios)",
               "modalidadHíbrido" = "Híbrido (vs presencial)", modalidadRemoto = "Remoto (vs presencial)",
               sectorPrivado = "Privado (vs Estado)", sectorONG = "ONG (vs Estado)",
               "capacitacionSí" = "Con capacitación (vs sin)")
amce$nivel <- factor(etiquetas[amce$termino], levels = rev(etiquetas))
g_amce <- ggplot(amce, aes(amce, nivel)) +
  geom_errorbar(aes(xmin = li, xmax = ls), width = 0.2, orientation = "y") +
  geom_point(size = 3, color = "#1E4266") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Puntos porcentuales frente al nivel de referencia", y = NULL) +
  theme_minimal()
print(g_amce)
ggsave("amce-pd5.pdf", g_amce, width = 7, height = 4.5)


# ---- 8. Comparación con la verdad ---------------------------

# Los beta estimados no son iguales a los verdaderos: las preferencias
# propias no modeladas los achican a todos en la misma proporción y,
# además, hay azar de la muestra. Los verdaderos caen dentro de los IC
data.frame(termino = X_cols, verdadero = beta_verdadero, estimado = b,
           soles_verdadero = 1000 * beta_verdadero / beta_verdadero["sueldo_mil"],
           soles_estimado  = 1000 * b / b["sueldo_mil"]) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
