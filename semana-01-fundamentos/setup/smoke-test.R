# =============================================================
# Smoke test + laboratorio de exploración
# Curso 1INT46 - Experimentos de elección en ciencias sociales
# Bloque I, Semana 1
#
# Qué hace: simula elecciones de transporte urbano, estima un
# logit condicional y verifica que R recupera los parámetros.
#
# Cómo usar:
#
#   [A] SOLO VERIFICAR EL SETUP (1 línea):
#       En una celda de Colab R (o RStudio) corre:
#
#         source("https://raw.githubusercontent.com/josemendozas/curso-1int46-experimentos/main/bloque-01-fundamentos/setup/smoke-test.R", echo = TRUE)
#
#       Debe imprimir "Recuperación limpia" al final.
#
#   [B] JUGAR CON PARÁMETROS:
#       Copia este archivo entero, pégalo en una celda de Colab,
#       edita los valores del bloque "PARÁMETROS EDITABLES" y corre.
#       Todo lo que está bajo "MOTOR" no necesita tocarse.
# =============================================================


# =============================================================
# PARÁMETROS EDITABLES  <---- CAMBIA AQUÍ
# =============================================================

# --- Reproducibilidad ---
# set.seed fija la semilla del generador de números aleatorios.
# Con la misma semilla, siempre obtenemos los mismos "aleatorios",
# lo que hace el análisis reproducible: cualquiera puede correr
# este script y ver exactamente los mismos números.
set.seed(1946)              # cambia la semilla y ves si los resultados varían

# --- Tamaño del experimento ---
# Cuántos "respondientes" simulados vamos a generar. Cada uno va
# a "elegir" una alternativa de transporte. Más n = estimaciones
# más precisas pero también más tiempo de cómputo.
n_personas <- 500           # prueba: 50 (poco), 500 (base), 5000 (mucho)

# --- Parámetros "verdaderos" que R debe recuperar ---
# Estos son los coeficientes que asumimos ciertos en el "mundo"
# simulado. Después vamos a estimar los coeficientes desde los
# datos y verificar que R los recupera.
# Signo negativo = "a más de este atributo, menos preferido".
beta_tiempo <- -0.05        # prueba: 0 (no importa), -0.20 (odio el tiempo)
beta_costo  <- -0.10        # prueba: 0 (todo gratis), -0.30 (súper caro pesa)

# --- Alternativas de transporte ---
# Un data.frame es una tabla (como una hoja de Excel). Cada fila
# es una alternativa, cada columna un atributo. Puedes cambiar
# valores, agregar filas nuevas o quitar alternativas.
alternativas_input <- data.frame(
  nombre = c("Metropolitano", "Taxi",  "Auto", "Colectivo"),
  tiempo = c(45,              25,      30,     55       ),  # minutos
  costo  = c(3.5,             18,      12,     2.5      )   # soles
)


# =============================================================
# MOTOR - NO NECESITAS TOCAR NADA DE AQUÍ PARA ABAJO
# =============================================================

# ---- 1. Cargar paquetes ---------------------------------------
# Verificamos que los 4 paquetes que necesitamos estén instalados.
# Si falta alguno, el script para y avisa qué comando correr para
# instalarlos.

paquetes_criticos <- c("dplyr", "tidyr", "survival", "broom")

# sapply aplica una función a cada elemento de un vector y devuelve
# los resultados en otro vector. Acá lo usamos para chequear cada
# paquete: TRUE si está instalado, FALSE si no.
resultado_carga <- sapply(paquetes_criticos, function(p) {
  # requireNamespace intenta cargar el paquete "en silencio" (sin
  # los mensajes típicos de startup). Devuelve TRUE si lo encontró.
  ok <- suppressPackageStartupMessages(
    requireNamespace(p, quietly = TRUE)
  )
  if (!ok) warning(sprintf("Falta el paquete: %s", p))
  ok
})

# Si alguno faltó, paramos el script con un mensaje claro.
if (!all(resultado_carga)) {
  stop("Faltan paquetes. Corre install.packages(c('dplyr','tidyr','survival','broom')).")
}

# Cargamos los paquetes en el entorno de trabajo.
library(dplyr)      # manipulación de data.frames (mutate, filter, group_by, etc.)
library(tidyr)      # reorganización de tablas
library(survival)   # provee clogit() para logit condicional
library(broom)      # tidy() convierte outputs de modelos a data.frames

cat("Paquetes cargados: OK\n")


# ---- 2. Simular datos de elección -----------------------------
# La lógica es:
#   Cada persona i evalúa cada alternativa j y calcula una
#   "utilidad" U_ij = V_ij + eps_ij donde:
#     - V_ij = beta_tiempo * tiempo_j + beta_costo * costo_j
#       (parte sistemática, igual para toda persona i)
#     - eps_ij = shock aleatorio idiosincrático de i por j
#   Elige la alternativa con mayor U.
# Este es exactamente el modelo de utilidad aleatoria (McFadden).

# Cuántas alternativas hay (deriva del data.frame, no hardcoded).
n_alternativas <- nrow(alternativas_input)

# Calculamos V (utilidad sistemática) de cada alternativa.
# %>% es el "pipe": lee "toma X, y luego hazle Y". Aquí:
#   toma alternativas_input, y luego agrégale las columnas
#   alt (número correlativo 1..n) y V (utilidad sistemática).
alternativas <- alternativas_input %>%
  mutate(
    alt = row_number(),
    V   = beta_tiempo * tiempo + beta_costo * costo
  )

# Función que simula UNA persona: recibe su id, genera shocks
# Gumbel, calcula utilidad total, marca cuál eligió.
simular_persona <- function(id) {
  # Truco clásico: si u ~ Uniforme(0,1), entonces -log(-log(u))
  # sigue una distribución Gumbel(0,1) (o "valor extremo tipo I").
  # La distribución Gumbel es LA distribución de errores que hace
  # que el modelo de utilidad aleatoria termine siendo un logit.
  eps <- -log(-log(runif(n_alternativas)))

  alternativas %>%
    mutate(
      persona = id,
      U       = V + eps,               # utilidad total = sistemática + shock
      elegida = as.integer(U == max(U)) # 1 si es la máxima, 0 si no (arg-max)
    )
}

# purrr::map_dfr aplica simular_persona() a cada id del 1 al n_personas
# y JUNTA todos los resultados en un solo data.frame (dfr = data frame row-bind).
# Resultado: tabla con n_personas * n_alternativas filas
# (una fila por combinación persona-alternativa).
datos <- purrr::map_dfr(1:n_personas, simular_persona)

# Chequeos de sanidad: si el tamaño no es el esperado, algo salió mal.
if (nrow(datos) != n_personas * n_alternativas) {
  stop("Error en la simulación: tamaño incorrecto.")
}
# Cada persona debe elegir exactamente una alternativa,
# entonces la suma de "elegida" debe ser igual al número de personas.
if (sum(datos$elegida) != n_personas) {
  stop("Error en la simulación: cada persona debe elegir una alternativa.")
}

cat("Simulación de datos: OK\n")


# ---- 3. Estimar logit condicional ------------------------------
# Ahora hacemos lo inverso: dado que vimos las elecciones,
# ¿podemos recuperar los beta_tiempo y beta_costo verdaderos?
# Usamos clogit() del paquete survival.
#
# La sintaxis de clogit es prestada de análisis de supervivencia
# (por eso está en survival), pero la lógica es:
#   elegida ~ tiempo + costo + strata(persona)
# significa: "modela la probabilidad de 'elegida' en función de
# tiempo y costo, y trata cada persona como un 'estrato' (grupo
# donde exactamente 1 alternativa fue elegida)".
# El strata(persona) es lo que hace que sea "condicional":
# comparamos alternativas dentro de la misma persona, no entre
# personas.

# tryCatch: si clogit lanza un error, lo capturamos y devolvemos NULL
# en lugar de reventar el script con un mensaje críptico.
modelo <- tryCatch(
  clogit(elegida ~ tiempo + costo + strata(persona), data = datos),
  error = function(e) {
    message("Error al estimar: ", conditionMessage(e))
    NULL
  }
)

if (is.null(modelo)) {
  stop("Estimación falló. Revisa la instalación de 'survival'.")
}

# tidy() del paquete broom convierte la salida cruda del modelo
# (que es un objeto complejo) en un data.frame limpio con
# columnas: term (variable), estimate (coeficiente), std.error, etc.
coefs    <- tidy(modelo)

# Extraemos los coeficientes específicos que nos interesan
# usando indexación por nombre.
b_tiempo <- coefs$estimate[coefs$term == "tiempo"]
b_costo  <- coefs$estimate[coefs$term == "costo"]

cat("Estimación de logit condicional: OK\n")


# ---- 4. Resumen final ------------------------------------------
# Calculamos el "share" de mercado observado en la simulación:
# de las personas que eligieron algo, qué porcentaje eligió cada
# alternativa. Útil para ver cómo cambian los shares cuando
# manipulamos parámetros.

shares <- datos %>%
  filter(elegida == 1) %>%                                  # solo filas de elección
  group_by(nombre) %>%                                       # agrupar por alternativa
  summarise(n = n(), .groups = "drop") %>%                   # contar por grupo
  mutate(share_pct = round(100 * n / sum(n), 1)) %>%         # % del total
  arrange(desc(share_pct))                                    # ordenar de mayor a menor

# Imprimimos el reporte final con formato.
cat("\n=======================================\n")
cat("Resultados - Smoke test 1INT46\n")
cat("=======================================\n")
cat(sprintf("n_personas: %d   |   alternativas: %d\n",
            n_personas, n_alternativas))

cat("\nShares elegidos en la simulación:\n")
print(as.data.frame(shares), row.names = FALSE)

cat("\nParámetros verdaderos vs recuperados por el modelo:\n")
# %+.3f imprime número con signo (+/-) y 3 decimales.
cat(sprintf("  tiempo: %+.3f (verdadero: %+.3f) [dif: %.3f]\n",
            b_tiempo, beta_tiempo, abs(b_tiempo - beta_tiempo)))
cat(sprintf("  costo : %+.3f (verdadero: %+.3f) [dif: %.3f]\n",
            b_costo,  beta_costo,  abs(b_costo  - beta_costo)))
cat("=======================================\n")

# Chequeo final: si los coeficientes están cerca de los verdaderos,
# consideramos que el setup funciona bien. Tolerancias empíricas:
# 0.02 para beta_tiempo y 0.03 para beta_costo, calibradas con n=500.
dif_tiempo <- abs(b_tiempo - beta_tiempo)
dif_costo  <- abs(b_costo  - beta_costo)

if (dif_tiempo < 0.02 && dif_costo < 0.03) {
  cat("Recuperación limpia. Tu setup funciona.\n")
} else {
  cat("Los coeficientes recuperados difieren más de lo esperado.\n")
  cat("Posibles causas: n_personas muy chico, beta muy cercano a cero,\n")
  cat("o simplemente ruido de una sola corrida. Prueba subir n_personas.\n")
}
cat("=======================================\n")
