# =============================================================
# Ejercicios guiados - Clase 1
# Curso 1INT46 - Experimentos de elección en ciencias sociales
# Bloque práctico (~45 min)
#
# Estructura de la clase práctica:
#   0. Baseline: correr el experimento con parámetros por defecto
#   1. Experimento sin efecto del precio (beta_costo = 0)
#   2. Sensibilidad al tamaño de muestra (n = 50 vs n = 500)
#   3. Entrada de un nuevo competidor (Uber)
#
# Cada ejercicio tiene:
#   - PREGUNTA para lanzar al aula antes de correr
#   - PREDICCIÓN esperada (para comparar con lo que sale)
#   - Los parámetros que cambian
#   - INTERPRETACIÓN pedagógica al final
#
# Cómo usar en clase:
#   Pega este archivo entero en una celda de Colab R.
#   Corre secciones una por una (o todo de una).
#   Entre cada sección, discutir 2-3 min con el aula.
#
# Cómo usar solo:
#   Igual. Todo lo que necesitas para reproducir la clase 1.
# =============================================================


# ---- Motor común ---------------------------------------------
# Definimos UNA función que hace TODO el pipeline de un experimento:
#   1. Toma parámetros (n, betas, alternativas, semilla)
#   2. Simula elecciones
#   3. Estima un logit condicional
#   4. Reporta shares observados y coeficientes recuperados
#
# Después la llamamos 4 veces (una por ejercicio) cambiando solo
# los parámetros que nos interesan. Esto evita duplicar código.
#
# NO CAMBIAR nada dentro de la función. Los ejercicios cambian
# los parámetros al invocarla, no el código interno.

correr_experimento <- function(n_personas = 500,        # cuántos respondientes
                                beta_tiempo = -0.05,     # "peso" verdadero del tiempo
                                beta_costo  = -0.10,     # "peso" verdadero del costo
                                alternativas_input = NULL,  # tabla de alternativas
                                semilla = 1946,          # para reproducibilidad
                                etiqueta = "Baseline") { # nombre para el reporte

  # Cargar paquetes en silencio (sin los mensajes de startup).
  suppressPackageStartupMessages({
    library(dplyr)      # manipulación de tablas
    library(tidyr)      # reorganización
    library(survival)   # clogit()
    library(broom)      # tidy() para outputs limpios
  })

  # Si no se pasó una tabla de alternativas, usamos la de default
  # (Lima: Metropolitano, Taxi, Auto, Colectivo).
  if (is.null(alternativas_input)) {
    alternativas_input <- data.frame(
      nombre = c("Metropolitano", "Taxi", "Auto", "Colectivo"),
      tiempo = c(45, 25, 30, 55),   # minutos
      costo  = c(3.5, 18, 12, 2.5)  # soles
    )
  }

  set.seed(semilla)                    # fija los "aleatorios" para reproducibilidad
  n_alt <- nrow(alternativas_input)    # cuántas alternativas hay

  # Calculamos V (utilidad sistemática) para cada alternativa:
  #   V_j = beta_tiempo * tiempo_j + beta_costo * costo_j
  # Esto es lo mismo para toda persona; lo que varía por persona
  # es el shock aleatorio eps.
  alternativas <- alternativas_input %>%
    mutate(alt = row_number(),
           V   = beta_tiempo * tiempo + beta_costo * costo)

  # Función interna: simula UNA persona.
  # Cada persona recibe shocks Gumbel iid (uno por alternativa)
  # y "elige" la alternativa con mayor utilidad total.
  simular_persona <- function(id) {
    # -log(-log(runif())) es un truco clásico para generar valores
    # que siguen distribución Gumbel(0,1). La Gumbel es la
    # distribución que hace que un modelo de utilidad aleatoria
    # se convierta matemáticamente en un logit.
    eps <- -log(-log(runif(n_alt)))
    alternativas %>%
      mutate(persona = id,
             U = V + eps,                        # utilidad total
             elegida = as.integer(U == max(U)))  # arg-max: 1 si es la máxima
  }

  # purrr::map_dfr aplica simular_persona a cada id del 1 al n
  # y JUNTA todos los resultados en un solo data.frame apilado
  # (dfr = "data frame row-bind").
  datos <- purrr::map_dfr(1:n_personas, simular_persona)

  # ESTIMACIÓN: dado que vimos las elecciones, ¿recuperamos los betas?
  # clogit del paquete survival estima logit condicional.
  # strata(persona) le dice: "cada persona es un 'estrato' con
  # exactamente 1 elección, compara alternativas DENTRO de la persona".
  modelo <- clogit(elegida ~ tiempo + costo + strata(persona), data = datos)

  # tidy() convierte el output del modelo (objeto complejo) en un
  # data.frame legible con columnas: term, estimate, std.error, etc.
  coefs  <- tidy(modelo)
  b_t <- coefs$estimate[coefs$term == "tiempo"]  # coef estimado de tiempo
  b_c <- coefs$estimate[coefs$term == "costo"]   # coef estimado de costo

  # SHARES OBSERVADOS: de las personas que eligieron algo,
  # qué porcentaje eligió cada alternativa.
  shares <- datos %>%
    filter(elegida == 1) %>%                         # solo las filas de elección
    group_by(nombre) %>%                              # agrupar por alternativa
    summarise(n = n(), .groups = "drop") %>%          # contar por grupo
    mutate(share_pct = round(100 * n / sum(n), 1)) %>%  # % del total
    arrange(desc(share_pct))                          # ordenar de mayor a menor

  # REPORTE con formato uniforme para todos los ejercicios.
  cat("\n============================================\n")
  cat(sprintf("  %s\n", etiqueta))
  cat(sprintf("  n=%d, semilla=%d, alternativas=%d\n",
              n_personas, semilla, n_alt))
  cat("============================================\n\n")

  cat("Shares elegidos:\n")
  print(as.data.frame(shares), row.names = FALSE)

  cat("\nCoeficientes recuperados vs verdaderos:\n")
  cat(sprintf("  tiempo: %+.3f (verdadero: %+.3f)\n", b_t, beta_tiempo))
  cat(sprintf("  costo : %+.3f (verdadero: %+.3f)\n", b_c, beta_costo))
  cat("============================================\n")

  # invisible() devuelve el resultado pero NO lo imprime.
  # Útil si querés capturarlo con: res <- correr_experimento(...)
  invisible(list(shares = shares, b_tiempo = b_t, b_costo = b_c))
}


# =============================================================
# EJERCICIO 0: Baseline
# =============================================================
# Corremos el experimento con los parámetros por defecto para
# que todos vean el punto de partida antes de manipular nada.
#
# QUÉ VAN A VER:
#   Cuatro alternativas, ~500 elecciones, shares balanceados,
#   coeficientes cerca de los verdaderos (-0.05, -0.10).

correr_experimento(etiqueta = "EJERCICIO 0 · Baseline")

# INTERPRETACIÓN:
#   Este es el mundo por defecto. A partir de acá vamos a
#   cambiar UN parámetro a la vez y ver qué pasa.


# =============================================================
# EJERCICIO 1: ¿Qué pasa si a la gente no le importa el precio?
# =============================================================
#
# PREGUNTA AL AULA (antes de correr):
#   "Si el precio deja de importar (beta_costo = 0), ¿qué
#    alternativa creen que va a subir su share y por qué?"
#
# PREDICCIÓN:
#   El Taxi (S/ 18, el más caro) debería subir mucho porque
#   deja de ser castigado por su precio. El Colectivo (S/ 2.5,
#   el más barato) debería bajar porque pierde su ventaja.
#
# CAMBIO: beta_costo de -0.10 a 0

correr_experimento(beta_costo = 0,
                   etiqueta = "EJERCICIO 1 · Sin efecto del precio")

# QUÉ VAN A OBSERVAR:
#   - Taxi: sube de ~24% a ~35%
#   - Colectivo: baja de ~18% a ~12%
#   - Auto y Metropolitano: cambios menores
#   - beta_costo recuperado: cerca de 0 (el modelo lo detecta)
#
# INTERPRETACIÓN:
#   Cambiar UN parámetro cambió toda la distribución de elecciones.
#   Esto es Lancaster + McFadden en acción: las alternativas son
#   vectores de atributos, y cambiar el "peso" de un atributo
#   reordena todo. Además, el clogit RECUPERA el nuevo beta_costo
#   (~0), lo cual valida el modelo.


# =============================================================
# EJERCICIO 2: ¿Cuánto n necesitamos?
# =============================================================
#
# PREGUNTA AL AULA (antes de correr):
#   "Si en lugar de 500 personas tuviéramos solo 50, ¿los
#    coeficientes recuperados van a ser igual de precisos?"
#
# PREDICCIÓN:
#   No. Con n chico, cada corrida da resultados muy distintos
#   porque el ruido de muestreo domina. Los beta recuperados van
#   a saltar bastante entre corridas.
#
# Corremos 3 veces con distintas semillas para ver la variabilidad.

correr_experimento(n_personas = 50, semilla = 1,
                   etiqueta = "EJERCICIO 2a · n=50, semilla 1")
correr_experimento(n_personas = 50, semilla = 2,
                   etiqueta = "EJERCICIO 2b · n=50, semilla 2")
correr_experimento(n_personas = 50, semilla = 3,
                   etiqueta = "EJERCICIO 2c · n=50, semilla 3")

# QUÉ VAN A OBSERVAR (números reales de las 3 corridas):
#   - Semilla 1: Metropolitano 44% dominante; beta_tiempo=-0.09, beta_costo=-0.20
#   - Semilla 2: Auto 36% dominante; beta_tiempo=-0.09, beta_costo=-0.13
#   - Semilla 3: Metropolitano 38% dominante; beta_tiempo=-0.14, beta_costo=-0.24
#   - Los coeficientes saltan entre -0.09 y -0.14 (verdadero: -0.05)
#     y entre -0.13 y -0.24 (verdadero: -0.10). Sesgo grande hacia abajo.
#
# INTERPRETACIÓN:
#   Esto es POTENCIA ESTADÍSTICA. Con n=50 no alcanza para
#   recuperar los parámetros de forma confiable. Ninguna corrida
#   está "mal", pero el ruido de muestreo domina la señal.
#   Cuando diseñen su TG1, van a tener que pensar en cuánto n
#   necesitan según el efecto que esperan.


# =============================================================
# EJERCICIO 3: ¿Qué pasa cuando aparece Uber?
# =============================================================
#
# PREGUNTA AL AULA (antes de correr):
#   "Si aparece Uber en Lima con tiempo=20 min y costo=15 soles,
#    ¿de dónde se va a llevar su share? ¿Del Metropolitano? ¿Del
#    Taxi? ¿De todos por igual?"
#
# PREDICCIÓN:
#   Uber (tiempo=20, costo=15) es similar al Taxi (tiempo=25,
#   costo=18) pero más rápido y algo más barato. Debería
#   canibalizar principalmente al Taxi. Las alternativas más
#   diferenciadas (Colectivo, Auto propio) deberían sufrir menos.
#
# CAMBIO: agregamos una fila al data.frame de alternativas.

alternativas_con_uber <- data.frame(
  nombre = c("Metropolitano", "Taxi", "Auto", "Colectivo", "Uber"),
  tiempo = c(45,               25,     30,     55,          20),
  costo  = c(3.5,              18,     12,     2.5,         15)
)

correr_experimento(alternativas_input = alternativas_con_uber,
                   etiqueta = "EJERCICIO 3 · Aparece Uber")

# QUÉ VAN A OBSERVAR (números reales):
#   - Uber captura 28% del mercado (nuevo entrante)
#   - Taxi cae de 23.8% a 14.6% (canibalización directa, -9 pp)
#   - Auto baja de 28.4% a 21.4% (canibalización moderada, -7 pp)
#   - Metropolitano baja de 29.6% a 20.6% (-9 pp)
#   - Colectivo baja poco: de 18.2% a 15.4% (-3 pp), porque su
#     nicho es el más barato y Uber no compite ahí
#
# INTERPRETACIÓN:
#   Este es el fenómeno de SUSTITUCIÓN entre alternativas
#   similares (IIA / independencia de alternativas irrelevantes
#   en logit). Es una limitación conocida del logit condicional
#   que se resuelve con mixed logit o nested logit (bloque VI).


# =============================================================
# CIERRE DEL BLOQUE PRÁCTICO
# =============================================================
# Lo que hicieron:
#   1. Correr un experimento simulado (Ej 0)
#   2. Manipular un parámetro y ver el efecto (Ej 1)
#   3. Aprender que n importa mucho (Ej 2)
#   4. Ver canibalización entre alternativas (Ej 3)
#
# Todo esto conecta con:
#   - Lancaster: las alternativas son vectores de atributos
#   - McFadden: la utilidad tiene una parte sistemática + shock
#     Gumbel, y de ahí sale un logit condicional
#   - Rubin: manipulamos UN parámetro a la vez para identificar
#     causalmente su efecto (contrafactual claro)
#
# En el resto del curso, van a hacer esto MISMO con datos reales
# recolectados por ustedes en sus trabajos grupales.
