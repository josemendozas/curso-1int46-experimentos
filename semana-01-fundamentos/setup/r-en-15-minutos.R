# =============================================================
# R en 15 minutos para no programadores
# Curso 1INT46 - Experimentos de elección en ciencias sociales
# Bloque I, Semana 1
#
# Este archivo es tu primer contacto con R. Está pensado para que
# lo corras línea por línea (o sección por sección) y entiendas
# qué hace cada cosa. Al final vas a poder leer y modificar el
# resto de scripts del curso sin miedo.
#
# Cómo usarlo:
#   [A] En Colab R: pega este archivo entero en una celda y correlo.
#       Vas a ver el output de cada sección.
#   [B] En RStudio o Posit Cloud: ábrelo, pon el cursor en la primera
#       línea y ve corriendo con Ctrl+Enter (o Cmd+Enter en Mac).
#       Cada Enter corre UNA línea.
# =============================================================


cat("\n===== SECCIÓN 1: R como calculadora =====\n\n")

# R sabe hacer aritmética normal.
2 + 3
10 * 5
100 / 4

# Para GUARDAR un valor en un nombre, usamos la flecha <-
# (se lee "asignar a")
mi_edad <- 25
tu_edad <- 30

# Ahora podemos usar esos nombres:
mi_edad + tu_edad

# print() sirve para mostrar el valor de un objeto
print(mi_edad)

# cat() sirve para imprimir texto con formato
cat("Mi edad es", mi_edad, "años\n")


cat("\n===== SECCIÓN 2: Vectores (varios valores juntos) =====\n\n")

# Un vector es una lista de valores. Se crea con c() ("combinar")
edades_familia <- c(25, 30, 55, 60, 8)
cat("Edades:", edades_familia, "\n")

# Funciones útiles sobre vectores:
length(edades_familia)   # cuántos elementos hay
mean(edades_familia)     # promedio
max(edades_familia)      # máximo
min(edades_familia)      # mínimo
sum(edades_familia)      # suma total

# Los vectores también pueden ser de texto:
nombres <- c("Ana", "Luis", "María", "José", "Sofía")
cat("Nombres:", nombres, "\n")

# O de TRUE/FALSE (lógicos):
es_adulto <- edades_familia >= 18
print(es_adulto)          # TRUE si es adulto, FALSE si no
sum(es_adulto)            # cuántos adultos hay (TRUE cuenta como 1)


cat("\n===== SECCIÓN 3: Data frames (tablas) =====\n\n")

# Un data.frame es una tabla, como una hoja de Excel.
# Cada columna es un vector, todos del mismo largo.

familia <- data.frame(
  nombre = c("Ana", "Luis", "María", "José", "Sofía"),
  edad   = c(25, 30, 55, 60, 8),
  ciudad = c("Lima", "Cusco", "Lima", "Lima", "Arequipa")
)

# Ver la tabla completa:
print(familia)

# Ver solo una columna:
familia$edad
familia$nombre

# Cuántas filas / columnas:
nrow(familia)
ncol(familia)


cat("\n===== SECCIÓN 4: El pipe %>% y dplyr =====\n\n")

# dplyr es un paquete para manipular tablas de forma legible.
# El símbolo %>% se llama "pipe" y significa "y luego...".
# Se lee de arriba hacia abajo, como una receta.

library(dplyr)   # cargar el paquete

# Ejemplo: quiero ver solo las personas mayores de 20 años,
# ordenadas por edad de mayor a menor.

familia %>%
  filter(edad > 20) %>%          # primero, filtra edad > 20
  arrange(desc(edad)) %>%        # luego, ordena de mayor a menor
  print()                        # muestra el resultado

# Otra receta: agregar una columna nueva.
familia %>%
  mutate(edad_en_10_años = edad + 10) %>%
  print()


cat("\n===== SECCIÓN 5: Un análisis chiquito de principio a fin =====\n\n")

# Vamos a simular datos de una encuesta corta y analizarla.

set.seed(2026)   # semilla para que todos vean los mismos números aleatorios

# Simulamos 100 respondientes con edad, ciudad y respuesta a una escala 1-7
encuesta <- data.frame(
  id       = 1:100,
  edad     = sample(18:65, 100, replace = TRUE),
  ciudad   = sample(c("Lima", "Cusco", "Arequipa"), 100, replace = TRUE),
  respuesta = sample(1:7, 100, replace = TRUE)
)

# Ver las primeras 6 filas:
head(encuesta)

# Promedio de respuesta por ciudad:
encuesta %>%
  group_by(ciudad) %>%
  summarise(
    n = n(),
    promedio_respuesta = mean(respuesta),
    edad_promedio      = mean(edad)
  ) %>%
  print()


cat("\n===== SECCIÓN 6: Mini-desafío (opcional) =====\n\n")

# Ahora prueba tú:
#
# 1. Modifica el data.frame 'familia' agregando una persona más.
#    Pista: crea un data.frame nuevo con esa persona y usa rbind().
#
# 2. Calcula el promedio de edad SOLO de las personas de Lima.
#    Pista: familia %>% filter(...) %>% summarise(...)
#
# 3. Cambia set.seed(2026) por otro número en la sección 5 y corre
#    todo de nuevo. ¿Cambia el promedio por ciudad? ¿Por qué?
#
# Los tres desafíos se resuelven con lo que ya viste en las secciones
# 1 a 5. Si te trabas, revisa el manual de errores del curso.


cat("\n===== FIN =====\n")
cat("Si llegaste hasta acá, ya sabes lo suficiente de R para el curso.\n")
cat("Todo el resto es combinar estos ladrillos.\n\n")
