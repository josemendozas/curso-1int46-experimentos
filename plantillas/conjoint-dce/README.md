# Plantilla Shiny para Choice-Based Conjoint / DCE

Curso 1INT46, FCCSS PUCP, 2026-2.

Esta plantilla te permite lanzar un experimento de elección discreta (discrete choice experiment, DCE), también llamado choice-based conjoint (CBC), recoger las elecciones y guardar los datos en un Google Sheet. Está pensada para que cada grupo la adapte a su propia pregunta de investigación en el Trabajo Grupal 2 (Bloque VI).

## Qué hace

1. Al respondiente se le muestra una pantalla de consentimiento.
2. Se le explican las instrucciones y ve una tarea de práctica (no se guarda).
3. Se le muestran T tareas de elección (default T=8). Cada tarea presenta J alternativas (default J=3) en formato tabla: filas = atributos, columnas = opciones. Opcionalmente, se agrega una opción "Ninguna" como J+1.
4. En cada tarea el respondiente marca la opción que preferiría.
5. Se le piden datos demográficos básicos.
6. Todas las elecciones se envían al Google Sheet en formato long (una fila por respondiente-tarea-alternativa) vía un webhook de Google Apps Script.

## Qué es un DCE / Conjoint

En un DCE se le presentan al respondiente varios paquetes (perfiles) definidos por combinaciones de atributos y niveles, y se le pide que elija el que prefiere. Con suficientes elecciones se puede estimar un modelo multinomial logit (MNL) que devuelve la utilidad marginal de cada nivel, y con eso calcular importancias relativas, willingness-to-pay y hacer simulaciones de participación de mercado. Referencia clásica: Louviere, Hensher y Swait (2000), *Stated Choice Methods*.

Esta plantilla usa un diseño **full random**: para cada tarea, cada alternativa se genera muestreando un nivel al azar de cada atributo. Es simple y sirve bien para pilotos y trabajos de curso. En producción o para publicación conviene construir un diseño **D-eficiente** con paquetes como `idefix` o `AlgDesign`, que reducen la varianza de los estimadores del MNL. La plantilla trae un chequeo anti-perfiles-idénticos: si dos alternativas dentro de la misma tarea salen iguales, se regenera esa tarea.

## Estructura de archivos

- `app.R`: la aplicación Shiny. Es el único archivo que van a subir a shinyapps.io. Contiene la lógica de generación de tareas, las pantallas y el envío al webhook.
- `apps-script.gs`: el código para Google Apps Script que recibe los datos y los guarda en tu Google Sheet.
- `README.md`: este archivo.

## Cómo adaptar la app

Todo lo editable está en la sección `CONFIGURACION EDITABLE` al inicio de `app.R`. Los grupos editan:

1. **`TITULO_ESTUDIO`** y **`CREDITOS_PIE`**: aparecen arriba y abajo de la pantalla.
2. **`WEBHOOK_URL`**: la URL que van a copiar después de configurar Apps Script.
3. **`PREGUNTA_INTRO`**: el texto que introduce las tareas al respondiente (cuántos escenarios, cuántas opciones por escenario, qué se le pide elegir).
4. **`ATRIBUTOS`**: la lista con tus atributos y sus niveles. Este es el corazón del diseño. Ejemplo:

   ```r
   ATRIBUTOS <- list(
     "Cobertura mensual"   = c("S/ 200,000", "S/ 500,000", "S/ 1,000,000"),
     "Copago por consulta" = c("S/ 0", "S/ 30", "S/ 80"),
     "Red de clinicas"     = c("Solo Rimac",
                               "Rimac + Pacifico",
                               "Todas las clinicas de Lima"),
     "Prima mensual"       = c("S/ 150", "S/ 300", "S/ 500")
   )
   ```

   Los nombres de los atributos aparecen tal cual en la tabla (con tildes está bien). Para las columnas del Sheet se convierten automáticamente a snake_case (sin tildes, sin espacios). Idealmente entre 3 y 6 atributos, entre 2 y 5 niveles por atributo.

5. **`N_TAREAS`** (default 8): cuántas pantallas de elección ve cada respondiente. Recomendado entre 6 y 12; más allá de eso hay fatiga.
6. **`N_ALTERNATIVAS`** (default 3): cuántas opciones por tarea. Típicamente 2 o 3.
7. **`INCLUIR_NINGUNA`** (default TRUE): si TRUE, agrega una opción de salida ("Ninguna de las opciones"). Recomendado si es realista que el respondiente no elija nada; permite estimar demanda absoluta.
8. **`LABEL_NINGUNA`** y **`LABEL_ALTERNATIVA`**: etiquetas visibles ("Ninguna de las opciones", "Opción A", "Opción B", ...).

No hace falta tocar el resto del código para adaptar el instrumento.

## Cómo desplegarla (resumen)

1. **Configurar el backend (Google Sheets + Apps Script)**:
   - Crear un Google Sheet nuevo, renombrarlo `respuestas`.
   - Abrir `Extensiones > Apps Script`.
   - Pegar el contenido de `apps-script.gs`.
   - Implementar como aplicación web con acceso "cualquier persona".
   - Copiar la URL de implementación.

2. **Configurar la app**:
   - Editar `app.R` y pegar la URL en `WEBHOOK_URL`.
   - Editar `ATRIBUTOS`, `N_TAREAS`, `N_ALTERNATIVAS` según tu diseño.
   - Editar `PREGUNTA_INTRO` para que refleje tu producto/servicio.

3. **Subir a shinyapps.io**:
   - Crear cuenta gratuita en shinyapps.io.
   - Instalar en R: `install.packages("rsconnect")`.
   - Autenticar con el token de tu cuenta.
   - Ejecutar `rsconnect::deployApp()`.
   - Compartir la URL que te da shinyapps.io con tus respondientes.

## Formato de datos guardados

El Sheet queda en formato long, con una fila por respondiente-tarea-alternativa. Con los defaults (4 atributos, 8 tareas, 3 alternativas + Ninguna) cada respondiente genera 8 × (3+1) = 32 filas. Las columnas son:

- `id_sesion`, `timestamp`
- `tarea` (1..T), `alternativa` (1..J o "ninguna")
- Una columna por atributo, en snake_case. Con el ejemplo default: `cobertura_mensual`, `copago_por_consulta`, `red_de_clinicas`, `prima_mensual`. Las filas de "ninguna" tienen estas columnas vacías.
- `elegida` (0/1): 1 si esa fila es la alternativa que marcó el respondiente en esa tarea.
- `tiempo_tarea_seg`: segundos entre que se abrió la tarea y que se marcó la respuesta.
- Demográficos: `edad`, `genero`, `educacion`, `region`.

Este formato es el que espera cualquier paquete de estimación de MNL en R (`mlogit`, `mnlogit`, `apollo`).

## Ejemplo de análisis post-recolección (MNL simple)

Una vez que el Sheet tiene ~200-500 respondientes, puedes bajarlo a CSV y correr algo así en R:

```r
library(mlogit)
library(dplyr)

df <- read.csv("respuestas.csv", stringsAsFactors = FALSE)

# Filtrar filas "ninguna" si vas a estimar solo sobre alternativas reales.
# Alternativa: incluirlas con un intercepto ASC_ninguna.
df_r <- df %>% filter(alternativa != "ninguna")
df_r$chid <- paste(df_r$id_sesion, df_r$tarea, sep = "_")

# Convertir a formato mlogit
df_mlogit <- mlogit.data(df_r,
                         choice   = "elegida",
                         shape    = "long",
                         chid.var = "chid",
                         alt.var  = "alternativa")

# MNL basico: cada nivel entra como dummy (mlogit maneja factores)
fit <- mlogit(elegida ~ cobertura_mensual + copago_por_consulta +
                        red_de_clinicas + prima_mensual | 0,
              data = df_mlogit)
summary(fit)
```

Los coeficientes se interpretan como utilidades marginales relativas al nivel base (el primero de cada atributo). Si tienes un atributo de precio numérico, puedes calcular willingness-to-pay dividiendo el coeficiente del atributo de interés entre el (negativo del) coeficiente de precio.

## Limitaciones y consideraciones

- **Diseño full random vs D-eficiente**: para pilotos y trabajos de curso el full random funciona. Si vas a publicar o el N es chico, migra a un diseño D-eficiente con `idefix::CEA()` o similar.
- **Cuenta gratuita de shinyapps.io**: permite 25 horas activas al mes por app y hasta 5 apps por cuenta. Suficiente para muestras de 100-500 respondientes.
- **Google Sheets**: cada respondiente genera múltiples filas (T × (J+1) con los defaults). Con 500 respondientes son 16,000 filas, aún cómodo para Sheets. Más allá de eso, considera migrar a una base de datos.
- **Fatiga**: pasar de 10-12 tareas suele bajar la calidad de las respuestas. Si necesitas más variación, aumenta el N de respondientes, no el N de tareas.
- **Anonimato**: la app no recoge nombre ni correo. Se generan IDs de sesión aleatorios.
- **Idioma**: el código está en español neutro peruano. Adaptar textos según público objetivo.

## Ética

- Consentimiento informado al inicio: no eliminar esa pantalla.
- No incluir atributos que estigmaticen o que planteen escenarios coercitivos.
- Si tu experimento toca temas sensibles (decisiones médicas reales, riesgos laborales, política electoral en periodo de campaña), consulta con el docente antes de lanzar.

## Preguntas frecuentes

**¿Cuántos respondientes necesito?**
Regla práctica de Orme: N ≥ 500 × c / (t × a), donde c es el número máximo de niveles en cualquier atributo, t es el número de tareas y a es el número de alternativas por tarea. Con los defaults (c=3, t=8, a=3): N ≥ 500 × 3 / (8 × 3) ≈ 63. Para trabajos de curso apuntar a 150-250.

**¿Puedo tener atributos con distintos números de niveles?**
Sí. Cada elemento de `ATRIBUTOS` puede tener el número de niveles que quieras. Ten en cuenta que atributos con más niveles necesitan más respondientes para estimarse bien.

**¿Puedo cambiar el número de atributos?**
Sí. Agrega o quita elementos de la lista `ATRIBUTOS`. La tabla y las columnas del Sheet se ajustan automáticamente. El Apps Script arma la cabecera con las claves del primer POST, así que si cambias los atributos, hazlo antes de recibir la primera respuesta (o borra la cabecera manualmente).

**¿Cómo agrego una restricción entre atributos (ej. no mostrar "cobertura S/ 1,000,000" con "prima S/ 150")?**
Modifica `generar_tarea()` en `app.R` para que rechace tareas con esa combinación (patrón similar al chequeo anti-perfiles-idénticos que ya trae).

**¿Por qué usar Google Apps Script y no autenticar directo con Google Sheets?**
Autenticar `googlesheets4` en shinyapps.io requiere manejar tokens OAuth o service accounts, que es complicado para un curso introductorio. El webhook de Apps Script es la vía más simple y estable.

**¿Cómo verifico que la data se está guardando?**
Abre tu Google Sheet y refresca. Después de que un respondiente termine debe aparecer un bloque de T × (J+1) filas nuevas casi en tiempo real.

**¿La app funciona en celular?**
Sí. La tabla tiene scroll horizontal si la pantalla es angosta y los radioButtons están en formato inline. Igual pruébala en tu propio celular antes de compartir el enlace.

## Contacto

Para dudas, escribe al docente o abre una consulta en la bitácora del curso.
