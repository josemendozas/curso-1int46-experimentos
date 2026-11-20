# Plantilla Shiny para MaxDiff (Best-Worst Scaling)

Curso 1INT46, FCCSS PUCP, 2026-2.

Esta plantilla te permite lanzar un experimento MaxDiff (Best-Worst Scaling, Caso 1), recoger respuestas y guardar los datos en un Google Sheets. Está pensada para el Bloque V del curso: cada grupo la adapta a su propia lista de atributos.

## Qué hace

1. A cada respondiente se le muestran `T` tareas (por defecto 9).
2. En cada tarea se le presentan `k` items (por defecto 4) de una lista de `N` atributos (por defecto 12). El diseño está balanceado por persona: cada atributo aparece el mismo número de veces (3 con los valores por defecto) y nunca dos veces en la misma tarea.
3. El respondiente marca cuál de los `k` items es el MÁS importante y cuál el MENOS importante.
4. La app valida que best y worst sean opciones distintas antes de avanzar.
5. Después de las tareas, el respondiente marca qué atributos son imprescindibles (anclaje directo; permite el MaxDiff anclado de la semana 11).
6. Al final se piden datos demográficos básicos.
7. Todas las tareas del respondiente se envían de una vez a un Google Sheet vía webhook de Google Apps Script, en formato long (una fila por tarea).

## Método (contexto breve)

MaxDiff, también llamado Best-Worst Scaling Caso 1 (Louviere, Flynn & Marley, 2015), pide al respondiente que identifique el mejor y el peor de un subconjunto pequeño de items. Comparado con escalas Likert independientes, reduce el sesgo de aquiescencia y el uso idiosincrático de la escala, y produce un ranking latente comparable entre respondientes. El análisis se ve en las semanas 10 y 11: conteo mejor-menos-peor, logit condicional sobre los pares (mejor, peor) y extensiones (anclaje, clases latentes, Hierarchical Bayes, TURF).

## Diseño del experimento

Para cada respondiente, la app concatena barajadas de la lista completa y las corta en tareas de `k` ítems. Así cada atributo aparece `T*k/N` veces (o una vez más o menos, si la división no es exacta) y ningún atributo se repite dentro de una tarea. El orden de los ítems dentro de cada tarea y el de las tareas es aleatorio.

Elige `T` para que cada atributo aparezca al menos 3 veces por persona: `T >= 3*N/k`. Con 12 atributos y 4 por tarea, 9 tareas; con 20 atributos y 5 por tarea, 12 tareas.

El balance de pares (que cada par de atributos aparezca junto el mismo número de veces) es aproximado y mejora con más respondientes. Un BIBD exacto lo garantiza, pero solo existe para algunas combinaciones de `N`, `k` y `T` (semana 10).

## Estructura de archivos

- `app.R`: la aplicación Shiny. Es el único archivo que van a subir a shinyapps.io. Contiene la generación del diseño, las pantallas y el envío al webhook.
- `apps-script.gs`: el código para Google Apps Script que recibe el array de tareas y escribe una fila por tarea en el Google Sheet.
- `README.md`: este archivo.

## Cómo adaptar la app

Todo lo editable está en la sección `CONFIGURACION EDITABLE` al inicio de `app.R`. Los grupos editan:

1. **`TITULO_ESTUDIO`** y **`CREDITOS_PIE`**: aparecen arriba y abajo de la pantalla.
2. **`WEBHOOK_URL`**: la URL que van a copiar después de configurar Apps Script.
3. **`PREGUNTA_INTRO`**: texto que introduce las tareas al respondiente.
4. **`ATRIBUTOS`**: vector de strings con los `N` atributos a evaluar. Es la variable central del estudio.
5. **`N_TAREAS`**: cuántas tareas ve cada respondiente (por defecto 9).
6. **`K_POR_TAREA`**: cuántos items se muestran en cada tarea (por defecto 4).
7. **`LABEL_MEJOR`** y **`LABEL_PEOR`**: encabezados visibles de las columnas de best y worst.

**Importante**: si cambias `K_POR_TAREA` en `app.R`, tienes que ajustar también la constante `K_POR_TAREA` al inicio de `apps-script.gs` para que la cabecera del sheet coincida con el número de columnas `item_1`, `item_2`, etc.

No hace falta tocar el resto del código para adaptar la encuesta.

## Cómo desplegarla (resumen)

1. **Configurar el backend (Google Sheets + Apps Script)**:
   - Crear un Google Sheet nuevo, renombrarlo `respuestas`.
   - Abrir `Extensiones > Apps Script`.
   - Pegar el contenido de `apps-script.gs`.
   - Si cambiaste `K_POR_TAREA`, ajustarlo también aquí.
   - Implementar como aplicación web con acceso "cualquier persona".
   - Copiar la URL de implementación.

2. **Configurar la app**:
   - Editar `app.R` y pegar la URL en `WEBHOOK_URL`.
   - Editar `ATRIBUTOS`, y opcionalmente `N_TAREAS` y `K_POR_TAREA`.

3. **Subir a shinyapps.io**:
   - Crear cuenta gratuita en shinyapps.io.
   - Instalar en R: `install.packages("rsconnect")`.
   - Autenticar con el token de tu cuenta.
   - Ejecutar `rsconnect::deployApp()`.
   - Compartir la URL que te da shinyapps.io con tus respondientes.

## Cómo compartir la encuesta

Una vez desplegada, tienes una URL del tipo:

```
https://tu-usuario.shinyapps.io/nombre-de-la-app
```

Esta URL la compartes por WhatsApp, correo, redes o cualquier canal. Cada persona que abre el enlace recibe un diseño de tareas generado de forma independiente.

## Estructura de la data

En el Google Sheet, cada fila corresponde a una tarea de un respondiente. Con los defaults obtendrás `N_TAREAS = 9` filas por respondiente. Columnas:

- `timestamp`: momento de envío (mismo para todas las filas del respondiente).
- `session_id`: identificador aleatorio del respondiente.
- `tarea`: número de tarea (1 a T).
- `elegido_mejor`: el atributo marcado como MÁS importante.
- `elegido_peor`: el atributo marcado como MENOS importante.
- `tiempo_tarea_seg`: segundos que tomó completar esa tarea.
- `edad`, `genero`, `educacion`, `region`: demográficos, replicados en cada fila del respondiente.
- `imprescindibles`: atributos marcados como imprescindibles, separados por " | ".
- `item_1`, `item_2`, ..., `item_k`: los `k` atributos mostrados en esa tarea (textos completos).

Es el mismo formato del experimento en vivo de la semana 10. Para analizar tus datos, descarga el sheet como CSV y usa `bloque-05-maxdiff/semana11/experimento-vivo/analisis-vivo-sem11.R` con tu archivo en `ARCHIVO` y tus atributos en `ATRIBUTOS` y `CORTOS`. Si cambias `k` o `T`, ajusta también `k`, `T_TAREAS` y las columnas `item_1` a `item_4` del script.

## Limitaciones y consideraciones

- **Cuenta gratuita de shinyapps.io**: permite 25 horas activas al mes por app y hasta 5 apps por cuenta. Suficiente para pilotos de 30-500 respondientes.
- **Google Sheets**: no está pensado para tráfico masivo. Cada respondiente genera `N_TAREAS` filas, ten cuidado si esperas cientos de respondientes con `N_TAREAS` altos.
- **Listas largas**: con 30 o más atributos, `T >= 3N/k` da demasiadas tareas. Revisa en la semana 11 las alternativas (Express, Sparse, Bandit).
- **Anonimato**: la app no recoge nombre ni correo. Se generan IDs de sesión aleatorios.
- **Idioma**: el código está en español neutro peruano. Adaptar textos según público objetivo.

## Ética

- Consentimiento informado al inicio: no eliminar esa pantalla.
- No incluir atributos que puedan identificar directamente a un respondiente.
- Si tu lista de atributos toca temas sensibles (violencia, salud mental, política electoral en periodo de campaña), consulta con el docente antes de lanzar.

## Preguntas frecuentes

**¿Cuántas tareas y cuántos items por tarea debo usar?**
Regla práctica: cada item debería aparecer al menos 3 veces por respondiente, es decir `T*k/N >= 3`. Con `N = 12` y `k = 4`, `T = 9` cumple. Si aumentas `N`, aumenta `T` o `k` proporcionalmente.

**¿Puedo cambiar el número de atributos?**
Sí. Solo cambia el vector `ATRIBUTOS`. Si aumentas mucho `N`, revisa la relación `T*k/N` para no dejar items poco observados.

**¿Puedo cambiar `K_POR_TAREA`?**
Sí, pero recuerda cambiarlo también en `apps-script.gs`. Valores típicos son 4 o 5. Menos de 3 empobrece la información por tarea; más de 6 cansa al respondiente.

**¿Por qué usar Google Apps Script y no autenticar directo con Google Sheets?**
Autenticar `googlesheets4` en shinyapps.io requiere manejar tokens OAuth o service accounts, que es complicado para un curso introductorio. El webhook de Apps Script es la vía más simple y estable.

**¿Cómo analizo la data?**
Con el script de la semana 11 (ver "Estructura de la data"): limpieza con criterios explícitos, conteo mejor-menos-peor normalizado por apariciones, logit condicional sobre los pares (mejor, peor) y extensiones. La PD4 de la semana 10 muestra cada paso con datos simulados.

**¿La aleatorización es realmente aleatoria?**
Sí. La app no fija semilla: el generador de R avanza con cada sesión, así que cada respondiente recibe un diseño distinto, aunque dos personas abran el enlace en el mismo segundo. El `session_id` combina la hora con 10 caracteres al azar, para que no se repita.

**¿Cómo verifico que la data se está guardando?**
Abre tu Google Sheet y refresca. Cada respondiente debe aparecer como `N_TAREAS` filas nuevas casi en tiempo real.

## Contacto

Para dudas, escribe al docente o abre una consulta en la bitácora del curso.
