# Experimento en vivo - Semana 3 (Bloque 2)

Information provision sobre pobreza en el Peru, deployada en shinyapps.io. Se levanta durante la clase de Semana 3 y se analiza en la misma sesion.

## Archivos

- `app.R` - la encuesta Shiny (5 pantallas: prior, estimulo, posterior, apoyo, manipulation check).
- `analisis.R` - script de analisis que lee del Excel descargado del Sheet.
- `service-account.json` - credenciales del service account de LVL (excluido del repo por `.gitignore`).

## Estructura de la encuesta

**Pantalla 1 - Prior**: "Que porcentaje de la poblacion peruana crees que vive en pobreza monetaria?" (numero 0-100).

**Pantalla 2 - Estimulo** (aleatorizado 50/50):
- Control (T=0): pantallazo neutro ("Gracias, continua para responder las ultimas dos preguntas").
- Info INEI (T=1): pantallazo con el dato oficial ("Segun el INEI, en 2024 el 27,6% de la poblacion peruana vive en pobreza monetaria").

**Pantalla 3 - Posterior**: la misma pregunta que el prior.

**Pantalla 4 - Apoyo**: acuerdo con "el gobierno peruano deberia aumentar el presupuesto de programas sociales para reducir la pobreza" en escala Likert 1-7.

**Pantalla 5 - Manipulation check**: "Cual fue la cifra oficial que aparecio en tu pantalla?" con opciones 27,6% / 42% / 15% / No recuerdo.

Al enviar, la app escribe una fila al Google Sheet y muestra "Gracias".

## Backend (ya configurado, no tocar)

- **Spreadsheet**: `Experimento_1` (el mismo de semana 2), ID `TU_SHEET_ID`.
- **Hoja**: `semana03` (recien creada con los 9 encabezados: `timestamp`, `session_id`, `tratamiento`, `brazo`, `prior`, `posterior`, `apoyo`, `check`, `check_ok`).
- **Service account**: `tu-cuenta@tu-proyecto.iam.gserviceaccount.com` (mismo de LVL).
- **App**: `experimento-vivo-1int46-s3`, cuenta `surveylvl`.
- **URL publica**: `https://surveylvl.shinyapps.io/experimento-vivo-1int46-s3/`

## Uso durante la clase (3-sep-2026)

1. Al inicio de la sesion (o al terminar la teoria de information provision), compartir la URL por WhatsApp/Paideia. Pedir a los alumnos que respondan y reenvien a 5-10 contactos cada uno.
2. Dejar la ventana abierta durante los ~60 min de la clase.
3. Antes del cierre:
   - Abrir el spreadsheet `Experimento_1`, ir a la hoja `semana03`.
   - Menu Archivo > Descargar > Microsoft Excel (.xlsx). Guardar como `Experimento_1.xlsx` (mismo path que semana 2, sobrescribiendo o al lado).
   - Correr `analisis.R`. Proyectar los resultados.
4. Comparar con la PC1 simulada (n=800, w=0,55, beta_policy=0,038): la estimacion real puede o no ser significativa, y esa es parte de la conversacion.

## Notas

- El JSON del service account se sube a shinyapps.io con el deploy, pero **no** se sube a GitHub (el `.gitignore` lo excluye).
- Para re-usar en otra promocion: crear una hoja nueva en el mismo spreadsheet (o uno nuevo), actualizar `SHEET_ID` / `SHEET_TAB` en `app.R`, redeploy.
