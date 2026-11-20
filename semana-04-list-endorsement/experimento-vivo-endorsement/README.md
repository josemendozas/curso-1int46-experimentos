# Experimento en vivo - Semana 4 (Bloque 3) - Endorsement

Endorsement experiment sobre reduccion del subsidio al gas domestico en el Peru, con/sin endoso del MEF, deployado en shinyapps.io. Se levanta durante la clase de Semana 4 y se analiza en la misma sesion junto con el list experiment.

## Archivos

- `app.R` - encuesta Shiny (4 pantallas: intro, ideologia, propuesta con o sin endoso, manipulation check + gracias). Anti double-submit.
- `analisis-endorsement.R` - script docente exhaustivo (16 secciones: descriptivos + balance de ideologia, ATE aritmetico + SE, t-test, permutation, regresion con covariables, interaccion, efectos por subgrupo con delta method, manipulation check, ceiling/floor Likert, bootstrap, jackknife, MDE + N requerido, visualizaciones, tabla resumen, guia de discusion).
- `simular_ejemplo.R` - genera N respuestas simuladas y ejecuta analisis-endorsement.R end-to-end para validar el pipeline antes de clase. Opcional: puede inyectar al Sheet real con `INYECTAR <- TRUE`.
- `service-account.json` - credenciales del service account de LVL (excluido del repo publico por `.gitignore`).

## Diseno de la encuesta

**Pantalla 1 - Intro**: explica que es una encuesta corta anonima sobre una propuesta de politica publica.

**Pantalla 2 - Ideologia (pre-tratamiento)**: escala 1-7 donde 1 = muy izquierda, 7 = muy derecha. Se pregunta ANTES de mostrar el estimulo para evitar sesgo de reporte.

**Pantalla 3 - Propuesta + apoyo** (aleatorizado 50/50):
- Control (T=0): "El gobierno peruano propone reducir progresivamente el subsidio al gas domestico (GLP) durante los proximos 3 anos."
- Tratamiento (T=1): "El gobierno peruano, con el respaldo del Ministerio de Economia y Finanzas (MEF), propone reducir progresivamente el subsidio al gas domestico (GLP) durante los proximos 3 anos."

Apoyo en Likert 1-7 (1 = totalmente en contra, 7 = totalmente a favor).

**Pantalla 4 - Manipulation check + gracias**: pregunta si el respondiente recuerda haber visto la mencion al MEF. Tres opciones: Si / No / No lo recuerdo.

## Backend (ya configurado)

- **Spreadsheet**: `Experimento_1`, ID `TU_SHEET_ID`.
- **Hoja**: `endorsement_s4` (columnas: `timestamp`, `session_id`, `tratamiento`, `brazo`, `ideologia`, `apoyo`, `check_visto`).
- **Service account**: `tu-cuenta@tu-proyecto.iam.gserviceaccount.com`.
- **App**: `experimento-vivo-endorsement-1int46-s4`, cuenta `surveylvl`.
- **URL publica**: `https://surveylvl.shinyapps.io/experimento-vivo-endorsement-1int46-s4/`

## Como probar antes de la clase

1. Correr `Rscript simular_ejemplo.R` desde esta carpeta.
2. Con `INYECTAR <- FALSE` (default) escribe un xlsx local en `Experimento_1.xlsx` y corre `analisis-endorsement.R` end-to-end. Sirve para confirmar que las 16 secciones producen output limpio.
3. Con `INYECTAR <- TRUE` inyecta al Sheet real (hoja `endorsement_s4`). Recordar limpiar la hoja despues.

## Uso durante la clase (10-sep-2026)

1. En la segunda parte de la clase (endorsement), compartir la URL por WhatsApp / Paideia.
2. Los alumnos responden en paralelo mientras se discute la teoria.
3. Antes del cierre:
   - Descargar el spreadsheet como Excel (`Archivo > Descargar > .xlsx`) a `Experimento_1.xlsx`.
   - Correr `Rscript analisis-endorsement.R` (o abrir en RStudio y source). Proyectar la tabla resumen consolidada y el forest plot por ideologia.
4. Comparar con el ejercicio simulado (`practica-dirigida/endorsement-script.R`) que usa parametros conocidos.

## Deploy / mantenimiento

- Redeploy: `rsconnect::deployApp(appFiles = c("app.R", "service-account.json"), appName = "experimento-vivo-endorsement-1int46-s4", account = "surveylvl")`.
- El JSON del service account se sube a shinyapps.io con el deploy pero **no** a GitHub (`.gitignore` lo excluye).
- Para reusar en otra promocion: crear una hoja nueva en el mismo spreadsheet, actualizar `SHEET_ID` / `SHEET_TAB` en `app.R`, redeploy.
