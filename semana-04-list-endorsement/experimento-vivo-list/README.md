# Experimento en vivo - Semana 4 (Bloque 3)

List experiment sobre copiar en examen universitario, deployada en shinyapps.io. Se levanta durante la clase de Semana 4 y se analiza en la misma sesion.

## Archivos

- `app.R` - la encuesta Shiny (3 pantallas: intro, lista con 4 o 5 items segun brazo, gracias). Anti double-submit.
- `analisis-list.R` - script docente exhaustivo (15 secciones: descriptivos, balance, aritmetico + SE, t-test, ictreg linear, ictreg ML, ictreg con covariable, ceiling/floor, bootstrap, sensibilidad, MDE, comparacion con directa hipotetica, visualizaciones, tabla resumen, guia de discusion).
- `simular_ejemplo.R` - genera N respuestas simuladas, escribe xlsx local y ejecuta `analisis-list.R` end-to-end para validar el pipeline antes de clase. Opcional: puede inyectar al Sheet real con la flag `INYECTAR <- TRUE`.
- `service-account.json` - credenciales del service account de LVL (excluido del repo publico por `.gitignore`).

## Estructura de la encuesta

**Pantalla 1 - Intro**: explica que solo hay que reportar el numero total de afirmaciones que aplican, sin decir cuales.

**Pantalla 2 - Lista** (aleatorizado 50/50):
- Control (T=0): 4 items no sensibles.
- Tratamiento (T=1): los 4 items no sensibles + 1 sensible.

Items no sensibles (comunes a los dos brazos):
1. Vi un partido de futbol en el ultimo mes.
2. Compre comida en la cafeteria de la PUCP esta semana.
3. Use el transporte publico (bus, combi, tren) en Lima esta semana.
4. Estuve mas de dos horas en Instagram, TikTok o YouTube el dia de hoy.

Item sensible (solo brazo tratamiento):
5. Copie en algun examen o control durante mi vida universitaria.

**Pantalla 3 - Gracias**: al enviar, la app escribe una fila al Sheet y muestra confirmacion. Doble click en Enviar no genera fila duplicada.

## Backend (ya configurado)

- **Spreadsheet**: `Experimento_1`, ID `TU_SHEET_ID`.
- **Hoja**: `semana04` (columnas: `timestamp`, `session_id`, `tratamiento`, `brazo`, `n_items`).
- **Service account**: `tu-cuenta@tu-proyecto.iam.gserviceaccount.com`.
- **App**: `experimento-vivo-1int46-s4`, cuenta `surveylvl`.
- **URL publica**: `https://surveylvl.shinyapps.io/experimento-vivo-1int46-s4/`

## Como probar antes de la clase

1. Correr `Rscript simular_ejemplo.R` en la terminal desde esta carpeta.
2. Con `INYECTAR <- FALSE` (default) escribe un xlsx local en `Experimento_1.xlsx` y corre todo `analisis-list.R` end-to-end. Sirve para confirmar que las 15 secciones producen output limpio.
3. Con `INYECTAR <- TRUE` inyecta las N filas al Sheet real (hoja `semana04`) via service account. Util solo si quieres validar tambien el escritor a Sheet. Recordar limpiar la hoja despues.

## Uso durante la clase (10-sep-2026)

1. Al inicio de la clase (o al empezar la teoria de list experiments), compartir la URL por WhatsApp / Paideia. Pedir a los alumnos que respondan y reenvien a 5-10 contactos cada uno.
2. Dejar la ventana abierta durante los ~120 min de la clase (teoria + discusion del paper Blair-Imai + PD2).
3. Antes del cierre:
   - Abrir el spreadsheet `Experimento_1`, ir a la hoja `semana04`.
   - Menu Archivo > Descargar > Microsoft Excel (.xlsx). Guardar como `Experimento_1.xlsx` (mismo path que semana 2 y 3, sobrescribiendo).
   - Correr `Rscript analisis-list.R` (o abrir en RStudio y source). Proyectar la tabla resumen consolidada y las 3 visualizaciones.
4. Comparar con la PD2 simulada (n=1000, prev_true=0.25): la estimacion real puede o no ser significativa con n de clase (~50-80), y esa es parte de la conversacion sobre poder estadistico y MDE en list experiments.

## Deploy / mantenimiento

- Redeploy: `rsconnect::deployApp(appFiles = c("app.R", "service-account.json"), appName = "experimento-vivo-1int46-s4", account = "surveylvl")`.
- El JSON del service account se sube a shinyapps.io con el deploy, pero **no** se sube a GitHub (el `.gitignore` lo excluye).
- Para re-usar en otra promocion: crear una hoja nueva en el mismo spreadsheet (o uno nuevo), actualizar `SHEET_ID` / `SHEET_TAB` en `app.R`, redeploy.
