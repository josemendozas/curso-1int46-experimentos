# Experimento en vivo — Semana 2 (Bloque 2)

Split-ballot deployable en shinyapps.io para levantar durante la clase de Semana 2 y analizar en la misma sesion.

## Archivos

- `app.R` — la encuesta Shiny (dos paginas: pregunta + manipulation check).
- `analisis.R` — script de analisis que lee del mismo Google Sheet.
- `service-account.json` — credenciales del service account de LVL (excluido del repo por `.gitignore`).

## Estructura de la encuesta

**Pagina 1** — pregunta con la version aleatorizada 50/50:
- Version A (control): "programas de asistencia social"
- Version B (tratamiento): "programas para familias en pobreza"
- Escala Likert 1-7.

**Pagina 2** — manipulation check:
- "En la pregunta anterior, ¿sobre que te consultamos?"
- Opciones: Asistencia social / Familias en pobreza / No recuerdo.

Al enviar el check, la app escribe una fila al Google Sheet y muestra "Gracias".

## Setup rapido (usando el service account LVL que ya tenemos)

**Lo unico que hace Jose (2 min):**

1. Crear un Google Sheet nuevo. Nombre sugerido: `1int46-experimento-vivo-2026-2`.
2. En la fila 1, poner los encabezados exactos (una columna cada uno):
   `timestamp` · `session_id` · `tratamiento` · `version` · `apoyo` · `check` · `check_ok`
3. Compartir el sheet como **Editor** con el correo:
   `tu-cuenta@tu-proyecto.iam.gserviceaccount.com`
4. Copiar el ID del sheet (parte de la URL entre `/d/` y `/edit`) y pasarmelo.

**Lo que hago yo con ese ID:**

- Pego el ID en `SHEET_ID` de `app.R` y `analisis.R`.
- Corro `rsconnect::deployApp()` con la cuenta `surveylvl` que ya esta configurada.
- Te devuelvo la URL publica `https://surveylvl.shinyapps.io/experimento-vivo/`.

## Uso durante la clase

- Al inicio de la sesion o al terminar la teoria de framing, compartir la URL de la app por WhatsApp/Paideia. Pedir que respondan y reenvien a 5-10 contactos.
- Dejar la ventana abierta durante los ~60 min de la clase.
- Antes del PD1, correr `analisis.R` y proyectar los resultados.
- Comparar con la simulacion: en el PD1 conocemos `tau = 0.6`; aca no. La estimacion real puede o no ser significativa (depende del n y del efecto real).

## Notas

- Backend: `googlesheets4` + service account (mismo patron LVL: Anime, FP2026, Sip, etc.).
- El JSON del service account se sube a shinyapps.io con el deploy, pero **no** se sube a GitHub (el `.gitignore` lo excluye).
- Para re-usar en otra promocion: crear un sheet nuevo, actualizar `SHEET_ID`, redeploy.
