# Experimento en vivo - Semana 12 (Bloque VI)

Choice-Based Conjoint "Elección de departamento para alquilar en Lima", deployada en shinyapps.io. Se levanta durante la clase de Semana 12 (presencial) y se analiza en la Semana 13.

## Archivos

- `app.R` - la encuesta Shiny (5 pantallas: consentimiento, instrucciones + práctica, 8 tareas CBC, demograficos, gracias).
- `service-account.json` - credenciales del service account de LVL (no se comparte con los alumnos).

## Estructura de la encuesta

**Pantalla 1 - Consentimiento**: informacion del estudio y boton "Acepto y continuo".

**Pantalla 2 - Instrucciones**: tarea de practica generada al vuelo con los mismos 5 atributos (no se guarda).

**Pantallas 3.1 a 3.8 - Tareas CBC** (8 tareas por respondiente):
- En cada tarea se muestran 3 alternativas (Opcion A, B, C), cada una con un nivel por atributo tomado al azar.
- Se agrega "Ninguna de las opciones" como salida valida.
- Se valida que las 3 alternativas de una misma tarea sean distintas entre si.

**Pantalla 4 - Demograficos**: edad, genero, educacion, region.

**Pantalla 5 - Gracias**: confirmacion de envio.

Al enviar, la app escribe `8 * (3 + 1) = 32` filas al Google Sheet en formato long (una fila por respondiente-tarea-alternativa, incluyendo la fila "ninguna" por tarea con niveles vacios).

## Dominio

5 atributos de un departamento de alquiler en Lima:

1. **Alquiler mensual** - S/ 1500, S/ 2500, S/ 3500
2. **Distrito** - San Miguel, Jesus Maria, Surquillo, Lince
3. **Metraje** - 50 m2, 75 m2, 100 m2
4. **Antiguedad y ascensor** - Nuevo con ascensor, 5-15 anos con ascensor, Antiguo sin ascensor
5. **Transporte al trabajo/estudio** - <5 min caminando al metro/metropolitano, 5-15 min, >15 min

Son 3*4*3*3*3 = 324 perfiles posibles (full factorial). La app usa full random; con N=20 respondientes se recolectan 20*8 = 160 elecciones, suficiente para estimar un MNL con main effects.

## Backend (ya configurado, no tocar)

- **Spreadsheet**: `Experimento_1` (el mismo de todos los bloques), ID `TU_SHEET_ID`.
- **Hoja**: `conjoint_s12` (crear antes de la clase con los encabezados: `timestamp`, `session_id`, `tarea`, `alternativa`, `alquiler_mensual`, `distrito`, `metraje`, `antiguedad_y_ascensor`, `transporte_al_trabajo_estudio`, `elegida`, `tiempo_tarea_seg`, `edad`, `genero`, `educacion`, `region`).
- **Service account**: `tu-cuenta@tu-proyecto.iam.gserviceaccount.com` (compartir el sheet como Editor con ese correo).

## Deploy

```r
rsconnect::deployApp(".")
```

Con la cuenta `surveylvl`. URL publica:
`https://surveylvl.shinyapps.io/experimento-vivo-1int46-s12/`

El `service-account.json` sube al servidor como parte del bundle y queda privado (no es publico).

## Analisis sem 13

El analisis esta en `semana13/experimento-vivo/analisis-vivo-sem13.R` y lee SOLO un CSV local
(`conjoint-s12-simulado.csv`, base simulada con las mismas 15 columnas que guarda la app).
Para usar los datos reales: descargar el tab `conjoint_s12` como CSV a esa carpeta y cambiar
`ARCHIVO` en la seccion 1 del script.
