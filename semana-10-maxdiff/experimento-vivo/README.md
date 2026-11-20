# Experimento en vivo - Semana 10 (Bloque V)

MaxDiff "Que valoras en un trabajo al egresar", deployada en shinyapps.io. Se levanta durante la clase de Semana 10 (jue 22-oct, presencial) y se analiza en la Semana 11 (jue 29-oct, por Zoom).

## Archivos

- `app.R` - la encuesta Shiny (consentimiento, instrucciones, 9 tareas MaxDiff, imprescindibles, demograficos, gracias).
- `analisis-vivo-sem11.R` (en `semana11/experimento-vivo/`) - script de analisis de sem 11. Lee un CSV local: la base simulada o el Sheet descargado como `maxdiff-s10-datos.csv`.
- `service-account.json` - credenciales del service account de LVL (excluido del repo por `.gitignore`).

## Estructura de la encuesta

**Pantalla 1 - Consentimiento**: informacion del estudio y boton "Acepto y continuo".

**Pantalla 2 - Instrucciones**: ejemplo estatico de una tarea MaxDiff con 3 items ilustrativos.

**Pantallas 3.1 a 3.9 - Tareas MaxDiff** (9 tareas por respondiente):
- Diseño balanceado por persona: se baraja la lista 3 veces y cada barajada se corta en 3 tareas de 4. Cada atributo aparece exactamente 3 veces y nunca dos veces en la misma tarea.
- El respondiente marca cual es el MAS importante y cual el MENOS importante.
- Validacion: best y worst deben ser opciones distintas.

**Pantalla 3.10 - Imprescindibles**: lista completa (orden aleatorio) para marcar los atributos imprescindibles. Es el anclaje directo binario (Lattery 2010) que se analiza en sem 11. Columna `imprescindibles` del sheet, separada por " | ".

**Pantalla 4 - Demograficos**: edad, genero, educacion, region.

**Pantalla 5 - Gracias**: confirmacion de envio.

Al enviar, la app escribe 9 filas (una por tarea) al Google Sheet: 15 columnas (timestamp, session_id, tarea, elegido_mejor, elegido_peor, tiempo_tarea_seg, edad, genero, educacion, region, imprescindibles, item_1 a item_4).

## Dominio

12 atributos de trabajo ideal post-egreso, balanceados por dimension (compensacion / flexibilidad / desarrollo / proposito / bienestar):

1. Sueldo competitivo
2. Beneficios adicionales (seguro, bonos, utilidades)
3. Horario flexible
4. Opcion de trabajo remoto o hibrido
5. Capacitacion y aprendizaje continuo
6. Linea de carrera clara
7. Mentoria de un jefe que te guie
8. Impacto social del trabajo
9. Prestigio de la empresa
10. Buena cultura organizacional
11. Estabilidad del contrato (plazo indefinido)
12. Ubicacion cercana a tu casa

## Backend (ya configurado, no tocar)

- **Spreadsheet**: `Experimento_1` (el mismo de todos los bloques), ID `TU_SHEET_ID`.
- **Hoja**: `maxdiff_s10` (crear antes de la clase con los encabezados: `timestamp`, `session_id`, `tarea`, `elegido_mejor`, `elegido_peor`, `tiempo_tarea_seg`, `edad`, `genero`, `educacion`, `region`, `imprescindibles`, `item_1`, `item_2`, `item_3`, `item_4`).
- **Service account**: `tu-cuenta@tu-proyecto.iam.gserviceaccount.com` (compartir el sheet como Editor con ese correo).

## Deploy

```r
rsconnect::deployApp(".")
```

Con la cuenta `surveylvl`. URL publica:
`https://surveylvl.shinyapps.io/experimento-vivo-1int46-s10/`

El `service-account.json` sube al servidor como parte del bundle y queda privado (no es publico).

## Analisis sem 11

El script `analisis-vivo-sem11.R` (en `semana11/experimento-vivo/`) lee un CSV local. Por defecto usa la base simulada `maxdiff-s10-simulado.csv`; para los datos reales, descargar la hoja `maxdiff_s10` como CSV, guardarla como `maxdiff-s10-datos.csv` y cambiar `ARCHIVO` al inicio del script.

