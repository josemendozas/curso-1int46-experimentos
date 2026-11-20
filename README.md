# Experimentos de elección en ciencias sociales (1INT46)

Materiales del curso 1INT46, Facultad de Ciencias Sociales, Pontificia Universidad Católica del Perú, semestre 2026-2. Docente: José Mendoza.

Página del curso: https://josemendozas.github.io/curso-1int46-experimentos

El repositorio tiene los slides (PDF y fuente LaTeX), las prácticas dirigidas, los scripts de R con datos simulados y el código de los experimentos que se corrieron en vivo en clase.

## Semanas

| Semana | Fecha | Tema | Carpeta |
|---|---|---|---|
| 1 | 20 ago | Fundamentos de los experimentos de elección | `semana-01-fundamentos/` |
| 2 | 27 ago | Split-ballot y framing | `semana-02-framing/` |
| 3 | 3 sep | Experimentos de provisión de información | `semana-03-provision-informacion/` |
| 4 | 10 sep | Preguntas sensibles: list y endorsement experiments | `semana-04-list-endorsement/` |
| 5 | 17 sep | Audit y correspondence studies | `semana-05-audit/` |
| 6 | 24 sep | Experimentos de campo digitales: A/B testing por WhatsApp | `semana-06-ab-whatsapp/` |
| 7 | 1 oct | Experimentos con outcome textual: un LLM como instrumento de medición | `semana-07-bot-llm/` |
| 10 | 22 oct | MaxDiff: teoría, diseño, estimación y casos | `semana-10-maxdiff/` |
| 11 | 29 oct | MaxDiff: extensiones | `semana-11-maxdiff-extensiones/` |
| 12-13 | 12 nov | Conjoint: teoría, diseño, estimación y análisis | `semana-12-13-conjoint/` |
| 14 | 19 nov | Cuando el A/B no alcanza: diseños experimentales de las plataformas digitales | `semana-14-plataformas/` |

Las semanas 8 y 9 se dedicaron al primer trabajo grupal. Las guías de los dos trabajos grupales están en `trabajos-grupales/`.

## Qué hay en cada semana

- `slides/`: exposición teórica y, en varias semanas, la discusión del paper de la semana. Cada PDF está junto a su `.tex`.
- `practica-dirigida/` o `codigo/`: guía y script de R con datos simulados. Los archivos `*-ejercicio.R` son versiones con espacios en blanco para practicar.
- `experimento-vivo*/`: la app Shiny (o la página web, en la semana 14) con la que los alumnos participaron en un experimento en clase, el script de análisis y un simulador de respuestas.
- `bot-n8n/` (semanas 6 y 7): los flujos de n8n del bot de WhatsApp, la guía técnica y el script de análisis.

Además:

- `plantillas/`: apps Shiny de MaxDiff y conjoint, con guía paso a paso, para que un grupo arme su propio experimento.
- `bibliografia/`: bibliografía anotada del curso.

## Cómo correr el código

Cada script se corre desde su propia carpeta (por ejemplo, con `setwd()` en esa carpeta). La mayoría instala los paquetes que le faltan. Los datos son simulados y vienen junto al script. En los experimentos en vivo de las semanas 3, 4, 11, 12-13 y 14 también hay datos simulados o un simulador (`simular_ejemplo.R`, `simular-datos-prueba.R`) que genera un archivo de prueba; en la semana 2, el análisis necesita las respuestas descargadas de la hoja.

Los experimentos en vivo guardaban las respuestas en una hoja de Google. En el código, el ID de la hoja, la cuenta de servicio y las URL de Apps Script están reemplazados por textos de ejemplo (`TU_SHEET_ID`, `tu-cuenta@tu-proyecto...`). Para usarlos hay que crear una hoja y una cuenta propias; la guía `semana-02-framing/experimento-vivo/guia-deploy-experimento.pdf` explica cómo. La página Habita (semana 14) funciona sin backend en modo prueba.

## Qué no está

- Las prácticas calificadas y sus soluciones.
- Los papers y libros de las lecturas, por derechos de autor. Las referencias están en `bibliografia/` y en los slides.
- Las respuestas reales de los alumnos en los experimentos en vivo.

## Licencia

Creative Commons Atribución-NoComercial-CompartirIgual 4.0 Internacional (CC BY-NC-SA 4.0). Ver `LICENSE`.

## Cómo citar

```
Mendoza, José (2026). Experimentos de elección en ciencias sociales (1INT46).
Materiales del curso, semestre 2026-2. Facultad de Ciencias Sociales,
Pontificia Universidad Católica del Perú.
```
