# Bot sem 7 — versión alumno (replicable)

Experimento de framing (encuadre técnico vs encuadre cotidiano
sobre el trade-off inflación-empleo) con **outcome textual**
clasificado por Claude vía API. Este es el stack que vieron en
clase sem 7 del curso 1INT46; esta versión está **sanitizada**
para que puedas replicarla con tus propias cuentas.

## Qué es replicable aquí

- Pipeline técnico completo: form inscripción + bot WhatsApp
  con state machine + clasificación LLM asíncrona + análisis
  estadístico en R.
- Codebook ejecutable (prompt) sobre el experimento inflación-
  empleo. Para TG2 lo puedes adaptar a tu propio tema cambiando
  primes + candidatos + definiciones de dimensiones.
- Pipeline estadístico self-contained: ITT + permutation test
  exacto + ajuste BH + Cohen κ + heterogeneidad.

## Qué necesitas crear antes de empezar

El bot usa 4 servicios externos. Tienes que crearlos a tu
nombre:

| Servicio | Qué es | Qué necesitas obtener |
|---|---|---|
| **n8n local** | Orquestador de workflows en tu Mac | Instalación (`brew install n8n`) + corre `n8n start` |
| **cloudflared** | Tunnel que expone tu n8n a internet | `brew install cloudflared` + corre `cloudflared tunnel --url http://localhost:5678` |
| **Twilio** | WhatsApp Business API | Cuenta Twilio + sender WhatsApp registrado con Meta + 1 template de contacto aprobado |
| **Supabase** | Base de datos Postgres en nube | Proyecto gratis en supabase.com |
| **Anthropic** | API para Claude | Cuenta en console.anthropic.com + 1 API key |

Guarda las credenciales en archivos de texto bajo `~/.n8n/`
con chmod 600, fuera de Dropbox/git. Los archivos esperados
son:

```
~/.n8n/tu-supabase-password.txt        <- DB password + PROJECT_URL + SECRET_KEY
~/.n8n/tu-anthropic-api-key.txt        <- clave sk-ant-...
~/.n8n/tu-twilio-auth-token.txt        <- auth token Twilio (opcional, para scripts)
```

## Setup paso a paso

### 1. Reset del schema SQL en tu proyecto Supabase

```bash
cat supabase-reset-sem7.sql | pbcopy
# -> pegar en Supabase SQL Editor y Run
```

Deja 6 tablas (`participantes_inflacion`, `estado_inflacion`,
`mensajes_inflacion`, `respuestas_inflacion`,
`clasificaciones_inflacion`,
`clasificaciones_humanas_inflacion`) + 1 vista
(`vista_analisis_inflacion`) + 1 participante docente de prueba
(T001).

### 2. Crear credenciales en tu n8n

En n8n UI → Credentials → New, crear tres:

- **Supabase account** (`supabaseApi`): host de tu proyecto +
  service role key.
- **Twilio account** (`twilioApi`): tu Account SID + Auth Token.
- **Anthropic 1INT46 sem7** (`httpHeaderAuth`): header name
  `x-api-key`, value = tu API key de Anthropic.

Anota el **ID** que n8n asigna a cada credencial (16 caracteres
alfanuméricos tipo `aB3cD4eF5gH6iJ7k`).

### 3. Importar los 4 workflows

En n8n UI → Workflows → Import from File, en orden:

```
workflows/10-inscripcion-sem7.json
workflows/11-contacto-inicial-sem7.json
workflows/12-experimento-inflacion.json
workflows/13-clasificacion-llm.json
```

### 4. Reasignar las credenciales en cada workflow

Después de importar, abre cada workflow y busca los nodos que
dicen `REEMPLAZAR_SUPABASE`, `REEMPLAZAR_TWILIO`,
`REEMPLAZAR_ANTHROPIC`. Cambia a los IDs de tus credenciales
reales.

También hay valores literales que sanitizamos:

- **WF 11 "Preparar template"**: el Code node tiene
  `TEMPLATE_INICIAL_SID = 'REEMPLAZAR_META_CONTENT_SID'`.
  Reemplaza con el Content SID de tu template Meta aprobado.
- **WF 11 "Twilio: mandar template"**: tiene en el body un
  parámetro `From = whatsapp:REEMPLAZAR_WHATSAPP_SENDER_E164`.
  Reemplaza con tu número en formato E.164 (ej. `+51987654321`).
- **WF 13 "Preparar prompt + body Claude"**: el Code node
  tiene `PROMPT_PATH = '/REEMPLAZAR_RUTA_ABSOLUTA/...'`.
  Reemplaza con la ruta absoluta de este directorio en tu Mac.

### 5. Activar WF 10 y WF 12

WF 10 (form) y WF 12 (webhook) deben estar activos para que la
inscripción y el bot funcionen. WF 11 (template) y WF 13
(clasificación) son trigger manual: se corren con el botón
Execute en la UI cuando el docente los dispara.

### 6. Levantar tunnel y actualizar webhook Twilio

```bash
cloudflared tunnel --url http://localhost:5678 > /tmp/cf.log 2>&1 &
sleep 5
grep -oE 'https://[a-z0-9-]+\.trycloudflare\.com' /tmp/cf.log | head -1
# -> copia esa URL
```

En Twilio Console → Messaging → Senders → tu sender → Webhook,
poner: `<URL_TUNNEL>/webhook/inflacion-webhook`.

### 7. Generar QR del form

```bash
qrencode -o qr-inscripcion-sem7.png -s 12 \
  "<URL_TUNNEL>/form/inscripcion-sem7-1int46"
open qr-inscripcion-sem7.png
```

### 8. Correr piloto

- Proyecta QR, participantes escanean y se inscriben.
- Dispara WF 11 → les llega template Meta.
- Participantes responden "hola", reciben PRIME según brazo.
- Responden en texto libre, luego edad, luego género.
- Bot cierra.
- Al terminar, dispara WF 13 → Claude clasifica.
- Exporta `vista_analisis_inflacion` como CSV a
  `datos_local/respuestas_sem7.csv`.
- Corre `Rscript analizar_inflacion.R`.

## Qué contiene cada archivo de este paquete

```
bot-ab-n8n-sem7-alumnos/
├── README.md                            <- este archivo
├── guia-tecnica-sem7.md                 <- guía detallada sanitizada
├── guia-tecnica-sem7.html               <- misma guía en HTML
├── alter-demografia.sql                 <- ALTER columnas edad/genero (incluido en schema master)
├── supabase-reset-sem7.sql              <- 6 tablas + 1 vista + T001 docente
├── workflows/
│   ├── 10-inscripcion-sem7.json         <- form + aleatoriza brazo
│   ├── 11-contacto-inicial-sem7.json    <- envía template Meta (manual)
│   ├── 12-experimento-inflacion.json    <- state machine webhook con demografía (18 nodos)
│   └── 13-clasificacion-llm.json        <- clasifica con Claude (manual)
├── prompts/
│   └── prompt-clasificacion-v1.txt      <- codebook ejecutable para Claude
├── analizar_inflacion.R                 <- pipeline R self-contained
├── flujograma-bot-inflacion.html        <- diagramas Mermaid
└── slides-teoria-semana07.pdf           <- deck de la clase
```

## Qué podés adaptar para TG2

- **Primes**: edita `PRIME_A` y `PRIME_B` en el Code node
  "Decidir respuesta" del WF 12 con tu propio framing.
- **Candidatos / pregunta**: idem, están en el mismo Code node.
- **Codebook**: edita `prompts/prompt-clasificacion-v1.txt`
  con tus propias dimensiones de interés (seguir el formato de
  definición conceptual + ejemplos few-shot + reglas de
  decisión + JSON schema).
- **Schema SQL**: si cambias las dimensiones, actualiza la
  tabla `clasificaciones_inflacion` para que las columnas
  matcheen.
- **R script**: actualiza las constantes `DIMENSIONES_PRIMARIAS`
  y `MANIPULATION_CHECKS` para tus dimensiones nuevas.

## Lecturas de referencia

- Stantcheva (2024). *Why Do We Dislike Inflation?* QJE 139(4).
- Haaland, Roth, Wohlfart (2023). *Designing Information
  Provision Experiments.* JEL 61(1).
- Egami, Fong, Grimmer, Roberts, Stewart (2022). *How to Make
  Causal Inferences Using Texts.* Science Advances 8(42).
- Egami, Hinck, Stewart, Wei (2024). *Using LLM Annotations
  for the Social Sciences.* AJPS (cond. accepted).
- Modarressi, Spiess, Venugopal (2025). *Causal Inference on
  Outcomes Learned from Text.* arXiv 2503.00725.
- Gilardi, Alizadeh, Kubli (2023). *ChatGPT outperforms crowd
  workers.* PNAS 120(30).
- Grimmer, Roberts, Stewart (2022). *Text as Data.* Princeton.
- Törnberg (2024). *Best Practices for Text Analysis with
  LLMs.* SSRN.
