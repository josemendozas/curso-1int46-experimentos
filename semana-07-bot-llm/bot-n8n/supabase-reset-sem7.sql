-- =============================================================
-- Bot experimento inflacion-empleo por WhatsApp
-- Curso 1INT46 - Bloque IV - Semana 7
--
-- Correr este archivo entero en el SQL Editor de Supabase
-- (mismo proyecto que semana 6: TU_SUPABASE_PROJECT_REF).
--
-- Deja 6 tablas + 1 vista + un participante de prueba (T001).
--
-- IMPORTANTE: NO toca las tablas de semana 6 (participantes,
-- estado, mensajes, outcomes). Esas conservan los datos reales
-- del piloto Karlan y conviven con las nuevas de semana 7.
--
-- Es idempotente: se puede correr varias veces sin romper nada
-- (usa DROP IF EXISTS al inicio para las tablas de sem 7).
-- =============================================================


-- ---- 1. Limpieza selectiva (solo tablas sem 7) ------------

DROP VIEW  IF EXISTS vista_analisis_inflacion         CASCADE;
DROP TABLE IF EXISTS clasificaciones_humanas_inflacion CASCADE;
DROP TABLE IF EXISTS clasificaciones_inflacion         CASCADE;
DROP TABLE IF EXISTS respuestas_inflacion              CASCADE;
DROP TABLE IF EXISTS mensajes_inflacion                CASCADE;
DROP TABLE IF EXISTS estado_inflacion                  CASCADE;
DROP TABLE IF EXISTS participantes_inflacion           CASCADE;


-- ---- 2. Tabla participantes_inflacion ---------------------
-- brazo se asigna EN LA INSCRIPCION (workflow 10), antes de
-- cualquier interaccion por WhatsApp. Por eso es NOT NULL.
-- 0 = brazo A (encuadre inflacion-dano)
-- 1 = brazo B (encuadre desempleo-dano)

CREATE TABLE participantes_inflacion (
    cliente_id    TEXT PRIMARY KEY,
    telefono      TEXT UNIQUE NOT NULL,
    nombre        TEXT,
    carrera       TEXT,
    brazo         INTEGER NOT NULL CHECK (brazo IN (0, 1)),
    edad          INTEGER,
    genero        TEXT,
    fecha_inicio  TIMESTAMPTZ NOT NULL DEFAULT NOW()
);


-- ---- 3. Tabla estado_inflacion ----------------------------
-- Nodos posibles del state machine:
--   pendiente_template     Inscrito pero template Meta no enviado aun
--   esperando_apertura     Template enviado, esperando primer "hola"
--   esperando_respuesta    Prime + candidatos enviados, esperando texto
--   completo               Experimento cerrado para este participante

CREATE TABLE estado_inflacion (
    cliente_id    TEXT PRIMARY KEY REFERENCES participantes_inflacion(cliente_id),
    nodo          TEXT NOT NULL,
    fecha_ultimo  TIMESTAMPTZ NOT NULL DEFAULT NOW()
);


-- ---- 4. Tabla mensajes_inflacion --------------------------
-- Log auditable completo de cada mensaje entrante y saliente.
-- Permite reconstruir la conversacion de cada participante.

CREATE TABLE mensajes_inflacion (
    id            BIGSERIAL PRIMARY KEY,
    cliente_id    TEXT NOT NULL REFERENCES participantes_inflacion(cliente_id),
    direccion     TEXT NOT NULL CHECK (direccion IN ('in', 'out')),
    cuerpo        TEXT NOT NULL,
    twilio_sid    TEXT,
    nodo          TEXT,
    timestamp     TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX idx_mensajes_inflacion_cliente ON mensajes_inflacion(cliente_id, timestamp);


-- ---- 5. Tabla respuestas_inflacion ------------------------
-- EL OUTCOME DEL EXPERIMENTO: una fila por participante que
-- completo. texto_libre es la respuesta tal cual la escribio
-- el alumno (sin ampliacion, sin re-pregunta).
--
-- Metadatos de proceso: longitud en chars y palabras.
-- Son outcomes bruto que no dependen de la clasificacion LLM
-- (robustos para analisis).

CREATE TABLE respuestas_inflacion (
    cliente_id             TEXT PRIMARY KEY REFERENCES participantes_inflacion(cliente_id),
    texto_libre            TEXT NOT NULL,
    longitud_chars         INTEGER,
    longitud_palabras      INTEGER,
    fecha_recepcion        TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    clasificado            BOOLEAN NOT NULL DEFAULT FALSE
);


-- ---- 6. Tabla clasificaciones_inflacion -------------------
-- Output del LLM. Clave compuesta (cliente_id, prompt_version)
-- permite correr multiples versiones del prompt sobre el mismo
-- texto sin pisar la anterior (sensibilidad, iteracion).
--
-- Dimensiones (ver prompt-clasificacion-v1.txt):
--   D1 eleccion: a quien apoya el participante
--   D2 marco_*  : marcos argumentativos (multi-label booleano)
--   D3 reconoce_tradeoff
--   D4 menciona_* : manipulation checks por brazo

CREATE TABLE clasificaciones_inflacion (
    cliente_id                   TEXT NOT NULL REFERENCES respuestas_inflacion(cliente_id),
    prompt_version               TEXT NOT NULL,
    modelo_version               TEXT NOT NULL,
    eleccion                     TEXT CHECK (eleccion IN ('A', 'B', 'ninguno', 'ambos_critica')),
    marco_macro_tecnico          BOOLEAN,
    marco_social_moral           BOOLEAN,
    marco_historico_cultural     BOOLEAN,
    marco_pragmatico_coyuntura   BOOLEAN,
    reconoce_tradeoff            BOOLEAN,
    menciona_poder_compra        BOOLEAN,
    menciona_dignidad_empleo     BOOLEAN,
    razonamiento                 TEXT,
    fecha_clasificacion          TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    PRIMARY KEY (cliente_id, prompt_version)
);


-- ---- 7. Tabla clasificaciones_humanas_inflacion -----------
-- Gold standard para calcular Cohen's kappa LLM vs humano.
-- Cada codificador (jose, asistente) codifica el mismo subset.
-- Con n=12 se codifica el 100%. Con n>50 se puede codificar
-- solo un ~25%.

CREATE TABLE clasificaciones_humanas_inflacion (
    cliente_id                   TEXT NOT NULL REFERENCES respuestas_inflacion(cliente_id),
    codificador                  TEXT NOT NULL,
    eleccion                     TEXT CHECK (eleccion IN ('A', 'B', 'ninguno', 'ambos_critica')),
    marco_macro_tecnico          BOOLEAN,
    marco_social_moral           BOOLEAN,
    marco_historico_cultural     BOOLEAN,
    marco_pragmatico_coyuntura   BOOLEAN,
    reconoce_tradeoff            BOOLEAN,
    menciona_poder_compra        BOOLEAN,
    menciona_dignidad_empleo     BOOLEAN,
    fecha                        TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    PRIMARY KEY (cliente_id, codificador)
);


-- ---- 8. Row Level Security --------------------------------
-- Igual que sem 6: RLS habilitado, sin policies definidas.
-- Solo el service_role (n8n) puede leer y escribir.

ALTER TABLE participantes_inflacion            ENABLE ROW LEVEL SECURITY;
ALTER TABLE estado_inflacion                   ENABLE ROW LEVEL SECURITY;
ALTER TABLE mensajes_inflacion                 ENABLE ROW LEVEL SECURITY;
ALTER TABLE respuestas_inflacion               ENABLE ROW LEVEL SECURITY;
ALTER TABLE clasificaciones_inflacion          ENABLE ROW LEVEL SECURITY;
ALTER TABLE clasificaciones_humanas_inflacion  ENABLE ROW LEVEL SECURITY;


-- ---- 9. Vista consolidada para el analisis ----------------
-- Devuelve una fila por participante con TODOS los campos
-- de las 5 tablas joined (participantes + estado + respuestas +
-- clasificacion LLM + metadatos).
--
-- Es lo que lee analizar_inflacion.R.
--
-- Si un participante no completo, los campos de respuestas y
-- clasificaciones vienen NULL (LEFT JOIN).

CREATE VIEW vista_analisis_inflacion AS
SELECT
    p.cliente_id,
    p.telefono,
    p.nombre,
    p.carrera,
    p.brazo,
    CASE WHEN p.brazo = 0 THEN 'A (inflación-daño)'
         WHEN p.brazo = 1 THEN 'B (desempleo-daño)'
         ELSE NULL END AS brazo_lbl,
    p.edad,
    p.genero,
    r.texto_libre,
    r.longitud_chars,
    r.longitud_palabras,
    r.fecha_recepcion,
    r.clasificado,
    c.prompt_version,
    c.modelo_version,
    c.eleccion,
    c.marco_macro_tecnico,
    c.marco_social_moral,
    c.marco_historico_cultural,
    c.marco_pragmatico_coyuntura,
    c.reconoce_tradeoff,
    c.menciona_poder_compra,
    c.menciona_dignidad_empleo,
    c.razonamiento,
    e.nodo,
    e.fecha_ultimo
FROM participantes_inflacion p
LEFT JOIN respuestas_inflacion    r USING (cliente_id)
LEFT JOIN clasificaciones_inflacion c USING (cliente_id)
LEFT JOIN estado_inflacion         e USING (cliente_id);


-- ---- 10. Participante de prueba (docente) -----------------
-- T001 = docente de prueba. Se asigna al brazo
-- A para que al testear el workflow se vea el prime completo.

INSERT INTO participantes_inflacion
    (cliente_id, telefono, nombre, carrera, brazo, edad, genero)
VALUES
    ('T001', 'TU_TELEFONO_DOCENTE', 'TU_NOMBRE_DOCENTE', 'docente', 0, 40, 'hombre');

INSERT INTO estado_inflacion (cliente_id, nodo)
VALUES ('T001', 'pendiente_template');


-- =============================================================
-- Listo. Verificar en Table Editor que aparecen las 6 tablas
-- nuevas (participantes_inflacion, estado_inflacion,
-- mensajes_inflacion, respuestas_inflacion,
-- clasificaciones_inflacion, clasificaciones_humanas_inflacion)
-- y 1 vista (vista_analisis_inflacion).
--
-- Verificar con:
--   SELECT * FROM vista_analisis_inflacion;
-- Debe devolver una fila con cliente_id='T001', brazo=0.
--
-- Las tablas de semana 6 (participantes, estado, mensajes,
-- outcomes, vista_analisis) siguen intactas con los datos del
-- piloto Karlan. Ambos experimentos conviven en el mismo
-- proyecto Supabase sin interferirse.
-- =============================================================
