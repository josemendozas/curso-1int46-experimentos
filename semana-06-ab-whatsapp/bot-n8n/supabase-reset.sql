-- =============================================================
-- Bot Karlan por WhatsApp - Schema completo Supabase
-- Curso 1INT46 - Bloque IV
--
-- Correr este archivo entero en el SQL Editor de Supabase.
-- Deja las 4 tablas + la vista + un participante de prueba (T001).
--
-- Es idempotente: se puede correr varias veces sin romper nada
-- (usa DROP IF EXISTS al inicio).
-- =============================================================


-- ---- 1. Limpieza total ------------------------------------

DROP VIEW  IF EXISTS vista_analisis CASCADE;
DROP TABLE IF EXISTS outcomes       CASCADE;
DROP TABLE IF EXISTS mensajes       CASCADE;
DROP TABLE IF EXISTS estado         CASCADE;
DROP TABLE IF EXISTS participantes  CASCADE;


-- ---- 2. Tabla participantes -------------------------------
-- brazo es NULLABLE porque el participante entra sin brazo asignado
-- y el bot lo aleatoriza cuando el participante declara la meta.

CREATE TABLE participantes (
    cliente_id            TEXT PRIMARY KEY,
    telefono              TEXT UNIQUE NOT NULL,
    nombre                TEXT,
    meta_ahorro           INTEGER,
    ciudad                TEXT,
    experiencia_bancaria  TEXT,
    brazo                 INTEGER CHECK (brazo IN (0, 1)),
    fecha_inicio          TIMESTAMPTZ NOT NULL DEFAULT NOW()
);


-- ---- 3. Tabla mensajes ------------------------------------

CREATE TABLE mensajes (
    id            BIGSERIAL PRIMARY KEY,
    cliente_id    TEXT NOT NULL REFERENCES participantes(cliente_id),
    direccion     TEXT NOT NULL CHECK (direccion IN ('in', 'out')),
    cuerpo        TEXT NOT NULL,
    twilio_sid    TEXT,
    nodo          TEXT,
    timestamp     TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX idx_mensajes_cliente ON mensajes(cliente_id, timestamp);


-- ---- 4. Tabla estado --------------------------------------

CREATE TABLE estado (
    cliente_id     TEXT PRIMARY KEY REFERENCES participantes(cliente_id),
    nodo           TEXT NOT NULL,
    fecha_ultimo   TIMESTAMPTZ NOT NULL DEFAULT NOW()
);


-- ---- 5. Tabla outcomes ------------------------------------
-- monto_ahorrado es auto-reportado por el participante en el
-- follow-up. deposito_real se calcula automaticamente como
-- 1 si monto >= meta, 0 si menos.

CREATE TABLE outcomes (
    cliente_id      TEXT PRIMARY KEY REFERENCES participantes(cliente_id),
    deposito_real   INTEGER CHECK (deposito_real IN (0, 1)),
    monto_ahorrado  INTEGER,
    completo        INTEGER DEFAULT 0,
    fecha_cierre    TIMESTAMPTZ
);


-- ---- 6. Row Level Security --------------------------------
-- Con RLS habilitado y sin policies definidas, solo el
-- service_role (que usa n8n) puede leer y escribir. Los
-- usuarios con anon key ven todo bloqueado.

ALTER TABLE participantes ENABLE ROW LEVEL SECURITY;
ALTER TABLE mensajes      ENABLE ROW LEVEL SECURITY;
ALTER TABLE estado        ENABLE ROW LEVEL SECURITY;
ALTER TABLE outcomes      ENABLE ROW LEVEL SECURITY;


-- ---- 7. Vista consolidada para el analisis ----------------
-- Devuelve una fila por participante con TODOS los campos
-- (participantes + estado + outcomes). Es lo que R lee.

CREATE VIEW vista_analisis AS
SELECT
    p.cliente_id,
    p.telefono,
    p.brazo,
    CASE WHEN p.brazo = 0 THEN 'A (control)'
         WHEN p.brazo = 1 THEN 'B (tratamiento)'
         ELSE NULL END AS brazo_lbl,
    p.ciudad,
    p.experiencia_bancaria,
    p.meta_ahorro,
    e.nodo,
    e.fecha_ultimo,
    o.deposito_real,
    o.monto_ahorrado,
    o.completo,
    o.fecha_cierre
FROM participantes p
LEFT JOIN estado   e USING (cliente_id)
LEFT JOIN outcomes o USING (cliente_id);


-- ---- 8. Participante de prueba (docente) ------------------

INSERT INTO participantes
    (cliente_id, telefono, nombre, ciudad, experiencia_bancaria)
VALUES
    ('T001', '+51987654321', 'Docente', 'Lima', 'alta');


-- =============================================================
-- Listo. Verificar en Table Editor que aparecen las 4 tablas.
-- Verificar con: SELECT * FROM vista_analisis;
-- Debe devolver una fila con cliente_id='T001'.
-- =============================================================
