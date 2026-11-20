// Backend de la página Habita (sem 14): guarda respuestas en la pestaña
// plataformas_s14 del Sheet Experimento_1 y entrega datos al panel en vivo.
// Se publica una vez: Implementar > Nueva implementación > Aplicación web,
// "Ejecutar como: yo", "Quién tiene acceso: cualquier persona".

const SHEET_ID = "TU_SHEET_ID";
const PESTANA = "plataformas_s14";
const COLUMNAS = ["timestamp", "session_id", "busqueda", "posicion", "equipo", "alquiler", "distrito",
                  "metraje", "antiguedad", "transporte", "elegido", "clic_tour", "tiempo_seg",
                  "franja", "urgencia", "retraso_ms", "facilidad", "alerta_texto", "alerta_si", "favorito", "holdout"];

function hoja() {
  const h = SpreadsheetApp.openById(SHEET_ID).getSheetByName(PESTANA);
  const cab = h.getRange(1, 1, 1, COLUMNAS.length).getValues()[0];
  if (cab.join() !== COLUMNAS.join()) h.getRange(1, 1, 1, COLUMNAS.length).setValues([COLUMNAS]);
  return h;
}

// Guarda: recibe una lista de filas (una por aviso mostrado)
function doPost(e) {
  const lock = LockService.getScriptLock();
  lock.waitLock(20000);                       // evita que dos envíos se pisen
  try {
    const h = hoja();
    const valores = JSON.parse(e.postData.contents).map(f => COLUMNAS.map(c => f[c] === undefined ? "" : f[c]));
    h.getRange(h.getLastRow() + 1, 1, valores.length, COLUMNAS.length).setValues(valores);
    return ContentService.createTextOutput("ok");
  } finally {
    lock.releaseLock();
  }
}

// Lee: ?q=bandit devuelve personas y "sí" por texto de alerta; sin q devuelve
// una fila por búsqueda (el aviso elegido) para el panel en vivo
function doGet(e) {
  const datos = hoja().getDataRange().getValues().slice(1)
    .map(r => Object.fromEntries(COLUMNAS.map((c, k) => [c, r[k]])));
  let salida;
  if (e.parameter.q === "bandit") {
    salida = {};
    datos.filter(d => d.busqueda == 1 && d.posicion == 1 && d.alerta_texto !== "").forEach(d => {
      const k = d.alerta_texto; salida[k] = salida[k] || { n: 0, si: 0 };
      salida[k].n += 1; salida[k].si += Number(d.alerta_si);
    });
  } else {
    salida = datos.filter(d => d.elegido == 1 || d.clic_tour == 1);
  }
  return ContentService.createTextOutput(JSON.stringify(salida)).setMimeType(ContentService.MimeType.JSON);
}
