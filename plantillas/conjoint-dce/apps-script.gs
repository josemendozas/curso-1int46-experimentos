// =============================================================
// Google Apps Script webhook receiver (Conjoint / DCE)
// Curso 1INT46 - FCCSS PUCP - 2026-2
//
// Este código recibe POST requests desde la app Shiny y guarda
// cada elección en el Google Sheet en formato long: una fila por
// respondiente-tarea-alternativa. El body del POST es un ARRAY de
// objetos (una fila cada uno); iteramos y hacemos appendRow.
//
// Schema flexible: al recibir el primer POST, si la hoja está
// vacía, escribe la cabecera con las keys del primer objeto. Así
// no hay que tocar este archivo aunque cambies los atributos en
// app.R (siempre que cambies antes de la primera respuesta).
//
// Cómo usarlo (ver README.md para detalle):
//   1. Abrir un Google Sheet nuevo, renombrarlo "respuestas".
//   2. Ir a Extensiones > Apps Script.
//   3. Borrar el código por defecto y pegar TODO este archivo.
//   4. Guardar (Ctrl+S). Nombra el proyecto por ejemplo "webhook".
//   5. Click en "Implementar" > "Nueva implementación".
//      Tipo: "Aplicación web".
//      Ejecutar como: Yo (tu cuenta).
//      Quién tiene acceso: Cualquier persona.
//   6. Copiar la URL de la implementación. Pegarla en app.R
//      como valor de WEBHOOK_URL.
// =============================================================

function doPost(e) {
  try {
    // Parsear el JSON que envía Shiny (esperamos un array de objetos)
    var payload = JSON.parse(e.postData.contents);

    // Si por alguna razón llega un objeto suelto, lo envolvemos.
    if (!Array.isArray(payload)) {
      payload = [payload];
    }
    if (payload.length === 0) {
      return jsonResponse({status: "ok", filas: 0});
    }

    // Abrir la primera hoja del Spreadsheet activo
    var hoja = SpreadsheetApp.getActiveSpreadsheet().getSheets()[0];

    // Determinar las columnas a partir de la primera fila recibida.
    var claves = Object.keys(payload[0]);

    // Si la hoja está vacía, escribir cabecera con esas claves.
    if (hoja.getLastRow() === 0) {
      hoja.appendRow(claves);
    } else {
      // Si ya hay cabecera previa, usarla como referencia para no
      // desalinear columnas si el orden de las claves cambió.
      claves = hoja.getRange(1, 1, 1, hoja.getLastColumn())
                   .getValues()[0];
    }

    // Iterar y appendRow por cada objeto del array.
    for (var i = 0; i < payload.length; i++) {
      var obj = payload[i];
      var fila = claves.map(function(k) {
        return (obj[k] === undefined || obj[k] === null) ? "" : obj[k];
      });
      hoja.appendRow(fila);
    }

    return jsonResponse({status: "ok", filas: payload.length});

  } catch (error) {
    return jsonResponse({
      status: "error",
      message: error.toString()
    });
  }
}

function jsonResponse(obj) {
  return ContentService
    .createTextOutput(JSON.stringify(obj))
    .setMimeType(ContentService.MimeType.JSON);
}

// Función de prueba: se puede correr desde el editor de Apps Script
// para verificar que el webhook funciona antes de desplegarlo.
// Simula un respondiente con 2 tareas y 3 alternativas cada una.
function testAppend() {
  var hoja = SpreadsheetApp.getActiveSpreadsheet().getSheets()[0];
  var claves = [
    "id_sesion", "timestamp", "tarea", "alternativa",
    "cobertura_mensual", "copago_por_consulta",
    "red_de_clinicas", "prima_mensual",
    "elegida", "tiempo_tarea_seg",
    "edad", "genero", "educacion", "region"
  ];
  if (hoja.getLastRow() === 0) hoja.appendRow(claves);
  var demo = ["test_id", "2026-08-01 12:00:00", 1, "1",
              "S/ 500,000", "S/ 30", "Rimac + Pacífico", "S/ 300",
              1, 22, 30, "Mujer", "Superior universitaria", "Lima"];
  hoja.appendRow(demo);
}
