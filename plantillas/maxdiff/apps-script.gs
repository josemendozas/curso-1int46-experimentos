// =============================================================
// Google Apps Script webhook receiver - MaxDiff
// Curso 1INT46 - FCCSS PUCP - 2026-2
//
// Este código recibe POST requests desde la app Shiny y guarda
// las respuestas en el Google Sheet. El body es un array de
// objetos: uno por tarea del mismo respondiente. El script
// itera sobre el array y hace appendRow por cada elemento.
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
//
// Nota: K_POR_TAREA debe coincidir entre app.R y este script.
//       Si cambias K en app.R, ajusta K_POR_TAREA aquí también.
// =============================================================

var K_POR_TAREA = 4;

function doPost(e) {
  try {
    // Parsear el JSON que envía Shiny. Puede ser un array (varias
    // tareas del mismo respondiente) o un objeto suelto.
    var payload = JSON.parse(e.postData.contents);
    var registros = Array.isArray(payload) ? payload : [payload];

    // Abrir la primera hoja del Spreadsheet activo
    var hoja = SpreadsheetApp.getActiveSpreadsheet().getSheets()[0];

    // Si la hoja está vacía, escribir cabecera. El orden de columnas es
    // el mismo del experimento en vivo del curso, para poder usar el
    // script de análisis de la semana 11 sin cambios.
    if (hoja.getLastRow() === 0) {
      var cabecera = ["timestamp", "session_id", "tarea",
                      "elegido_mejor", "elegido_peor", "tiempo_tarea_seg",
                      "edad", "genero", "educacion", "region",
                      "imprescindibles"];
      for (var i = 1; i <= K_POR_TAREA; i++) {
        cabecera.push("item_" + i);
      }
      hoja.appendRow(cabecera);
    }

    // Escribir una fila por cada tarea del respondiente
    for (var r = 0; r < registros.length; r++) {
      var d = registros[r];
      var fila = [
        d.timestamp, d.session_id, d.tarea,
        d.elegido_mejor, d.elegido_peor, d.tiempo_tarea_seg,
        d.edad, d.genero, d.educacion, d.region,
        d.imprescindibles
      ];
      for (var j = 1; j <= K_POR_TAREA; j++) {
        fila.push(d["item_" + j]);
      }
      hoja.appendRow(fila);
    }

    return ContentService
      .createTextOutput(JSON.stringify({status: "ok",
                                        filas: registros.length}))
      .setMimeType(ContentService.MimeType.JSON);

  } catch (error) {
    return ContentService
      .createTextOutput(JSON.stringify({
        status: "error",
        message: error.toString()
      }))
      .setMimeType(ContentService.MimeType.JSON);
  }
}

// Función de prueba: se puede correr desde el editor de Apps Script
// para verificar que el webhook funciona antes de desplegarlo.
function testAppend() {
  var hoja = SpreadsheetApp.getActiveSpreadsheet().getSheets()[0];
  hoja.appendRow([
    "2026-08-01 12:00:00", "test_id", 1,
    "Rapidez de atención", "App móvil funcional", 18,
    30, "Mujer", "Superior universitaria", "Lima",
    "Rapidez de atención | Bajas comisiones",
    "Rapidez de atención", "Personal capacitado",
    "Bajas comisiones", "App móvil funcional"
  ]);
}
