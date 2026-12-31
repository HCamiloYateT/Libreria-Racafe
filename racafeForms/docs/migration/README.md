# Migración representativa de interfaces manuales

Compare [before.R](before.R) y [after.R](after.R) con datos ficticios.

## Aplicación al caso de referencia

1. En la UI principal, cargar una copia controlada de Compartido con `racafeSharedAssets(path, version = "1.1.0")` si coincide con su archivo `ASSETS_VERSION`.
2. Reemplazar el bloque exterior de creación por `racafePanel()` y los pares de datos por `racafeInfoGrid()`.
3. Usar `racafeInputReadOnly(copyable = TRUE)` para el enlace ya producido por la aplicación.
4. Para el QR PNG ya producido por la aplicación, usar `racafeCopyImage(session, "qr", imagen_png)`;
   observar `input$qr_copy_result$success` antes de afirmar que se copió.
5. Mostrar correo o QR con `shiny::showModal(racafeModal(..., size = "subventana4"))`;
   el tamaño se define por parámetro, no se inspecciona el contenido.
6. Conservar `output$archivo <- shiny::downloadHandler(...)`; `racafeButtonDownload()` se conecta al mismo ID.
7. En consultas, componer indicadores con `racafeMetricGrid()` y las acciones con `racafeActionBar()`.

SMTP, FastAPI, SQL, evidencias, credenciales, tokens, firma y reglas jurídicas siguen
siendo responsabilidad de Firma Digital. Este cambio no modifica esa aplicación.
