# Campos de texto, correo y teléfono

La asignación de type mediante addAttrs sin eliminar el atributo anterior puede concatenar
valores. Ahora se elimina type antes de asignar email/tel, conservando el tipo HTML literal
y la clase shiny-input-text. inputmode y autocomplete mantienen la mejora de teclado.

Corregir el atributo no garantiza el registro reactivo: Shiny 1.10.0 reconoce email, pero
no tel. La dependencia base incluye un adaptador de prioridad inferior que hereda getValue,
subscribe, receiveMessage y los demás métodos del binding de texto. Solo busca campos
email/tel propios no reconocidos por el selector nativo, sin modificarlo ni afectar otros
paquetes. La inscripción es idempotente. Password sigue usando passwordInput.

Se conservan firma pública, namespace, required, readonly, disabled, help, error, catálogo
y autocomplete explícito. Los cuatro tipos se actualizan con updateTextInput. Email tiene
la validación nativa de formato del navegador; el servidor debe validar correo, teléfono
y permisos. No se requieren recursos de Compartido para estos bindings básicos.

## Reproducir

```sh
Rscript -e 'testthat::test_local("racafeForms", stop_on_failure=TRUE)'
Rscript scripts/check_documentation.R
Rscript -e 'rcmdcheck::rcmdcheck("racafeForms", args = "--no-manual", error_on = "warning")'
Rscript -e 'shiny::runApp("racafeForms/inst/examples/text-input-bindings.R", port=3890)'
# Repetir con TEXT_BINDINGS_BS4DASH=1 y otro puerto para bs4Dash.
```

Con el servidor iniciado, desde tests/browser, ejecutar npm ci e instalar Chromium de
Playwright, o indicar CHROMIUM_PATH a un ejecutable existente:

```sh
RACAFE_TEST_URL=http://127.0.0.1:3890 CI=1 CHROMIUM_PATH=/usr/bin/chromium node test-text-input-bindings.cjs
```

El ejemplo tiene moduleUI/moduleServer, dos instancias y racafeForm. Muestra los valores
reactivos, incluida la contraseña ficticia, únicamente para demostrar el binding; no
copie esa salida ni utilice datos sensibles en un entorno consumidor.
