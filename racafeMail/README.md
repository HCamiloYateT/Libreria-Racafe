# racafeMail

Preparar, previsualizar y enviar correos corporativos.

[Instalación local y en servidor](../README.md#instalación) · [Dependencias](DESCRIPTION) · [Cambios](NEWS.md)

## Ejemplo

```r
datos <- list(nombre = "Ana", codigo = "012345", vigencia_minutos = 5L)
archivo <- tempfile(fileext = ".html")
racafeMail::racafeMailPreview("otp", datos, archivo)
browseURL(archivo)
```

## Funciones por tarea

| Tarea | Funciones |
| --- | --- |
| Configurar la identidad | `racafeMailConfig()`, `racafeMailFirma()` |
| Generar asunto y HTML o guardar una vista previa | `racafeMailRender()`, `racafeMailPreview()` |
| Enviar por SMTP | `racafeMailEnviar()` |
| Enviar con una plantilla predefinida | `racafeMailInvitacion()`, `racafeMailOTP()`, `racafeMailNotificacion()`, `racafeMailConfirmacion()` |

## Uso y configuración

La vista previa usa los recursos incluidos y no envía correo. Para SMTP configure `RACAFE_MAIL_FROM` y `RACAFE_MAIL_CRED`. **`RACAFE_MAIL_TEST_MODE` añade un aviso y permite el envío real.** Use destinatarios de prueba autorizados.

| Plantilla | Datos |
| --- | --- |
| `otp` | nombre, codigo como texto, vigencia_minutos |
| `invitacion` | nombre, enlace, vencimiento y documentos opcionales |
| `notificacion` | nombre, mensaje |
| `confirmacion` | nombre, detalle, fecha |
| `asignacion_crm` | tipo (Nueva tarea o Nueva nota), titulo, creador, fecha, responsable, vencimiento, prioridad, descripcion y aplicacion opcional |
| `personalizado` | asunto, preencabezado, bloques y categoria opcional |

Consulte los [ejemplos incluidos](inst/examples/) antes de integrar el transporte.

Consulte la referencia completa con `help(package = "racafeMail")`.
