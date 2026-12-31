# Novedades

Este paquete sigue **Semantic Versioning (SemVer)**: `MAJOR.MINOR.PATCH`.

## 2.0.0

- Cambio incompatible de seguridad. `PushInicial(url)` solo muestra una vista previa. Para publicar, indique `archivos` y `confirmar = TRUE` desde una carpeta nueva y use un remoto vacío. Los repositorios existentes se administran con Git.

## 1.2.0 - 2026-12-30

### Added
- `ActualizarPaquetes()` instala desde GitHub solo los paquetes Racafé con cambios, incluido `racafeModulos`.

## 1.1.0 - 2026-12-28

### Added
- `DigitoVerificacion()` calcula el dígito de verificación de un NIT.

### Fixed
- `EsEmail()` rechaza puntos seguidos o al borde y dominios con guiones al borde, como `a@b..com`.
- `EsNumTelefono()` acepta el indicativo de Colombia y rechaza números con letras.

## 1.0.0 - 2026-03-25

### Added
- Publicación inicial del paquete dentro del monorepo Racafe.
