# Contrato oficial de archivos individuales

Inspección realizada sobre los seis Excel originales. Los archivos se conservan sin modificaciones en `originales/` y están excluidos de Git.

## Identificación

La hoja `INFORMACION` es la fuente primaria. Contiene `formato`, `repeticion`, `condicion`, `temperatura_inicial_C`, `archivo_historico`, `unidades_esperadas`, `bloques_esperados` y `panos_por_bloque`. El nombre sólo se usa para comprobar consistencia.

## Hojas y dimensiones observadas

Todos los archivos tienen `INFORMACION` (10 × 2), `UNIDADES` (encabezado + 168 registros), `TD1`, `TD2`, `TD3` y `PESOS_FINALES`.

- Frío: agrega `TD4` y `TD5_DIVISION`; `PESOS_FINALES` tiene 672 registros (dos temperaturas × dos tejidos × 168 unidades).
- Control: no incluye TD4 ni división; `PESOS_FINALES` tiene 336 registros (una temperatura × dos tejidos × 168 unidades).
- Repeticiones 1 y 2: históricos con estados `Completo` y `Revisar`.
- Repetición 3: plantilla con estados `Pendiente` y mediciones vacías.

## Identificadores

`{CONDICION}-R{repeticion}-B{bloque con 2 dígitos}-P{posición}`. Ejemplos: `FRIO-R1-B01-P1` y `CONTROL-R3-B01-P1`. No se relacionan tablas por número de fila.

## Mapeo

- `UNIDADES` → `UNIDADES_EXPERIMENTALES`.
- TD1–TD4 → filas de `OBSERVACIONES_GERMINACION` con momento y temperatura derivados de `INFORMACION`.
- `TD5_DIVISION` → `DIVISION_FINAL` y dos observaciones TD5 vinculadas por `unidad_id`, una a 10 °C y otra a 25 °C.
- `PESOS_FINALES` → `BIOMASA`; biomasa fresca, seca y humedad son columnas calculadas sin reemplazar pesos originales.

## Reglas críticas

Control no requiere TD4/TD5. Frío sí los requiere. Un cero se conserva; vacío permanece faltante. `Revisar` y `Pendiente` producen advertencias. Las mediciones dudosas no se corrigen automáticamente.

