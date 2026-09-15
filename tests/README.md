# Tests

```
tests/
├── base/    todo lo que se escribe con la sintaxis base — corre SIEMPRE
├── tp1/     tuplas y unit (TP1) — sintaxis nueva: `*`, `(t1, t2)`, `fst`, `snd`, `Unit`, `()`
├── tp1-opcional/  sinónimos de tipos (ejercicio opcional del TP1) — sintaxis nueva: `type`
└── tp2/     inferencia de tipos H-M (TP2) — sintaxis nueva: anotaciones opcionales
    ├── good/  programas correctos, comparados contra su .fd4.out
    └── fail/  programas inválidos: el compilador DEBE rechazarlos
```

El criterio de separación es la **sintaxis**: una carpeta propia solo para
tests que la base no puede ni parsear, asociada al TP que introduce esa
sintaxis (hoy `tp1` y `tp1-opcional`; a futuro, extensiones como la
inferencia de tipos). Todo lo demás vive en `base/`, incluidos
los tests apuntados a módulos posteriores del compilador (optimizaciones,
bytecode, closure conversion): como parsean y evalúan con la base, corren
desde el día cero bajo `--eval`, y una regresión se ve cuando se introduce,
no meses después en otra entrega. El rango de numeración indica a qué módulo
apunta cada test (ver `base/README.md`).

Qué se chequea se controla en `testing.mk`:

- `TESTDIRS`: qué carpetas corren (se agrega una al implementar su sintaxis).
- `BACKENDS`: con qué evaluadores/backends se verifica cada `good/` (se
  agrega uno al completar la entrega correspondiente: `cek`, `bc`, `cc`...).

## Convenciones

- Nombre: `NNN-descripcion.fd4`. La centena agrupa por tema (ver
  `base/README.md`) y adentro se numera consecutivo desde x01, sin huecos.
- **Todo test lleva un comentario** al principio: qué cubre, qué regresión
  evita y, si hace falta, cómo se corre. Ver
  `base/good/207-divergente.fd4` como ejemplo del formato.
- Los `good/` llevan un `.fd4.out` dorado con la salida esperada de
  `--eval`; todos los demás backends deben coincidir con ella.
- Los `fail/` no llevan `.out`: solo se exige `--typecheck` con exit ≠ 0.
  El texto del mensaje es de cada implementación (pero que sea un error con
  posición, no un crash de Haskell).

## Correr y aceptar

```sh
make test                                        # carpetas/backends activos
make -f testing.mk BACKENDS="eval cek" test_all  # elegir backends
make -f testing.mk tests/base/good/606-gcd.fd4.accept   # regenerar UN .out
```

Para agregar un test: escribir el `.fd4` (con su comentario), correr el
`accept` de ese archivo para generar el `.out`, y **revisar a mano** que la
salida sea la esperada antes de commitear.
