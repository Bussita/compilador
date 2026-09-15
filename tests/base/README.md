# Tests del lenguaje base

Todo lo que se escribe con la sintaxis base del lenguaje. Es la carpeta que
corre siempre, desde el día cero, con el compilador sin modificar.

## `good/` — numeración por tema

| Rango | Tema |
|-------|------|
| 0xx   | básicos y aritmética: declaraciones, print, sumas, resta truncada |
| 1xx   | funciones: lambdas, letfun, aplicación parcial, orden superior |
| 2xx   | recursión: fix, let rec y variantes (207 no se corre: diverge) |
| 3xx   | orden de evaluación y efectos: CBV, prints, ramas del ifz |
| 4xx   | azúcar: multibinders, variantes de escritura, resugarado |
| 5xx   | binding: shadowing, toplevels encadenados |
| 6xx   | programas completos: algoritmos enteros que combinan todo lo anterior y hacen de stress (gcd, fibonacci, ackermann, la familia de "listas" 611-616) |
| 7xx   | apuntados a optimizaciones: inlining, folding, dead code, efectos |
| 8xx   | apuntados a bytecode |
| 9xx   | apuntados a closure conversion / backend C |

Los 0xx–5xx son tests chicos que apuntan a una cosa específica cada uno;
ante una regresión, el nombre y el comentario dicen qué se rompió. Los 6xx
son programas grandes: fallan más "en bloque", pero ejercitan combinaciones
que los tests chicos no alcanzan.

Los 7xx, 8xx y 9xx existen por los módulos posteriores del compilador, pero
son programas de sintaxis base: corren siempre bajo `--eval` (su `.out` es
la semántica de referencia) y además se verifican con el backend nuevo
cuando se activa en `BACKENDS`.

## `fail/`

Programas que el compilador debe **rechazar**: errores de tipo, formas
inválidas del let rec, la anotación top-level obligatoria,
variables no ligadas, aplicaciones de print sin parentizar.
Ninguno lleva `.out`.
