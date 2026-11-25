# Compiladores

Código para la materia Compiladores 2026 de [LCC](https://dcc.fceia.unr.edu.ar), [FCEIA](https://www.fceia.unr.edu.ar), [UNR](https://www.unr.edu.ar).

## Compilar el compilador
Para compilar el compilador pueden ejecutar `make build`; o directamente, `cabal build`. Son equivalentes.

## Ejecutar el compilador

Para correr el compilador, deberán ejecutar:
```code
cabal run -- compiladores2026 tests/base/good/310-print-en-let.fd4
```

Por defecto, el compilador ejecutará en modo "evaluador", es decir, computando el valor esperado del programa y mostrando
los efectos laterales (es decir, los *prints*) por pantalla.

Durante el cuatrimestre, iremos agregando nuevas opciones de compilación que identificaremos con una "bandera". Por ejemplo,
pueden correr el compilador en modo "chequeo de tipos" de la siguiente forma:

```code
cabal run -- compiladores2026 -t tests/base/good/310-print-en-let.fd4
```
Esta bandera le indica al compilador que **solamente** corra el *typechecker* del compilador, y luego
imprime el programa que se pasó como argumento utilizando el módulo de *pretty-printing*.

## Tests

Para poner a prueba el compilador utilizaremos una técnica denomidada _Test de Caja Negra_. Es
decir, trataremos al compilador como una función de la cual desconocemos su implementación y
simplemente compararemos el resultado que obtenemos al compilar un programa FD4 con el resultado
esperado. Si el resultado es el que esperamos, el compilador ha superado esa prueba, y sino lo ha
fallado.

### ¿Cómo correr los tests?
Para correr los tests, primero debemos asegurarnos de tener compilada la última versión de nuestro
compilador. Pueden hacerlo llamando a `cabal build`. Luego, bastará con llamar a `make test`.

```code
make test

OK	EVAL	tests/base/good/001-let-toplevel.fd4
OK	EVAL	tests/base/good/002-print-basico.fd4
OK	EVAL	tests/base/good/004-resta-truncada.fd4
...
OK	ERR	tests/base/fail/004-let-sin-anotacion.fd4
OK	ERR	tests/base/fail/005-variable-no-ligada.fd4
---------------------------------
             Todo OK             
---------------------------------
```

Notar que si la versión del compilador no cambió, al volver al correr los tests los mismos no se
ejecutarán:

```code
make test

---------------------------------
             Todo OK             
---------------------------------

```
### ¿Cómo elegir qué tests correr?
Los tests viven en `tests/<carpeta>/{good,fail}`: los `good/` son programas correctos cuya salida se
compara contra un `.out` dorado, y los `fail/` son programas inválidos que el compilador debe rechazar.
Casi todos están en `tests/base` y corren siempre; las carpetas separadas son solo para tests que
requieren sintaxis que la base no parsea (como `tests/tp1`, de las tuplas y el tipo unit
del TP1). Las convenciones completas están en [tests/README.md](tests/README.md).

En las primeras líneas de `testing.mk` hay dos variables:

- `TESTDIRS`: qué carpetas de tests correr. Al inicio, solo `tests/base`; una carpeta nueva se
descomenta al implementar la extensión de sintaxis correspondiente.
- `BACKENDS`: con qué evaluadores/backends verificar los tests (al inicio, solo `eval`; después se
suman `cek`, `bc`, y demás banderas del compilador a medida que avancen las prácticas).

Ambas se pueden pisar desde la línea de comandos sin editar el archivo:

```code
make -f testing.mk TESTDIRS="tests/base tests/tp1" BACKENDS="eval cek" test_all
```


## Entorno interactivo con GHCi

Durante la etapa de desarrollo, pueden usar el mismo entorno interactivo de GHCi para ejecutar el módulo que
están desarrollando de manera aislada. Puede resultar útil para *debuggear*.
```code
cabal exec ghci -- -isrc src/Parse.hs
```

La bandera `-isrc` es necesaria para indicarle a GHCi que los archivos que importa el módulo que
estamos cargando deben ser buscados dentro de la carpeta `src/`.

Alternativamente, pueden inicializar GHCi:

```code
cabal exec ghci
```

Y luego cargar el archivo deseado desde allí:

```code
ghci> :cd src/
ghci> :load Parse.hs
[1 of 3] Compiling Common           ( Common.hs, interpreted )
[2 of 3] Compiling Lang             ( Lang.hs, interpreted )
[3 of 3] Compiling Parse            ( Parse.hs, interpreted )
Ok, three modules loaded.
```

Notar que de esta forma también es necesario corregir el PATH de los archivos para no tener
problemas con las dependencias.

## Entregas y CI
En cada entrega se trabajará sobre una branch nueva. Una vez que todos los tests que corresponden
a la entrega pasen de manera local se deberán hacer los commits con los cambios, agregar el tag
solicitado, pushear todo y crear una _merge request_ a la branch `main`. Así GitLab se encargará
de ejecutar los tests que corresponden automáticamente. Sólo en caso de que todos los tests pasen
estará habilitada para mergear la MR. Más info en [CI.md](CI.md).

## Soporte para conversión de clausuras (TP6)

`IR.hs` define la representación tipada; `C.hs` genera C11.  `runtime.h`
comparte las representaciones y la convención de llamadas con `runtime.c`.
Los argumentos y resultados de funciones, las capturas y los campos de
pares usan `fd4_value`; los locales pueden tener representaciones concretas.
El soporte contempla pares, `Unit` y valores polimórficos.

El TP consiste en completar `runCC :: Module -> IrDecls` en
`ClosureConvert.hs` y agregar el modo `--cc`, siguiendo el apunte.  La
entrada es el módulo tipado; las declaraciones globales se conservan.
El modo debe escribir el archivo `.c` junto al fuente sin evaluar el programa.
La conversión se implementa sobre las extensiones de TP1 y TP2 que cada grupo
ya incorporó a su compilador.

Los tests del backend C usan el runtime provisto y requieren un compilador
C11 y Boehm GC.  `pkg-config` resuelve sus opciones cuando está disponible;
en otro caso se usa `-lgc` y las rutas de inclusión del sistema.

```sh
make -f testing.mk TESTDIRS="tests/base tests/tp1 tests/tp2" BACKENDS="eval cc" test_all
```

El CI ya asocia `entrega/tp6` con el backend `cc`.
