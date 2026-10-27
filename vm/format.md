# Formato de bytecode (TP5, 2026)

Las VM Haskell y C ejecutan el mismo archivo `.bc`: palabras de 32 bits sin signo en little-endian, sin encabezado.  El archivo debe ser no vacío y su longitud debe ser múltiplo de cuatro bytes.  Los opcodes y operandos ocupan una palabra cada uno.  Los desplazamientos y longitudes cuentan palabras, no bytes.

| Instrucción | Opcode | Operandos |
|---|---:|---|
| RETURN | 1 | Ninguno |
| CONST | 2 | Natural |
| ACCESS | 3 | Índice de de Bruijn, desde cero |
| FUNCTION | 4 | Longitud y cuerpo, incluido RETURN |
| CALL | 5 | Ninguno |
| ADD | 6 | Ninguno |
| SUB | 7 | Ninguno |
| FIX | 9 | Ninguno |
| STOP | 10 | Ninguno |
| SHIFT | 11 | Ninguno |
| DROP | 12 | Ninguno |
| PRINT | 13 | Puntos de código Unicode terminados en 0 |
| PRINTN | 14 | Ninguno |
| JUMP | 15 | Desplazamiento hacia adelante |
| IFZ | 16 | Desplazamiento hacia adelante |
| PAIR | 17 | Ninguno |
| FST | 18 | Ninguno |
| SND | 19 | Ninguno |
| UNIT | 20 | Ninguno |

El código 8 queda reservado.  El 0 sólo termina una cadena; no es una instrucción.  Las cadenas no pueden contener U+0000.  Las constantes y resultados aritméticos deben caber en 32 bits sin signo; se reporta un error si exceden ese rango.  SUB trunca en cero.

## Pila y entorno

La cima de la pila se escribe a la izquierda.  ACCESS apila una variable sin quitarla del entorno.  SHIFT consume el valor de la cima y lo agrega al principio del entorno; DROP descarta el primer valor del entorno sin tocar la pila.  UNIT apila el valor unitario, que ocupa una posición aunque no tenga payload.

PAIR transforma `v2 : v1 : s` en `(v1,v2) : s`.  FST y SND reemplazan el par por su componente.  Todos los valores son inmutables; al copiar un par en C se comparte la celda del heap.

## Funciones y recursión

FUNCTION captura el entorno actual y el comienzo del cuerpo; avanza por su longitud para continuar después de éste.  CALL encuentra `argumento : clausura : s`, guarda `(entorno, código restante)` como dirección de retorno y ejecuta el cuerpo con el argumento delante del entorno capturado.  RETURN encuentra `resultado : dirección de retorno : s`, restaura código y entorno, y deja `resultado : s`.

FIX transforma `(ef,cf)` en `(efix,cf)`, donde `efix = (efix,cf) : ef`.  Debe extender el entorno capturado `ef`, que puede ser distinto del entorno actual.  Al llamar, el argumento queda en el índice 0 y la función recursiva en el 1.

## Condicionales

IFZ consume la condición.  Si vale cero, continúa inmediatamente; si no, salta el desplazamiento indicado.  JUMP siempre salta.  Ambos cuentan desde la palabra posterior al operando.

Si la rama cero contiene T palabras y la otra M, la disposición es la siguiente:

```text
IFZ, T+2, <rama cero>, JUMP, M, <rama no cero>, <continuación>
```

Ejemplo: `ifz 0 then 7 else 9`, seguido de impresión y parada:

```text
2, 0, 16, 4, 2, 7, 15, 2, 2, 9, 14, 10
```

Imprime `7` y un salto de línea.

## Impresión y módulos

PRINT escribe la cadena sin salto de línea.  PRINTN conserva el natural de la cima y lo imprime seguido de un salto de línea.  STOP detiene la máquina sin imprimir automáticamente su resultado.

El compilador recibe el `RTm` cerrado de `Runtime.lower`, compila cada declaración una sola vez y termina el módulo en `UNIT; STOP`, con los DROP que correspondan a la letificación.  El módulo vacío se representa exactamente por `[20,10]`.

El bytecode se supone generado a partir de programas bien tipados.  No se exige validar archivos arbitrarios.  La VM C usa `mmap` y lectura directa como `uint32_t`; por eso comprueba que la plataforma sea little-endian.
