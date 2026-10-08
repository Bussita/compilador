# La Macchina en C

Esta VM ejecuta el formato descrito en [format.md](format.md).  La entrega TP5 requiere esta VM y la VM Haskell; ambas ejecutan el mismo archivo `.bc`.

Se necesitan un compilador C, `pkg-config` y Boehm GC (`libgc-dev` en Debian/Ubuntu; `bdw-gc` en Homebrew).  Para compilar:

```sh
make -C vm
```

Completar ACCESS, SHIFT, DROP, JUMP, IFZ, UNIT, PAIR, FST y SND en `macc.c`.  El resto sirve de referencia para el manejo de código, pila y entorno.  Los valores son una union de tamaño fijo; los pares se alojan en el heap y contienen dos valores completos.

La VM Haskell se implementa en `src/Bytecompile.hs`.  Reutilizar `Runtime.lower` del TP4 al compilar módulos y agregar las opciones `--bytecompile` y `--runVM` a Main.  No evaluar las declaraciones al compilar: eso ejecutaría los efectos antes de correr el bytecode.

Una vez completas ambas máquinas, comprobar las mismas carpetas de tests usadas en las entregas anteriores:

```sh
make -f testing.mk BACKENDS="eval cek bc_h bc" test_all
```

El tag `entrega/tp5` habilita las dos VM en la CI.
