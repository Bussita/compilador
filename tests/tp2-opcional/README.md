# Tests de anotaciones polimórficas (ejercicio opcional del TP2)

Para el ejercicio opcional del TP2: variables de tipo al estilo SML en las
anotaciones (`'a`, `'b`).  Una variable así es *rígida*: la unificación no
puede instanciarla, y queda cuantificada al generalizar la declaración que
la contiene.  La base no las parsea, así que la carpeta está desactivada
por defecto; quien haga el ejercicio la activa con
`TESTDIRS += tests/tp2-opcional`.

`good/` cubre la generalización de las rígidas (en declaraciones, en `fix`
y en `let` internos) y que una misma variable comparta tipo entre binders;
`fail/` exige rechazar todo intento de instanciar una rígida.
