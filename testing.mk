# Reglas de test del compilador FD4 (Compiladores 2026, FCEIA-UNR).
#
# Los tests viven en tests/<carpeta>/{good,fail}:
#   good/  programas correctos: su salida se compara contra el .fd4.out dorado
#   fail/  programas inválidos: el compilador DEBE rechazarlos (exit != 0)
# Ver tests/README.md para las convenciones.
#
# Uso:
#   make test                                                # lo activo abajo
#   make -f testing.mk TESTDIRS="tests/base tests/tp1" test_all
#   make -f testing.mk BACKENDS="eval cek" test_all
#   make -f testing.mk tests/base/good/606-gcd.fd4.accept    # aceptar UN .out
#
# Al completar una entrega se descomenta su backend en BACKENDS; TESTDIRS
# solo suma carpetas cuando la extensión trae sintaxis nueva. Ambas variables
# se pueden pisar desde la línea de comandos (y es lo que hará el CI).

# ── Carpetas de tests activas ───────────────────────────────────────────────
# tests/base corre siempre. Las demás carpetas contienen tests que usan
# sintaxis que la base no parsea, y se activan al implementar esa extensión.
TESTDIRS ?= tests/base
TESTDIRS += tests/tp1                  # tuplas y unit (TP1)
TESTDIRS += tests/tp1-opcional         # sinónimos de tipos (opcional del TP1)
TESTDIRS += tests/tp2                    # inferencia de tipos H-M (TP2)
TESTDIRS += tests/tp2-opcional         # anotaciones polimórficas estilo SML (opcional del TP2)

# ── Backends a chequear sobre los good/ de las entregas activas ─────────────
BACKENDS ?= eval
BACKENDS += cek        # máquina CEK               (--cek)
BACKENDS += bc         # bytecode + VM en C (macc) (--bytecompile)
BACKENDS += bc_h       # bytecode + VM en Haskell  (--runVM)
# BACKENDS += eval_opt   # eval con optimizaciones   (--eval --optimize)
# BACKENDS += opt        # salida optimizada contra .opt_out
# BACKENDS += cc         # backend C (requiere gcc y libgc)

GOOD := $(shell find $(patsubst %,%/good,$(TESTDIRS)) -name '*.fd4' -type f 2>/dev/null | sort)
FAIL := $(shell find $(patsubst %,%/fail,$(TESTDIRS)) -name '*.fd4' -type f 2>/dev/null | sort)

# Tests que no pueden correr (el porqué está comentado en cada archivo).
EXCLUIDOS := tests/base/good/207-divergente.fd4
GOOD := $(filter-out $(EXCLUIDOS),$(GOOD))

# Buscamos el ejecutable que genera cabal porque correr esto es más rápido
# que correr 'cabal run'. También nos sirve para marcar la dependencia, y
# no volver a correr los tests si el compilador no cambió.
#
# Preguntarle a cabal (list-bin) es lo correcto cuando cabal está entero,
# pero en el CI el job de test recibe dist-newstyle como artefacto y puede
# no tener el índice de Hackage (la cache del runner es best-effort); ahí
# cabal 3.14 quiere re-resolver dependencias y falla, y encima ensucia
# stdout la primera vez que corre ("Writing default configuration ...").
# Por eso: lastword para quedarnos con la última palabra de la salida,
# wildcard para exigir que sea un archivo existente, y si cabal no dio un
# ejecutable, lo buscamos directamente dentro de dist-newstyle (el más
# reciente, por si hay builds de varios GHC).
ifndef EXE
  EXE := $(lastword $(shell cabal list-bin -v0 compiladores2026 2>/dev/null))
  ifeq ($(wildcard $(EXE)),)
    EXE := $(shell find dist-newstyle -type f -path '*/x/compiladores2026/build/compiladores2026/compiladores2026' 2>/dev/null | xargs ls -t 2>/dev/null | head -1)
  endif
endif

ifeq ($(wildcard $(EXE)),)
  $(error No se encontró el ejecutable del compilador; ¿está compilado? (cabal build))
endif
VM	:= ./vm/macc
CC  := gcc
CFLAGS ?= -std=c11 -Wall -Wextra
CPPFLAGS += -I. $(shell pkg-config --cflags bdw-gc 2>/dev/null)
GCLIBS := $(shell pkg-config --libs bdw-gc 2>/dev/null)
ifeq ($(strip $(GCLIBS)),)
  GCLIBS := -lgc
endif

EXTRAFLAGS	:=

# Las reglas a chequear: cada backend activo sobre los good/, y el rechazo
# de los fail/.
CHECK	:= $(foreach b,$(BACKENDS),$(patsubst %,%.check_$(b),$(GOOD)))
CHECK	+= $(patsubst %,%.check_err,$(FAIL))

# Esta regla corre todos los tests (por sus dependencias) y luego
# imprime un mensaje.
test_all: $(CHECK)
	@echo "---------------------------------"
	@echo "             Todo OK             "
	@echo "---------------------------------"

Q=@
ifneq ($(V),)
	Q=
endif

# Esto cancela la regla por defecto de make para generar un .out
# copiando el archivo original.
%.out: %

# Aceptar la salida de los programas como correcta. Copia de la salida
# real del evaluador hacia los .out que contienen la salida esperada.
#
# Si no existen los archivos, los crea, así que esto puede usarse para
# agregar un nuevo test. Para aceptar UN test (recomendado):
#   make -f testing.mk tests/base/good/606-gcd.fd4.accept
#
# La _única_ salida que se acepta es la del --eval. Todos los demás
# evaluadores/backends deben coincidir.
accept: $(patsubst %,%.accept,$(GOOD))

# La otra salida esperada es la de las optimizaciones.
# accept: $(patsubst %,%.accept_opt,$(GOOD))

%.accept: %.actual_out_eval
	@echo "ACCEPT	$(patsubst %.accept,%,$@)"
	$(Q)cp $< $(patsubst %.actual_out_eval,%.out,$<)

# ── Programas inválidos (fail/) ─────────────────────────────────────────────
# El programa debe ser rechazado: --typecheck con exit != 0 (no se compara
# el mensaje, que es de cada equipo; sí conviene que sea un error con
# posición y no un crash de Haskell).
%.check_err: % $(EXE)
	$(Q)! $(EXE) $(EXTRAFLAGS) --typecheck $< >/dev/null 2>&1
	$(Q)touch $@
	@echo "OK	ERR	$(patsubst %.check_err,%,$@)"

# ── Evaluador naive ──────────────────────────────────────────────────────────
%.actual_out_eval: % $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --eval $< > $@

%.check_eval: %.out %.actual_out_eval
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	EVAL	$(patsubst %.out,%,$<)"

# ── Máquina CEK ──────────────────────────────────────────────────────────────
%.actual_out_cek: % $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --cek $< > $@

%.check_cek: %.out %.actual_out_cek
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	CEK	$(patsubst %.out,%,$<)"

# ── Bytecode ─────────────────────────────────────────────────────────────────
# Primero la regla para generar el bytecode, no se chequea nada.
%.bc: %.fd4 $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --bytecompile $< >/dev/null

# Correr bytecode para generar la salida (con VM en C).
# Finalmente la comparación.
%.fd4.actual_out_bc: %.bc $(VM)
	$(Q)$(VM) $< > $@

%.check_bc: %.out %.actual_out_bc
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	bc	$(patsubst %.out,%,$<)"

# Idem pero para Macchina en Haskell.
%.fd4.actual_out_bc_h: %.bc $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --runVM $< > $@

%.check_bc_h: %.out %.actual_out_bc_h
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	bc H	$(patsubst %.out,%,$<)"

# ── Optimizaciones ───────────────────────────────────────────────────────────
# Chequear optimizaciones. No se corre nada, sólo se compara
# la salida de --typecheck --optimize respecto a la esperada
# (guardada en un archivo)
%.actual_opt_out: % $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --typecheck --optimize $< > $@

%.check_opt: %.opt_out %.actual_opt_out
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	OPT	$(patsubst %.out,%,$<)"

%.accept_opt: %.actual_opt_out
	cp $< $(patsubst %.actual_opt_out,%.opt_out,$<)

# Evaluar código optimizado, sólo vía eval, se supone que debe ser
# suficiente.
%.actual_out_eval_opt: % $(EXE)
	$(Q)$(EXE) $(EXTRAFLAGS) --eval --optimize $< > $@

%.check_eval_opt: %.out %.actual_out_eval_opt
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	EVALOPT	$(patsubst %.out,%,$<)"

# ── Backend C ────────────────────────────────────────────────────────────────
# Generamos el código en C, no se chequea nada.
%.c: %.fd4 $(EXE) runtime.h
	$(Q)$(EXE) $(EXTRAFLAGS) --cc $< >/dev/null

# Compilamos y ejecutamos el archivo guardado. Por último, comparamos.
%.fd4.actual_out_cc: %.c runtime.c runtime.h
	$(Q)$(CC) $(CPPFLAGS) $(CFLAGS) runtime.c $< -o $(patsubst %.c,%.bin,$<) $(GCLIBS)
	$(Q)./$(patsubst %.c,%.bin,$<) > $@

%.check_cc: %.out %.actual_out_cc
	$(Q)diff -u $^
	$(Q)touch $@
	@echo "OK	CC	$(patsubst %.out,%,$<)"

# Estas directivas indican que NO se borren los archivos intermedios,
# así podemos examinarlos, particularmente cuando algo no anda.
.SECONDARY: $(patsubst %,%.actual_out_eval,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_out_cek,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_out_bc,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_out_bc_h,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_out_eval_opt,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_opt_out,$(GOOD))
.SECONDARY: $(patsubst %,%.actual_out_cc,$(GOOD))
.SECONDARY: $(patsubst %.fd4,%.bc,$(GOOD))
.SECONDARY: $(patsubst %.fd4,%.c,$(GOOD))

.PHONY: test_all accept
