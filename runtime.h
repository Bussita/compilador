#ifndef FD4_RUNTIME_H
#define FD4_RUNTIME_H

#include <stddef.h>
#include <stdint.h>

typedef intptr_t fd4_int;
typedef unsigned char fd4_unit;
typedef struct fd4_closure *clo;
typedef struct fd4_pair *fd4_pair_ptr;

/* El código polimórfico copia valores; los tipos estáticos determinan
 * qué miembro se usa al construir o extraer una representación concreta. */
typedef union fd4_value {
    fd4_int nat;
    fd4_unit unit;
    clo closure;
    fd4_pair_ptr pair;
} fd4_value;

typedef fd4_value (*fd4fun)(clo, fd4_value);

struct fd4_closure {
    fd4fun code;
    fd4_value env[];
};

struct fd4_pair {
    fd4_value fst;
    fd4_value snd;
};

_Static_assert(sizeof(fd4_value) == sizeof(void *),
               "FD4 requiere una palabra uniforme del tamaño de un puntero");
_Static_assert(sizeof(struct fd4_closure) == sizeof(fd4_value),
               "FD4 requiere una palabra para el código de la clausura");

clo fd4_mkclosure(fd4fun code, size_t count, const fd4_value *env);
fd4_pair_ptr fd4_mkpair(fd4_value fst, fd4_value snd);
fd4_int fd4_add(fd4_int x, fd4_int y);
fd4_int fd4_sub(fd4_int x, fd4_int y);
fd4_int fd4_print(const char *prefix, fd4_int n);
void fd4main(void);

#endif
