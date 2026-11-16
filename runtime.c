#include "runtime.h"

#include <gc.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void *allocate(size_t bytes)
{
    void *result = GC_malloc(bytes);
    if (result == NULL) {
        fputs("FD4: memoria insuficiente\n", stderr);
        exit(EXIT_FAILURE);
    }
    return result;
}

clo fd4_mkclosure(fd4fun code, size_t count, const fd4_value *env)
{
    if (count > (SIZE_MAX - sizeof(struct fd4_closure)) / sizeof(fd4_value)) {
        fputs("FD4: entorno demasiado grande\n", stderr);
        exit(EXIT_FAILURE);
    }
    clo result = allocate(sizeof(struct fd4_closure) + count * sizeof(fd4_value));
    result->code = code;
    if (count != 0) {
        memcpy(result->env, env, count * sizeof(fd4_value));
    }
    return result;
}

fd4_pair_ptr fd4_mkpair(fd4_value fst, fd4_value snd)
{
    fd4_pair_ptr result = allocate(sizeof(struct fd4_pair));
    result->fst = fst;
    result->snd = snd;
    return result;
}

/* GHC Int usa aritmética de palabra.  El cálculo unsigned y la copia de
 * los bits evitan overflow signed indefinido en C. */
static fd4_int from_bits(uintptr_t bits)
{
    fd4_int result;
    memcpy(&result, &bits, sizeof(result));
    return result;
}

fd4_int fd4_add(fd4_int x, fd4_int y)
{
    return from_bits((uintptr_t)x + (uintptr_t)y);
}

fd4_int fd4_sub(fd4_int x, fd4_int y)
{
    fd4_int difference = from_bits((uintptr_t)x - (uintptr_t)y);
    return difference > 0 ? difference : 0;
}

fd4_int fd4_print(const char *prefix, fd4_int n)
{
    fputs(prefix, stdout);
    printf("%" PRIdPTR "\n", n);
    return n;
}

int main(void)
{
    GC_INIT();
    fd4main();
    return 0;
}
