CC ?= cc
CFLAGS ?= -g -O2 -Wall -Wextra -std=c11
GC_CFLAGS := $(shell pkg-config --cflags bdw-gc)
GC_LIBS := $(shell pkg-config --libs bdw-gc)

.PHONY: all clean
all: macc

macc: macc.c
	$(CC) $(CPPFLAGS) $(CFLAGS) $(GC_CFLAGS) $< $(LDFLAGS) $(GC_LIBS) -o $@

clean:
	rm -f macc
