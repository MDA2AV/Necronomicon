# Necronomicon: GnuCOBOL 3.2, free format. `make` builds build/libnecronomicon.a;
# an application links it with its own programs:
#
#   cobc -x -free -O2 -fstatic-call -I copy app.cob build/libnecronomicon.a -lisal -lssl -lcrypto
COBC     ?= cobc
COBFLAGS ?= -free -O2 -fstatic-call -I copy -Wno-repository-checks -A -Wno-builtin-declaration-mismatch -A -fno-tree-slp-vectorize
SRC      := $(wildcard src/*.cob)
OBJ      := $(patsubst src/%.cob,build/%.o,$(SRC))
COPYBOOKS := $(wildcard copy/*.cpy)

# system calls are made by number, and epoll_event laid out, as on x86-64 Linux
ifneq ($(shell uname -m),x86_64)
$(error Necronomicon runs on x86-64 Linux only; this is $(shell uname -m))
endif

all: build/libnecronomicon.a

build/%.o: src/%.cob $(COPYBOOKS) | build
	$(COBC) -c $(COBFLAGS) -o $@ $<

build/libnecronomicon.a: $(OBJ)
	rm -f $@
	ar rcs $@ $^

build:
	mkdir -p build

clean:
	rm -rf build

.PHONY: all clean
