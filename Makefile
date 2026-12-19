# Necronomicon: GnuCOBOL 3.2, free format. `make` builds build/libnecronomicon.a;
# an application links it with its own programs:
#
#   cobc -x -free -O2 -fstatic-call -I copy app.cob build/libnecronomicon.a -ldeflate -lssl -lcrypto
COBC     ?= cobc
COBFLAGS ?= -free -O2 -fstatic-call -I copy -Wno-repository-checks -A -Wno-builtin-declaration-mismatch -A -fno-tree-slp-vectorize
SRC      := $(wildcard src/*.cob)
OBJ      := $(patsubst src/%.cob,build/%.o,$(SRC))
COPYBOOKS := $(wildcard copy/*.cpy)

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
