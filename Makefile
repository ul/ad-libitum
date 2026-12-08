SCHEME ?= scheme

# Chez Scheme headers (scheme.h) location, e.g. /usr/local/lib/csv9.5.5.5/tarm64osx
SCHEME_VERSION = $(shell $(SCHEME) --version 2>&1)
SCHEME_MACHINE = $(shell echo '(display (machine-type))' | $(SCHEME) -q)
SCHEME_PREFIX = $(shell dirname "$$(dirname "$$(command -v $(SCHEME))")")
SCHEMEH ?= $(SCHEME_PREFIX)/lib/csv$(SCHEME_VERSION)/$(SCHEME_MACHINE)

# pass extra include/library paths if needed, e.g. for Homebrew on Apple Silicon:
# make libs CFLAGS=-I/opt/homebrew/include LDFLAGS=-L/opt/homebrew/lib
CFLAGS ?=
LDFLAGS ?=

ifeq ($(shell uname),Darwin)
SHARED = -dynamiclib -Wl,-undefined -Wl,dynamic_lookup
else
SHARED = -shared -fPIC
endif

CC_SHARED = cc -O3 $(SHARED) -I$(SCHEMEH) $(CFLAGS) $(LDFLAGS)

TESTS = \
	ad-libitum/test-oscillator.ss \
	ad-libitum/test-envelope.ss \
	ad-libitum/test-filter.ss \
	ad-libitum/test-metro.ss \
	ad-libitum/test-scale.ss \
	ad-libitum/test-sound.ss \
	ad-libitum/test-scheduler.ss

.PHONY: all libs tangler tangle export precommit watch test bench

all: libs tangler

libs: libbridge.so sockets-stub.so socket-ffi-values.so

libbridge.so: chez-soundio/bridge.c
	$(CC_SHARED) -o $@ $< -lsoundio

sockets-stub.so: chez-sockets/sockets-stub.c
	$(CC_SHARED) -o $@ $<

socket-ffi-values.so: chez-sockets/socket-ffi-values.c
	$(CC_SHARED) -o $@ $<

# builds ./tangle, requires Nim
tangler:
	nim c -d:release --opt:speed tangle.nim

# requires ./tangle and GNU parallel
tangle:
	@ls *.org | parallel "./tangle {}"

export:
	@./export.sh

precommit: tangle test export

watch:
	@ls *.org | entr $(MAKE) tangle

SECONDS ?= 10

bench: libbridge.so
	AD_LIBITUM_NO_AUDIO=1 $(SCHEME) --script bench.ss $(SECONDS)

test: libbridge.so
	@for t in $(TESTS); do \
		echo "== $$t"; \
		AD_LIBITUM_NO_AUDIO=1 $(SCHEME) --script $$t || exit 1; \
	done
	@echo "== chez-soundio/test.ss"
	@$(SCHEME) --libdirs chez-soundio --script chez-soundio/test.ss
