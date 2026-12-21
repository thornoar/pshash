CC := gcc
CFLAGS ?= -O2 -std=c11 -Wall -Wextra
CPPFLAGS := -Isrc -Isrc/integer -Isrc/BLAKE2 -Isrc/randombytes
LDFLAGS ?=
LDLIBS ?=

SRCS := $(shell find src -name '*.c' | sort)
OBJS := $(SRCS:src/%.c=target/obj/%.o)
DEPS := $(OBJS:.o=.d)
BIN := target/bin/pshash

.PHONY: all clean test

all: $(BIN)

$(BIN): $(OBJS)
	@mkdir -p $(@D)
	$(CC) $(LDFLAGS) -o $@ $(OBJS) $(LDLIBS)

target/obj/%.o: src/%.c
	@mkdir -p $(@D)
	$(CC) $(CPPFLAGS) $(CFLAGS) -MMD -MP -c -o $@ $<

test: $(BIN)
	./test/main.sh $(BIN)

clean:
	rm -rf target

-include $(DEPS)
