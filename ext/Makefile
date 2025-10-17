# N.B.: This Makefile must be valid for all platforms. Do not assume GNU Make!

TARGETS = libbarium-ext.so test

all: $(TARGETS)

LIB_SRCS := barium-ext.c
LIB_OBJS := barium-ext.o

TEST_SRCS := test-main.c
TEST_OBJS := test-main.o

CFLAGS ?= -fpic -g -O2 -Wall

libbarium-ext.so: $(LIB_OBJS)
	$(CC) -shared -o $@ $(LIB_OBJS)

test: $(TEST_OBJS) libbarium-ext.so
	$(CC) -o $@ $(TEST_OBJS) libbarium-ext.so

clean:
	rm -f $(TARGETS) $(LIB_OBJS) $(TEST_OBJS)

.PHONY: clean
