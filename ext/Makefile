TARGETS = libbarium-ext.so test

all: $(TARGETS)

LIB_SRCS := barium-ext.c
LIB_OBJS := $(addsuffix .o,$(basename $(LIB_SRCS)))

TEST_SRCS := test-main.c
TEST_OBJS := $(addsuffix .o,$(basename $(TEST_SRCS)))

CFLAGS ?= -fpic -g -O2 -Wall

libbarium-ext.so: $(LIB_OBJS)
	$(CC) -shared -o $@ $^

test: $(TEST_OBJS) libbarium-ext.so
	$(CC) -o $@ $^

clean:
	rm -f $(TARGETS) $(LIB_OBJS) $(TEST_OBJS)

.PHONY: clean
