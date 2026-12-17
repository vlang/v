#include "sink.h"
#include <stdarg.h>
#include <stdlib.h>
static void *expected_pointer;
static uint32_t calls;
static uint64_t offsets;
void expect_pointer(void *pointer) { expected_pointer = pointer; calls = 0; offsets = 0; }
void record_pointer(void *pointer, uint64_t offset) {
    if (pointer != expected_pointer || offset < 1 || offset > 5 || (offsets & (1ULL << offset))) abort();
    calls++; offsets |= 1ULL << offset;
}
uint32_t recorded_calls(void) { return calls; }
uint64_t recorded_offsets(void) { return offsets; }
uint64_t sink(char *format, ...) {
    va_list args; va_start(args, format);
    uint64_t first = va_arg(args, uint64_t), second = va_arg(args, uint64_t);
    va_end(args); return first + second;
}
