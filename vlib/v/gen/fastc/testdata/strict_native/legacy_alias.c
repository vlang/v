#include <stdint.h>
#include <stdlib.h>
static void *expected_pointer;
static int32_t calls;
void expect_alias_pointer(void *pointer) { expected_pointer = pointer; calls = 0; }
void record_alias_pointer(void *pointer) {
    if (pointer != expected_pointer) abort();
    calls++;
}
int32_t alias_pointer_calls(void) { return calls; }
extern int32_t port__send(void *pointer, int32_t value);
int32_t native_alias_call(void *pointer) { return port__send(pointer, 17); }
