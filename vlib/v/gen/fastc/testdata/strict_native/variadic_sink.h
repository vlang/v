#include <stdint.h>
void expect_pointer(void *pointer);
void record_pointer(void *pointer, uint64_t offset);
uint64_t sink(char *format, ...);
uint32_t recorded_calls(void);
uint64_t recorded_offsets(void);
