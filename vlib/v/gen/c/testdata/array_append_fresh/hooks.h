#include <stdint.h>
void vheap_alloc(void *pointer, uint64_t size);
void vheap_free(void *pointer);
void append_trace_begin(void);
int append_trace_end(void);
