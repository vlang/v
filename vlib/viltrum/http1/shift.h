// shift.h: plain C shifts for the deflater's hot paths. V wraps every `<<` and `>>`
// whose count is not a literal in a range check (v__lshift_*), a compare and a select
// per shift; here the caller guarantees the count is below the width.
#ifndef VILTRUM_SHIFT_H
#define VILTRUM_SHIFT_H

#include <stdint.h>

static inline uint64_t viltrum_shl64(uint64_t x, int n) { return x << n; }
static inline uint32_t viltrum_shl32(uint32_t x, int n) { return x << n; }
static inline uint32_t viltrum_shr32(uint32_t x, int n) { return x >> n; }

#endif
