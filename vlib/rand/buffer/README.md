## Description

`rand.buffer` provides `PRNGBuffer`, the small cache embedded by the concrete
PRNG structs. It holds a 64-bit `buffer` of random bits and `bytes_left`,
counting how many bytes of it are still unused, so that byte-wise requests are
served from full 64-bit outputs instead of consuming a whole word each time.
