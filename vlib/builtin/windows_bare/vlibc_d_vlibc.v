module builtin

// Windows vlibc: the `-d vlibc` syscall layer is not implemented for the
// Windows bare runtime yet, and the driver keeps its Windows `-d vlibc`
// rejection. This file keeps the bare directory shape uniform with the other
// *_bare runtimes; the kernel32 surface lives in kernel32.c.v and bf.v.
