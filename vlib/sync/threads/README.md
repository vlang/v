## Description

`sync.threads` adds the compiler and linker flags needed for multithreaded
programs. Code that uses `spawn` / `go func()` imports it automatically (see
the spawn handling in the parser), so programs that never use threads do not
need to link `-lpthread` on platforms where it is only required for threads.

It has no public V API; the implementation is per platform (`threads.c.v`,
`threads.js.v`, ...).
