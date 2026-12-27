// Bind the Darwin stream names used by V to the compiler's own standard streams.
#include <stdio.h>
FILE *__stdoutp, *__stderrp;

__attribute__((constructor)) static void init_streams(void) {
    __stdoutp = (void *)stdout;
    __stderrp = (void *)stderr;
}
