#include <windows.h>
#include <wincrypt.h>

/* The bundled TCC import library exports only the ANSI entry point.
 * mbed TLS passes NULL for both string arguments, so either form works. */
#undef CryptAcquireContext
#define CryptAcquireContext CryptAcquireContextA

#include "../../../thirdparty/mbedtls/library/entropy_poll.c"
