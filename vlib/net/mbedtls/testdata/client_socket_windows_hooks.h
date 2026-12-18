#ifndef V_MBEDTLS_CLIENT_SOCKET_WINDOWS_HOOKS_TEST_H
#define V_MBEDTLS_CLIENT_SOCKET_WINDOWS_HOOKS_TEST_H

#include <winsock2.h>
#include <mbedtls/ssl.h>

/* Test-only wrappers for calls that the generated V code makes. The mbedtls library is compiled
 * apart, so its own calls are not affected. */

static mbedtls_ssl_context *v_mbedtls_test_retry_ssl = NULL;
static int v_mbedtls_test_retry_code = 0;
static int v_mbedtls_test_retries_left = 0;
static int v_mbedtls_test_failed_closes = 0;
static int v_mbedtls_test_refused_sockets = 0;

/* The next `times` handshake calls on `ssl` return `code` without doing anything. */
static void v_mbedtls_test_ask_for_retries(mbedtls_ssl_context *ssl, int code, int times)
{
	v_mbedtls_test_retry_ssl = ssl;
	v_mbedtls_test_retry_code = code;
	v_mbedtls_test_retries_left = times;
}

static int v_mbedtls_test_retries_not_asked_yet(void)
{
	return v_mbedtls_test_retries_left;
}

static int v_mbedtls_test_failed_close_count(void)
{
	return v_mbedtls_test_failed_closes;
}

/* The next `times` sockets that the generated code asks for are refused. */
static void v_mbedtls_test_refuse_sockets(int times)
{
	v_mbedtls_test_refused_sockets = times;
}

static int v_mbedtls_test_sockets_not_refused_yet(void)
{
	return v_mbedtls_test_refused_sockets;
}

static int v_mbedtls_test_ssl_handshake(mbedtls_ssl_context *ssl)
{
	if (ssl == v_mbedtls_test_retry_ssl && v_mbedtls_test_retries_left > 0) {
		v_mbedtls_test_retries_left--;
		return v_mbedtls_test_retry_code;
	}
	return mbedtls_ssl_handshake(ssl);
}

static int v_mbedtls_test_closesocket(SOCKET handle)
{
	int ret = closesocket(handle);
	if (ret != 0) {
		v_mbedtls_test_failed_closes++;
	}
	return ret;
}

static SOCKET v_mbedtls_test_WSASocketW(int af, int type, int protocol, LPWSAPROTOCOL_INFOW info, GROUP g,
	DWORD flags)
{
	if (v_mbedtls_test_refused_sockets > 0) {
		v_mbedtls_test_refused_sockets--;
		WSASetLastError(WSAEMFILE);
		return INVALID_SOCKET;
	}
	return WSASocketW(af, type, protocol, info, g, flags);
}

#define mbedtls_ssl_handshake v_mbedtls_test_ssl_handshake
#define WSASocketW v_mbedtls_test_WSASocketW
#define closesocket v_mbedtls_test_closesocket

#endif
