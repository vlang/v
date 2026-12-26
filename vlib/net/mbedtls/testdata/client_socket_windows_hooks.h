#ifndef V_MBEDTLS_CLIENT_SOCKET_WINDOWS_HOOKS_TEST_H
#define V_MBEDTLS_CLIENT_SOCKET_WINDOWS_HOOKS_TEST_H

#include <winsock2.h>
#include <mbedtls/ssl.h>
#include <mbedtls/net_sockets.h>

/* The value of WSA_FLAG_NO_HANDLE_INHERIT, under a name of its own: the code under test has to
 * bring the real name itself where the headers of a compiler lack it. */
#define V_MBEDTLS_TEST_NO_HANDLE_INHERIT 0x80

/* Test-only wrappers for four calls that the generated V code makes. The mbedtls library is compiled
 * apart, so its own calls are not affected. */

static mbedtls_ssl_context *v_mbedtls_test_retry_ssl = NULL;
static int v_mbedtls_test_retry_code = 0;
static int v_mbedtls_test_retries_left = 0;
static int v_mbedtls_test_failed_closes = 0;
static int v_mbedtls_test_refused_sockets = 0;
static int v_mbedtls_test_inheritable_sockets = 0;
static int v_mbedtls_test_stale_frees = 0;

/* The handles of the sockets that the generated code made. A handle is kept after its socket is
 * closed, so that the count below shows a socket that should be gone. */
#define V_MBEDTLS_TEST_MAX_SOCKETS 512
static SOCKET v_mbedtls_test_sockets[V_MBEDTLS_TEST_MAX_SOCKETS];
static int v_mbedtls_test_socket_count = 0;
static int v_mbedtls_test_too_many_sockets = 0;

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

/* How many of the sockets that the generated code made are open. Looking at every handle of the
 * process instead can block: a socket call on a handle that is not a socket waits for a read that
 * another thread has pending on it. */
static int v_mbedtls_test_open_socket_count(void)
{
	int open = 0;
	for (int i = 0; i < v_mbedtls_test_socket_count; i++) {
		int type = 0;
		int size = sizeof(type);
		if (getsockopt(v_mbedtls_test_sockets[i], SOL_SOCKET, SO_TYPE, (char *)&type, &size) == 0) {
			open++;
		}
	}
	/* A full table would hide sockets; make every comparison with this count fail instead. */
	return v_mbedtls_test_too_many_sockets ? -1000000 : open;
}

/* How many sockets the generated code asked for without WSA_FLAG_NO_HANDLE_INHERIT. Clearing
 * the flag of such a socket afterwards leaves a moment in which a child process inherits it. */
static int v_mbedtls_test_inheritable_socket_count(void)
{
	return v_mbedtls_test_inheritable_sockets;
}

/* How many times the generated code freed a context whose socket was closed already. The close
 * that mbedtls_net_free then makes is inside the library, where closesocket is not wrapped. */
static int v_mbedtls_test_stale_free_count(void)
{
	return v_mbedtls_test_stale_frees;
}

static void v_mbedtls_test_net_free(mbedtls_net_context *ctx)
{
	if (ctx != NULL && ctx->fd != -1) {
		int type = 0;
		int size = sizeof(type);
		if (getsockopt(ctx->fd, SOL_SOCKET, SO_TYPE, (char *)&type, &size) != 0) {
			v_mbedtls_test_stale_frees++;
		}
	}
	mbedtls_net_free(ctx);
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
	if ((flags & V_MBEDTLS_TEST_NO_HANDLE_INHERIT) == 0) {
		v_mbedtls_test_inheritable_sockets++;
	}
	SOCKET handle = WSASocketW(af, type, protocol, info, g, flags);
	if (handle != INVALID_SOCKET) {
		int i = 0;
		while (i < v_mbedtls_test_socket_count && v_mbedtls_test_sockets[i] != handle) {
			i++;
		}
		if (i == v_mbedtls_test_socket_count) {
			if (i < V_MBEDTLS_TEST_MAX_SOCKETS) {
				v_mbedtls_test_sockets[v_mbedtls_test_socket_count++] = handle;
			} else {
				v_mbedtls_test_too_many_sockets = 1;
			}
		}
	}
	return handle;
}

#define mbedtls_ssl_handshake v_mbedtls_test_ssl_handshake
#define WSASocketW v_mbedtls_test_WSASocketW
#define closesocket v_mbedtls_test_closesocket
#define mbedtls_net_free v_mbedtls_test_net_free

#endif
