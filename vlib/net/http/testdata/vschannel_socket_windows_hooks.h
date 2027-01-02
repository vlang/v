/* Test-only wrappers for the three calls that make a socket, in everything that is compiled with
 * the generated C code, which includes thirdparty/vschannel/vschannel.c. A socket that is made
 * inheritable and has its flag cleared afterwards looks right once it is connected, but a child
 * process started in between inherits it. Only the call that makes the socket shows that. */
#ifndef V_SCHANNEL_SOCKET_TEST_HOOKS_H
#define V_SCHANNEL_SOCKET_TEST_HOOKS_H

#include <winsock2.h>
#include <windows.h>

/* The value of WSA_FLAG_NO_HANDLE_INHERIT, under a name of its own: the code under test has to
 * bring the real name itself where the headers of a compiler lack it. */
#define V_SCHANNEL_TEST_NO_HANDLE_INHERIT 0x80

static int v_schannel_test_inheritable_sockets = 0;

/* The sockets that the wrapped calls made, closed ones included. The tests look for a socket here,
 * and not among all handles of the process: a socket call on another kind of handle, such as a pipe
 * that a second process reads from, can block, and every other socket call of the process with it. */
#define V_SCHANNEL_TEST_MAX_SOCKETS 256
static volatile int v_schannel_test_socket_count = 0;
static volatile SOCKET v_schannel_test_sockets[V_SCHANNEL_TEST_MAX_SOCKETS];

static SOCKET v_schannel_test_note_socket(SOCKET s)
{
	int n = v_schannel_test_socket_count;
	if (s != INVALID_SOCKET && n < V_SCHANNEL_TEST_MAX_SOCKETS) {
		v_schannel_test_sockets[n] = s;
		v_schannel_test_socket_count = n + 1;
	}
	return s;
}

static void v_schannel_test_forget_sockets(void)
{
	v_schannel_test_socket_count = 0;
}

/* The socket with this index, or 0 after the last one. */
static size_t v_schannel_test_noted_socket(int index)
{
	return index < v_schannel_test_socket_count ? (size_t)v_schannel_test_sockets[index] : 0;
}

/* How many sockets were asked for in a way that lets child processes inherit them. */
static int v_schannel_test_inheritable_socket_count(void)
{
	return v_schannel_test_inheritable_sockets;
}

static SOCKET v_schannel_test_WSASocketW(int af, int type, int protocol, LPWSAPROTOCOL_INFOW info, GROUP g, DWORD flags)
{
	if ((flags & V_SCHANNEL_TEST_NO_HANDLE_INHERIT) == 0) {
		v_schannel_test_inheritable_sockets++;
	}
	return v_schannel_test_note_socket(WSASocketW(af, type, protocol, info, g, flags));
}

static SOCKET v_schannel_test_WSASocketA(int af, int type, int protocol, LPWSAPROTOCOL_INFOA info, GROUP g, DWORD flags)
{
	if ((flags & V_SCHANNEL_TEST_NO_HANDLE_INHERIT) == 0) {
		v_schannel_test_inheritable_sockets++;
	}
	return v_schannel_test_note_socket(WSASocketA(af, type, protocol, info, g, flags));
}

static SOCKET v_schannel_test_socket(int af, int type, int protocol)
{
	v_schannel_test_inheritable_sockets++;
	return v_schannel_test_note_socket(socket(af, type, protocol));
}

#define WSASocketW v_schannel_test_WSASocketW
#define WSASocketA v_schannel_test_WSASocketA
#define socket(af, type, protocol) v_schannel_test_socket(af, type, protocol)

#endif
