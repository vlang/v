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
	return WSASocketW(af, type, protocol, info, g, flags);
}

static SOCKET v_schannel_test_WSASocketA(int af, int type, int protocol, LPWSAPROTOCOL_INFOA info, GROUP g, DWORD flags)
{
	if ((flags & V_SCHANNEL_TEST_NO_HANDLE_INHERIT) == 0) {
		v_schannel_test_inheritable_sockets++;
	}
	return WSASocketA(af, type, protocol, info, g, flags);
}

static SOCKET v_schannel_test_socket(int af, int type, int protocol)
{
	v_schannel_test_inheritable_sockets++;
	return socket(af, type, protocol);
}

#define WSASocketW v_schannel_test_WSASocketW
#define WSASocketA v_schannel_test_WSASocketA
#define socket(af, type, protocol) v_schannel_test_socket(af, type, protocol)

#endif
