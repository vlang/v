module engine

// TLS rides the epoll engine, which is Linux only; elsewhere these stay empty so
// Conn compiles.
struct TlsConn {}

struct TlsServer {}

struct ClientTls {}

struct PeerTls {}

// new_client_tls: nothing connects to an upstream off Linux, so nothing is loaded either.
fn new_client_tls(name string, ca_file string) !&ClientTls {
	return unsafe { nil }
}

fn (mut w Worker) tls_lend(mut t TlsConn) {}

fn (mut w Worker) tls_settle(mut t TlsConn, all bool) {}
