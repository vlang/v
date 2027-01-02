module engine

// TLS rides the epoll engine, which is Linux only; elsewhere these stay empty so
// Conn compiles.
struct TlsConn {}

struct TlsServer {}

pub struct ClientTls {}

pub struct PeerTls {}

pub fn (t &PeerTls) worn() bool {
	return false
}

// new_client_tls: nothing connects to an upstream or a database off Linux, so nothing is
// loaded either.
pub fn new_client_tls(name string, ca_file string, http bool) !&ClientTls {
	return &ClientTls{}
}

fn (mut w Worker) tls_lend(mut t TlsConn) {}

fn (mut w Worker) tls_settle(mut t TlsConn, all bool) {}
