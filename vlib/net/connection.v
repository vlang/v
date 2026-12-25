module net

import io

// Connection provides a generic SOCK_STREAM style interface that protocols can use
// as a base connection object to support TCP, UNIX Domain Sockets and various
// proxying solutions. It embeds io.Reader and io.Writer so any Connection is
// usable by io helpers; close returns a result for socket shutdown errors.
pub interface Connection {
	io.Reader
	io.Writer
	addr() !Addr
	peer_addr() !Addr
mut:
	close() !
}
