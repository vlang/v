module net

#include <unistd.h>
#include <sys/select.h>
// inet.h is needed for inet_ntop on macos
#include <arpa/inet.h>
#include <netdb.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/tcp.h>

#flag solaris -lsocket

const is_windows = false

pub fn error_code() int {
	return C.errno
}

fn init() {
}

pub const msg_nosignal = C.MSG_NOSIGNAL
pub const msg_dontwait = C.MSG_DONTWAIT

// The send() of macOS ignores MSG_DONTWAIT on a blocking socket, and only returns at once with
// MSG_NBIO, which its headers hide from user code.
const msg_send_dontwait = $if macos { C.MSG_DONTWAIT | 0x20000 } $else { C.MSG_DONTWAIT }

pub const error_ewouldblock = int(C.EWOULDBLOCK)
pub const error_einprogress = int(C.EINPROGRESS)
pub const error_eagain = int(C.EAGAIN)
pub const error_eintr = int(C.EINTR)

fn C.unlink(&char) i32
