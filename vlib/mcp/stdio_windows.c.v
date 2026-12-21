module mcp

fn C._setmode(fd int, mode int) int

// set_stdin_binary_mode turns off the CRT's text translation for fd 0.
//
// StdinReader reads the stdio transport with a raw read(), so in text mode the
// CRT would translate CRLF pairs and treat a 0x1A byte as end of file, silently
// cutting the JSON-RPC stream short. V already puts stdout and stderr in binary
// mode; stdin is the one stream left in text mode.
fn set_stdin_binary_mode() {
	C._setmode(0, C._O_BINARY)
}
