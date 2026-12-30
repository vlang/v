module websocket

import net.urllib

// Uri represents an Uri for websocket connections
struct Uri {
mut:
	scheme      string
	url         string // url to the websocket endpoint
	hostname    string // hostname of the websocket endpoint
	port        string // port of the websocket endpoint
	resource    string // resource of the websocket endpoint
	querystring string // query string of the websocket endpoint
}

// str returns the string representation of the Uri
pub fn (u Uri) str() string {
	return u.url
}

// authority formats the dial target and HTTP Host header, including IPv6 brackets.
fn (u &Uri) authority() string {
	return urllib.join_host_port(u.hostname, u.port)
}
