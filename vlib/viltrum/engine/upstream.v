module engine

import net
import time

// Upstreams are declared and resolved at startup (App.upstream); the client that
// reaches them is client.v.

// UpstreamOptions tunes an upstream (App.upstream). Counts are per worker.
pub struct UpstreamOptions {
pub:
	max_conns    int           = 64               // connections open to the upstream
	max_queue    int           = 1024             // fetches waiting for one; past it they answer .busy
	timeout      time.Duration = 10 * time.second // from the fetch to the whole reply
	idle_timeout time.Duration = 30 * time.second // a pooled connection unused this long closes
	max_reply    int           = 1024 * 1024      // head and body; past it the fetch answers .too_big
	// ca_file is a PEM file with the CA certificates an https upstream's certificate must
	// chain to. Empty: the system's (or SSL_CERT_FILE's). Read once, at startup.
	ca_file string
}

// UpstreamSpec is an upstream resolved at startup (new_upstream).
pub struct UpstreamSpec {
pub:
	host string   // the Host header: host[:port] as the URL gave it
	addr net.Addr // resolved at startup
	dial &HostAddr = &HostAddr{} // where connections go: addr, resolved again after a failed connect
	opts UpstreamOptions
	tls  &ClientTls = unsafe { nil } // nil for http://
}

// new_upstream resolves an `http://host[:port]` or `https://host[:port]` URL at startup, and
// again, off the event loop, after a connection to it failed (HostAddr): the event loop never
// waits on DNS. For https it also loads the CA certificates.
pub fn new_upstream(url string, opts UpstreamOptions) !UpstreamSpec {
	https := url.starts_with('https://')
	if !https && !url.starts_with('http://') {
		return error('viltrum: an upstream URL starts with http:// or https:// (${url})')
	}
	host := url.all_after('://').trim_right('/')
	if host.len == 0 {
		return error('viltrum: an upstream URL names a host (${url})')
	}
	for b in host {
		if b <= 0x20 || b == 0x7f || b == `/` || b == `?` || b == `#` || b == `@` {
			return error('viltrum: an upstream URL is http[s]://host[:port], no path (${url})')
		}
	}
	has_port := if host.starts_with('[') { host.contains(']:') } else { host.contains(':') }
	name := if has_port {
		host
	} else if https {
		host + ':443'
	} else {
		host + ':80'
	}
	addrs := net.resolve_addrs(name, .unspec, .tcp)!
	if addrs.len == 0 {
		return error('viltrum: ${host} did not resolve')
	}
	if opts.max_conns < 1 || opts.max_queue < 0 || opts.max_reply < 1 {
		return error('viltrum: upstream ${host}: max_conns and max_reply must be positive')
	}
	mut tls := unsafe { &ClientTls(nil) }
	if https {
		// what the certificate must name: the host without its port
		bare := if host.starts_with('[') {
			host[1..].all_before(']')
		} else {
			host.all_before(':')
		}
		tls = new_client_tls(bare, opts.ca_file, true)!
	}
	return UpstreamSpec{
		host: host
		addr: addrs[0]
		dial: &HostAddr{
			name: name
			addr: addrs[0]
		}
		opts: opts
		tls:  tls
	}
}
