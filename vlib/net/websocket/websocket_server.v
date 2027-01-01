module websocket

import net
import log
import time

pub struct ServerState {
mut:
	ping_running  bool
	ping_interval int   = 30      // interval for sending ping to clients (seconds)
	state         State = .closed // current state of connection
pub mut:
	clients map[string]&ServerClient // clients connected to this server
}

// Server represents a websocket server connection
pub struct Server {
	route string
mut:
	logger                  &log.Logger      = default_logger
	ls                      &net.TcpListener = unsafe { nil } // listener used to get incoming connection to socket
	max_message_bytes       int              = default_max_message_bytes
	accept_client_callbacks []AcceptClientFn // accept client callback functions
	attached_callbacks      []AttachedEventHandler
	message_callbacks       []MessageEventHandler // new message callback functions
	close_callbacks         []CloseEventHandler   // close message callback functions
pub:
	family net.AddrFamily = .ip
	host   string // address to listen on; '' means every address of the family
	port   int    // port used as listen to incoming connections
	is_ssl bool   // true if secure connection (not supported yet on server)
pub mut:
	server_state shared ServerState
}

// ServerClient represents a connected client
pub struct ServerClient {
pub:
	resource_name string // resource that the client access
	client_key    string // unique key of client
pub mut:
	server &Server = unsafe { nil }
	client &Client = unsafe { nil }
}

@[params]
pub struct ServerOpt {
pub:
	logger &log.Logger = default_logger
	// Maximum incoming message size in bytes, including all fragments.
	max_message_bytes int = default_max_message_bytes
	// Address to listen on, without a port: for example '127.0.0.1' (or '::1' for an
	// `.ip6` server) for the local machine only. It must be an address of the server's
	// family. The default '' listens on every address of the family.
	host string
}

// new_server creates a server whose listener accepts the exact path in route.
// An empty route accepts every path. Query strings do not affect matching.
pub fn new_server(family net.AddrFamily, port int, route string, opt ServerOpt) &Server {
	return &Server{
		ls:                unsafe { nil }
		family:            family
		route:             route
		host:              opt.host
		port:              port
		logger:            opt.logger
		max_message_bytes: opt.max_message_bytes
	}
}

// set_ping_interval sets the interval that the server will send ping messages to clients
pub fn (mut s Server) set_ping_interval(seconds int) {
	lock s.server_state {
		s.server_state.ping_interval = seconds
	}
}

// get_ping_interval return the interval that the server will send ping messages to clients
pub fn (mut s Server) get_ping_interval() int {
	return rlock s.server_state {
		s.server_state.ping_interval
	}
}

// listen_address returns the address that `listen` binds, in the form `net.listen_tcp` takes:
// ':port' for every address of the family, 'host:port' for one address, with an IPv6 literal
// in brackets.
fn (s &Server) listen_address() string {
	if s.host == '' {
		return ':${s.port}'
	}
	if s.host.contains(':') && !s.host.starts_with('[') {
		return '[${s.host}]:${s.port}'
	}
	return '${s.host}:${s.port}'
}

fn accept_backoff(previous time.Duration) time.Duration {
	if previous == 0 {
		return 5 * time.millisecond
	}
	if previous >= 100 * time.millisecond {
		return 200 * time.millisecond
	}
	return 2 * previous
}

// listen accepts WebSocket connections and backs off on repeated accept errors.
pub fn (mut s Server) listen() ! {
	listening_on := if s.host == '' { 'port ${s.port}' } else { s.listen_address() }
	s.logger.info('websocket server: start listen on ${listening_on}')
	s.ls = net.listen_tcp(s.family, s.listen_address())!
	s.set_state(.open)
	s.start_ping_loop()
	mut delay := time.Duration(0)
	for {
		mut c := s.accept_new_client() or {
			delay = accept_backoff(delay)
			time.sleep(delay)
			continue
		}
		delay = 0
		spawn s.serve_client(mut c)
	}
	s.logger.info('websocket server: end listen on ${listening_on}')
}

// Close closes server (not implemented yet)
fn (mut s Server) close() {
	// TODO: implement close when moving to net from x.net
}

// The listener and HTTP upgrades share a single ping loop per open server.
fn (mut s Server) start_ping_loop() {
	lock s.server_state {
		if s.server_state.state != .open || s.server_state.ping_running {
			return
		}
		s.server_state.ping_running = true
	}
	spawn s.handle_ping()
}

// handle_ping sends ping to all clients every set interval
fn (mut s Server) handle_ping() {
	mut clients_to_remove := []string{}
	for {
		time.sleep(s.get_ping_interval() * time.second)
		lock s.server_state {
			if s.server_state.state != .open {
				s.server_state.ping_running = false
				return
			}
		}
		for i, _ in rlock s.server_state {
			s.server_state.clients
		} {
			mut c := rlock s.server_state {
				s.server_state.clients[i] or { continue }
			}
			if c.client.get_state() == .open {
				c.client.ping() or {
					s.logger.debug('server-> error sending ping to client')
					c.client.close(1002, 'Closing connection: ping send error') or {
						// we want to continue even if error
						continue
					}
					clients_to_remove << c.client.id
				}
				last_pong_ut := rlock c.client.client_state {
					c.client.last_pong_ut
				}
				if (time.now().unix() - last_pong_ut) > s.get_ping_interval() * 2 {
					clients_to_remove << c.client.id
					c.client.close(1000, 'no pong received') or { continue }
				}
			}
		}
		// TODO: replace for with s.clients.delete_all(clients_to_remove) if (https://github.com/vlang/v/pull/6020) merges
		for client in clients_to_remove {
			lock s.server_state {
				s.server_state.clients.delete(client)
			}
		}
		clients_to_remove.clear()
	}
}

// serve_client accepts incoming connection and sets up the callbacks
fn (mut s Server) serve_client(mut c Client) ! {
	c.logger.debug('server-> Start serve client (${c.id})')
	defer {
		c.logger.debug('server-> End serve client (${c.id})')
	}
	mut handshake_response, mut server_client := s.handle_server_handshake(mut c)!
	s.attach_client(mut server_client, handshake_response)!
	c.listen() or {
		s.logger.error(err.msg())
		return err
	}
}

// handle_handshake use an existing connection to respond to the handshake for a given key
pub fn (mut s Server) handle_handshake(mut conn net.TcpConn, key string) !&ServerClient {
	return s.handle_accepted_connection(conn, none, false, key)
}

// handle_transport_handshake upgrades an already parsed HTTP request on an
// owned transport and serves WebSocket frames until the connection ends.
// The server closes the transport on both success and error. The transport
// must support read, write, and close calls from the server's independent tasks.
pub fn (mut s Server) handle_transport_handshake(transport ServerTransport, is_ssl bool, key string) !&ServerClient {
	return s.handle_accepted_connection(unsafe { nil }, transport, is_ssl, key)
}

fn (mut s Server) handle_accepted_connection(conn &net.TcpConn, transport ?ServerTransport, is_ssl bool, key string) !&ServerClient {
	// Generate the id first: this server owns an accepted transport, so a failure here must close it.
	client_id := new_uuid_v4() or {
		if mut t := transport {
			t.close() or {}
		}
		return err
	}
	mut c := &Client{
		is_server:         true
		conn:              conn
		transport:         transport
		is_ssl:            is_ssl
		logger:            s.logger
		max_message_bytes: s.max_message_bytes
		client_state:      ClientState{
			state: .open
		}
		last_pong_ut:      time.now().unix()
		id:                client_id
	}
	defer {
		if transport != none {
			c.shutdown_socket() or {}
		}
	}
	mut server_client := &ServerClient{
		client_key: key
		client:     c
		server:     unsafe { &s }
	}
	digest := create_key_challenge_response(key)!
	handshake_response := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${digest}\r\n\r\n'
	s.attach_client(mut server_client, handshake_response)!
	if transport != none && !c.has_socket() {
		return server_client
	}
	s.start_ping_loop()
	c.listen() or {
		s.logger.error(err.msg())
		return err
	}
	return server_client
}

fn (mut s Server) attach_client(mut server_client ServerClient, handshake_response string) ! {
	accept := s.send_connect_event(mut server_client)!
	if !accept {
		s.logger.debug('server-> client not accepted')
		server_client.client.shutdown_socket()!
		return
	}
	// the client is accepted
	server_client.client.socket_write(handshake_response.bytes())!
	lock s.server_state {
		s.server_state.clients[server_client.client.id] = unsafe { server_client }
	}
	s.setup_callbacks(mut server_client)
	s.send_attached_event(mut server_client) or {
		lock s.server_state {
			s.server_state.clients.delete(server_client.client.id)
		}
		server_client.client.shutdown_socket() or {}
		return err
	}
}

// setup_callbacks initialize all callback functions
fn (mut s Server) setup_callbacks(mut sc ServerClient) {
	if s.message_callbacks.len > 0 {
		for cb in s.message_callbacks {
			if cb.is_ref {
				sc.client.on_message_ref(cb.handler2, cb.ref)
			} else {
				sc.client.on_message(cb.handler)
			}
		}
	}
	if s.close_callbacks.len > 0 {
		for cb in s.close_callbacks {
			if cb.is_ref {
				sc.client.on_close_ref(cb.handler2, cb.ref)
			} else {
				sc.client.on_close(cb.handler)
			}
		}
	}
	// set standard close so we can remove client if closed
	sc.client.on_close_ref(delete_client_cb, sc)
}

fn delete_client_cb(mut c Client, _code int, _reason string, mut sc ServerClient) ! {
	c.logger.debug('server-> Delete client')
	lock sc.server.server_state {
		sc.server.server_state.clients.delete(sc.client.id)
	}
}

// accept_new_client creates a new client instance for client that connects to the socket
fn (mut s Server) accept_new_client() !&Client {
	mut new_conn := s.ls.accept()!
	// Generate the id first: the accepted socket is closed here if entropy fails.
	client_id := new_uuid_v4() or {
		new_conn.close() or {}
		return err
	}
	c := &Client{
		is_server:         true
		conn:              new_conn
		logger:            s.logger
		max_message_bytes: s.max_message_bytes
		client_state:      ClientState{
			state: .open
		}
		last_pong_ut:      time.now().unix()
		id:                client_id
	}
	return c
}

// set_state sets current state in a thread safe way
pub fn (mut s Server) set_state(state State) {
	lock s.server_state {
		s.server_state.state = state
	}
}

// get_state return current state in a thread safe way
pub fn (s &Server) get_state() State {
	return rlock s.server_state {
		s.server_state.state
	}
}

// free manages manual free of memory for Server instance
pub fn (mut s Server) free() {
	lock s.server_state {
		unsafe {
			s.server_state.clients.free()
		}
	}

	unsafe {
		s.accept_client_callbacks.free()
		s.message_callbacks.free()
		s.close_callbacks.free()
	}
}
