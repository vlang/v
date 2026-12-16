module lwm2m

import net
import net.coap
import sync
import time

// ClientOptions configures a LwM2M client.
pub struct ClientOptions {
pub mut:
	// server is the LwM2M server's CoAP address, `host:port`.
	server string
	// endpoint is the client's endpoint name, sent as `ep` at registration.
	endpoint string
	// local_port is the port of the CoAP server that answers the server;
	// 0 picks a free port.
	local_port int
	// objects is the object tree the client registers and serves.
	objects ObjectTree
	// lifetime is the registration lifetime, sent in seconds as `lt`.
	lifetime time.Duration = 86400 * time.second
	// binding is the supported binding, `U` for UDP over plain CoAP.
	binding string = 'U'
}

// Client is a LwM2M 1.1 client: it registers with one LwM2M server over CoAP
// and serves server-initiated operations on its object tree.
//
// The client connects to an already-provisioned server: it has no bootstrap
// interface and no DTLS/OSCORE security, so the server address is configured
// directly and the traffic is plain CoAP.
pub struct Client {
pub:
	endpoint string
	server   string
mut:
	coap_client   &coap.Client = unsafe { nil }
	state         &ClientState = unsafe { nil }
	lifetime      time.Duration
	binding       string
	location_path []string
	local_port    int
	serving       bool
}

// ClientState is the heap state shared by a Client and its CoAP server thread.
struct ClientState {
mut:
	mu         &sync.Mutex = unsafe { nil }
	objects    ObjectTree
	server     &coap.Server    = unsafe { nil }
	serve_done &sync.WaitGroup = unsafe { nil }
}

// new_client validates options and opens the CoAP connection to the LwM2M
// server. The client is not registered until register is called.
pub fn new_client(options ClientOptions) !&Client {
	if options.server == '' {
		return err_empty_server
	}
	if options.endpoint == '' {
		return err_empty_endpoint
	}
	coap_client := coap.new_client(options.server, coap.ClientOptions{})!
	state := &ClientState{
		mu:         sync.new_mutex()
		objects:    options.objects
		serve_done: sync.new_waitgroup()
	}
	return &Client{
		endpoint:    options.endpoint
		server:      options.server
		coap_client: coap_client
		state:       state
		lifetime:    options.lifetime
		binding:     options.binding
		local_port:  options.local_port
	}
}

// close stops the CoAP server, if running, and releases the registration
// socket. It does not deregister; call deregister first to leave cleanly.
pub fn (mut c Client) close() ! {
	c.stop()
	c.coap_client.close()!
}

// location returns the Location-Path assigned by the server at registration,
// like `/rd/1`, or an empty string before registration.
pub fn (c &Client) location() string {
	if c.location_path.len == 0 {
		return ''
	}
	return '/' + c.location_path.join('/')
}

// local_addr returns the address the CoAP server is bound to. It is only
// available between serve and stop.
pub fn (c &Client) local_addr() !net.Addr {
	c.state.mu.lock()
	server := c.state.server
	c.state.mu.unlock()
	if server == unsafe { nil } {
		return err_not_serving
	}
	return server.local_addr()
}

// find returns the value of a resource of the served object tree.
pub fn (c &Client) find(path string) !ResourceValue {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	return c.state.objects.find(path)
}

// set replaces the value of a resource of the served object tree.
pub fn (mut c Client) set(path string, value ResourceValue) ! {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	c.state.objects.set(path, value)!
}

// on_execute registers the handler run by EXECUTE on an existing resource.
pub fn (mut c Client) on_execute(path string, handler ExecuteHandler) ! {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	c.state.objects.on_execute(path, handler)!
}

// link_format lists the registered objects as CoAP link format, one entry per
// object instance, for example `</1/0>,</3/0>`.
fn (c &Client) link_format() string {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	mut links := []string{}
	for object in c.state.objects.objects {
		if object.instances.len == 0 {
			links << '</${object.id}>'
		}
		for instance in object.instances {
			links << '</${object.id}/${instance.id}>'
		}
	}
	return links.join(',')
}

// register performs the LwM2M Register operation: a POST to /rd with the
// endpoint name, lifetime, version and binding as query parameters and the
// object instances as link format payload. The Location-Path of the 2.01
// response is kept for update and deregister.
pub fn (mut c Client) register() ! {
	query := 'ep=${c.endpoint}&lt=${i64(c.lifetime / time.second)}&lwm2m=1.1&b=${c.binding}'
	payload := c.link_format()
	response := c.coap_client.request(coap.code_post, '/rd', coap.RequestOptions{
		query:          query
		payload:        payload.bytes()
		content_format: ?u16(coap.format_application_link_format)
	})!
	if response.code != coap.code_created {
		return err_registration_rejected
	}
	mut location := []string{}
	for option in response.options {
		if option.number == coap.opt_location_path {
			location << option.value.bytestr()
		}
	}
	if location.len == 0 {
		return err_no_location
	}
	c.location_path = location
}

// update refreshes the registration: a POST to the registered Location-Path,
// answered with 2.04 Changed.
pub fn (mut c Client) update() ! {
	if c.location_path.len == 0 {
		return err_not_registered
	}
	response := c.coap_client.post(c.location(), []u8{}, none)!
	if response.code != coap.code_changed {
		return err_update_rejected
	}
}

// deregister ends the registration: a DELETE on the registered Location-Path,
// answered with 2.02 Deleted. The location is cleared afterwards.
pub fn (mut c Client) deregister() ! {
	if c.location_path.len == 0 {
		return err_not_registered
	}
	response := c.coap_client.delete(c.location())!
	if response.code != coap.code_deleted {
		return err_deregister_rejected
	}
	c.location_path = []string{}
}

// serve binds the CoAP server on local_port and answers server-initiated
// requests on the object tree from a background thread. It returns once the
// port is bound. stop ends it.
pub fn (mut c Client) serve() ! {
	if c.serving {
		return err_already_serving
	}
	state := c.state
	handler := fn [state] (request coap.Message, addr net.Addr) coap.Message {
		return handle_request(request, addr, state)
	}
	mut server := coap.new_server('0.0.0.0:${c.local_port}', handler, coap.ServerOptions{})!
	mut paths := []string{}
	state.mu.lock()
	for object in state.objects.objects {
		paths << '/${object.id}'
		for instance in object.instances {
			paths << '/${object.id}/${instance.id}'
			for resource in instance.resources {
				paths << '/${object.id}/${instance.id}/${resource.id}'
			}
		}
	}
	state.mu.unlock()
	for path in paths {
		server.set_observable(path)
	}
	state.mu.lock()
	c.state.server = server
	state.mu.unlock()
	c.state.serve_done.add(1)
	spawn serve_coap(mut server, state)
	c.serving = true
}

// serve_coap runs the CoAP server loop and reports its end to stop.
fn serve_coap(mut server coap.Server, state &ClientState) {
	server.serve() or {}
	state.serve_done.done()
}

// stop ends the CoAP server started by serve and waits for its thread. It is a
// no-op when the client is not serving.
pub fn (mut c Client) stop() {
	if !c.serving {
		return
	}
	c.state.mu.lock()
	server := c.state.server
	c.state.server = unsafe { nil }
	c.state.mu.unlock()
	if server != unsafe { nil } {
		server.stop()
	}
	c.state.serve_done.wait()
	c.serving = false
}

// notification_payload encodes the current value at path for a notification:
// text for a resource, TLV for an object or instance.
fn (c &Client) notification_payload(path string) !([]u8, ?u16) {
	c.state.mu.lock()
	defer {
		c.state.mu.unlock()
	}
	ids := parse_path(path)!
	if ids.len == 3 {
		value := c.state.objects.find(path)!
		if value !is MultiResource {
			text := value_to_text(value)!
			return text.bytes(), ?u16(coap.format_text_plain)
		}
	}
	tlv := c.state.objects.to_tlv(path)!
	return tlv, ?u16(format_lwm2m_tlv)
}

// notify sends the current value at path to the peers observing it and returns
// how many were notified. The path must be served and observable.
pub fn (mut c Client) notify(path string) !int {
	if !c.serving {
		return err_not_serving
	}
	payload, content_format := c.notification_payload(path)!
	c.state.mu.lock()
	server := c.state.server
	c.state.mu.unlock()
	if server == unsafe { nil } {
		return err_not_serving
	}
	return server.notify(path, payload, content_format)!
}
