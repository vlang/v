module lwm2m

import net
import net.coap
import sync
import time

// FakeRequest is one request the fake LwM2M server received.
struct FakeRequest {
	code           u8
	path           string
	queries        []string
	payload        []u8
	content_format ?u16
}

// FakeServer records the requests of the LwM2M client and answers them like a
// minimal LwM2M server: 2.01 Created with a Location-Path for Register, 2.04
// Changed for Update and 2.02 Deleted for Deregister.
struct FakeServer {
mut:
	mu       &sync.Mutex = unsafe { nil }
	requests []FakeRequest
}

fn (mut f FakeServer) record(request FakeRequest) {
	f.mu.lock()
	f.requests << request
	f.mu.unlock()
}

fn (f &FakeServer) requests_snapshot() []FakeRequest {
	f.mu.lock()
	defer {
		f.mu.unlock()
	}
	return f.requests.clone()
}

fn (f &FakeServer) request_count() int {
	f.mu.lock()
	defer {
		f.mu.unlock()
	}
	return f.requests.len
}

fn fake_handler(request coap.Message, _addr net.Addr, state &FakeServer) coap.Message {
	mut queries := []string{}
	for option in request.options {
		if option.number == coap.opt_uri_query {
			queries << option.value.bytestr()
		}
	}
	state.record(FakeRequest{
		code:           request.code
		path:           request.uri_path()
		queries:        queries
		payload:        request.payload.clone()
		content_format: request.content_format()
	})
	path := request.uri_path()
	if path == '/rd' && request.code == coap.code_post {
		mut reply := coap.response(coap.code_created, []u8{}, none)
		reply.options << coap.string_option(coap.opt_location_path, 'rd')
		reply.options << coap.string_option(coap.opt_location_path, '1')
		return reply
	}
	if path == '/rd/1' {
		if request.code == coap.code_post {
			return coap.response(coap.code_changed, []u8{}, none)
		}
		if request.code == coap.code_delete {
			return coap.response(coap.code_deleted, []u8{}, none)
		}
	}
	return coap.response(coap.code_not_found, []u8{}, none)
}

fn fake_serve(mut server coap.Server) {
	server.serve() or {}
}

// port_of returns the port of a bound server address.
fn port_of(addr net.Addr) int {
	return addr.str().all_after_last(':').int()
}

// TestEnv is a fake LwM2M server and a served client on loopback.
struct TestEnv {
mut:
	fake   &FakeServer  = unsafe { nil }
	server &coap.Server = unsafe { nil }
	client &Client      = unsafe { nil }
}

fn sample_test_tree() ObjectTree {
	return ObjectTree{
		objects: [
			Object{
				id:        1
				instances: [Instance{
					id: 0
				}]
			},
			Object{
				id:        3
				instances: [
					Instance{
						id:        0
						resources: [
							Resource{
								id:    0
								value: ResourceValue(i64(21))
							},
							Resource{
								id:    1
								value: ResourceValue('tcp')
							},
							Resource{
								id:    2
								value: ResourceValue(true)
							},
							Resource{
								id:    4
								value: ResourceValue([]u8{})
							},
						]
					},
				]
			},
		]
	}
}

fn setup_env() !TestEnv {
	fake := &FakeServer{
		mu: sync.new_mutex()
	}
	handler := fn [fake] (request coap.Message, addr net.Addr) coap.Message {
		return fake_handler(request, addr, fake)
	}
	mut server := coap.new_server('127.0.0.1:0', handler, coap.ServerOptions{})!
	port := port_of(server.local_addr()!)
	spawn fake_serve(mut server)
	mut client := new_client(ClientOptions{
		server:   '127.0.0.1:${port}'
		endpoint: 'opencode-test'
		objects:  sample_test_tree()
		lifetime: 3600 * time.second
	})!
	client.serve()!
	return TestEnv{
		fake:   fake
		server: server
		client: client
	}
}

fn (mut env TestEnv) close() {
	env.client.stop()
	env.client.close() or {}
	env.server.stop()
}

// server_side returns a CoAP client towards the LwM2M client's serve port,
// playing the LwM2M server in the tests.
fn (mut env TestEnv) server_side() !&coap.Client {
	port := port_of(env.client.local_addr()!)
	return coap.new_client('127.0.0.1:${port}', coap.ClientOptions{
		timeout: time.second
	})
}

fn test_register_update_deregister() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	assert env.client.location() == '/rd/1'
	requests := env.fake.requests_snapshot()
	assert requests.len == 1
	registration := requests[0]
	assert registration.path == '/rd'
	assert registration.code == coap.code_post
	assert registration.payload == '</1/0>,</3/0>'.bytes()
	assert (registration.content_format or { u16(0) }) == coap.format_application_link_format
	assert 'ep=opencode-test' in registration.queries
	assert 'lt=3600' in registration.queries
	assert 'lwm2m=1.1' in registration.queries
	assert 'b=U' in registration.queries
	env.client.update()!
	env.client.deregister()!
	after := env.fake.requests_snapshot()
	assert after.len == 3
	assert after[1].code == coap.code_post
	assert after[1].path == '/rd/1'
	assert after[2].code == coap.code_delete
	assert after[2].path == '/rd/1'
	assert env.client.location() == ''
}

fn test_read_write_execute_discover() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	executed := chan []u8{cap: 1}
	env.client.on_execute('/3/0/4', fn [executed] (args []u8) ! {
		executed <- args
	})!
	mut server_side := env.server_side()!
	defer {
		server_side.close() or {}
	}
	// READ an instance: TLV.
	read := server_side.get('/3/0')!
	assert read.code == coap.code_content
	assert (read.content_format() or { u16(0) }) == format_lwm2m_tlv
	entries := decode_tlv(read.payload)!
	assert entries.len == 4
	assert entries[0].id == 0
	assert entries[0].value == [u8(21)]
	// READ a resource: text/plain.
	read_single := server_side.get('/3/0/1')!
	assert read_single.code == coap.code_content
	assert read_single.payload.bytestr() == 'tcp'
	assert (read_single.content_format() or { u16(0) }) == coap.format_text_plain
	// READ a whole object: TLV with one Object Instance entry.
	read_object := server_side.get('/3')!
	assert read_object.code == coap.code_content
	object_entries := decode_tlv(read_object.payload)!
	assert object_entries.len == 1
	assert object_entries[0].typ == .object_instance
	// WRITE a resource as text.
	write := server_side.put('/3/0/0', '42'.bytes(), ?u16(coap.format_text_plain))!
	assert write.code == coap.code_changed
	written := env.client.find('/3/0/0')!
	assert written is i64
	if written is i64 {
		assert written == 42
	}
	// WRITE an instance as TLV.
	instance_payload := encode_tlv([TlvEntry{
		typ:   .resource_with_value
		id:    0
		value: [u8(100)]
	}, TlvEntry{
		typ:   .resource_with_value
		id:    2
		value: [u8(0)]
	}])
	write_instance := server_side.put('/3/0', instance_payload, ?u16(format_lwm2m_tlv))!
	assert write_instance.code == coap.code_changed
	written_instance := env.client.find('/3/0/0')!
	if written_instance is i64 {
		assert written_instance == 100
	} else {
		assert false
	}
	written_bool := env.client.find('/3/0/2')!
	if written_bool is bool {
		assert !written_bool
	} else {
		assert false
	}
	// WRITE an object as TLV.
	object_payload := encode_tlv([TlvEntry{
		typ:      .object_instance
		id:       0
		children: [TlvEntry{
			typ:   .resource_with_value
			id:    0
			value: [u8(7)]
		}]
	}])
	write_object := server_side.put('/3', object_payload, ?u16(format_lwm2m_tlv))!
	assert write_object.code == coap.code_changed
	written_object := env.client.find('/3/0/0')!
	if written_object is i64 {
		assert written_object == 7
	} else {
		assert false
	}
	// EXECUTE the executable resource.
	execute := server_side.post('/3/0/4', 'reboot'.bytes(), none)!
	assert execute.code == coap.code_changed
	arguments := <-executed
	assert arguments.bytestr() == 'reboot'
	// EXECUTE a resource without a handler, and an unknown path.
	assert (server_side.post('/3/0/0', []u8{}, none)!).code == coap.code_method_not_allowed
	assert (server_side.post('/9/0/0', []u8{}, none)!).code == coap.code_not_found
	// DISCOVER the object.
	discover := server_side.get_with('/3', coap.RequestOptions{
		options: [coap.uint_option(coap.opt_accept, u32(coap.format_application_link_format))]
	})!
	assert discover.code == coap.code_content
	assert discover.payload.bytestr() == '</3>,</3/0>,</3/0/0>,</3/0/1>,</3/0/2>,</3/0/4>'
	// Unknown paths are 4.04.
	assert (server_side.get('/9/0/0')!).code == coap.code_not_found
}

fn test_observe_and_notify() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	mut observer := env.server_side()!
	defer {
		observer.close() or {}
	}
	notifications := chan string{cap: 4}
	mut handle := observer.observe('/3/0/0', fn [notifications] (msg coap.Message) {
		notifications <- msg.payload.bytestr()
	})!
	env.client.notify('/3/0/0')!
	select {
		first := <-notifications {
			assert first == '21'
		}
		2 * time.second {
			assert false, 'no notification received'
		}
	}
	env.client.set('/3/0/0', ResourceValue(i64(22)))!
	env.client.notify('/3/0/0')!
	select {
		second := <-notifications {
			assert second == '22'
		}
		2 * time.second {
			assert false, 'no second notification received'
		}
	}
	handle.cancel()!
}

fn client_create_fails(options ClientOptions) bool {
	_ := new_client(options) or { return true }
	return false
}

fn test_registration_requires_server() {
	assert client_create_fails(ClientOptions{
		endpoint: 'x'
	})
	assert client_create_fails(ClientOptions{
		server: '127.0.0.1:1'
	})
}
