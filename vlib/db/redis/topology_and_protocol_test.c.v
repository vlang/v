module redis

import math
import net
import time

struct TopologyStep {
	args       []string
	reply      string
	disconnect bool
}

struct TopologySession {
	steps []TopologyStep
}

fn topology_server(mut listener net.TcpListener, sessions []TopologySession) ! {
	defer { listener.close() or {} }
	for session in sessions {
		mut conn := listener.accept()!
		conn.set_read_timeout(2 * time.second)
		mut db := DB{ version: 3, conn: conn }
		for step in session.steps {
			actual := string_values(db.read_response()!, 'mock server')!
			if actual != step.args {
				db.close() or {}
				return error('expected ${step.args}, received ${actual}')
			}
			if step.disconnect { break }
			conn.write_string(step.reply)!
		}
		db.close() or {}
	}
}

fn topology_listener() !&net.TcpListener {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(2 * time.second)
	return listener
}

fn topology_bulk(value string) string {
	return '$${value.len}\r\n${value}\r\n'
}

fn topology_master_address(port u16) string {
	return '*2\r\n' + topology_bulk('127.0.0.1') + topology_bulk(port.str())
}

fn topology_slots(port u16) string {
	return '*1\r\n*3\r\n:0\r\n:16383\r\n*2\r\n' + topology_bulk('127.0.0.1') + ':${port}\r\n'
}

fn topology_config(port u16) Config {
	return Config{ host: '127.0.0.1', port: port, read_timeout: time.second, write_timeout: time.second }
}

fn topology_hello() TopologyStep {
	return TopologyStep{ args: ['HELLO', '3'], reply: '+OK\r\n' }
}

fn topology_role() TopologyStep {
	return TopologyStep{ args: ['ROLE'], reply: '*3\r\n$6\r\nmaster\r\n:0\r\n*0\r\n' }
}

fn test_cluster_hash_tag_vectors() {
	// CRC16/XMODEM check value 0x31c3, reduced modulo the 16384 cluster slots.
	assert hash_slot('123456789') == 12739
	assert hash_slot('foo') == 12182
	assert hash_slot('bar') == 5061
	assert hash_slot('foo{bar}{zap}') == 5061
	assert hash_slot('{user}:one') == 5474
	assert hash_slot('{user}:two') == 5474
	// An empty first tag or an unmatched opening brace hashes the entire key.
	assert hash_slot('foo{}{bar}') == 8363
	assert hash_slot('a{') == 14311
	assert hash_slot('{}') == 15257
	assert hash_slot('') == 0
}

fn test_cluster_moved_updates_route_and_reuses_connection() {
	mut seed := topology_listener()!
	mut target := topology_listener()!
	seed_port := seed.addr()!.port()!
	target_port := target.addr()!.port()!
	seed_worker := spawn topology_server(mut seed, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: topology_slots(seed_port) },
			TopologyStep{ args: ['GET', 'foo'], reply: '-MOVED 12182 127.0.0.1:${target_port}\r\n' },
		]
	}])
	target_worker := spawn topology_server(mut target, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['GET', 'foo'], reply: topology_bulk('moved') },
			TopologyStep{ args: ['GET', 'foo'], reply: topology_bulk('cached') },
			TopologyStep{ args: ['SET', 'foo', 'value'], reply: '+OK\r\n' },
		]
	}])
	mut cluster := connect_cluster([topology_config(seed_port)])!
	defer { cluster.close() or {} }
	assert cluster.get[string]('foo')! == 'moved'
	assert cluster.slots[12182] == '127.0.0.1:${target_port}'
	assert cluster.get[string]('foo')! == 'cached'
	assert cluster.set('foo', 'value')! == 'OK'
	assert cluster.nodes.len == 2
	seed_worker.wait()!
	target_worker.wait()!
}

fn test_cluster_ask_sends_asking_without_changing_route() {
	mut seed := topology_listener()!
	mut target := topology_listener()!
	seed_port := seed.addr()!.port()!
	target_port := target.addr()!.port()!
	seed_worker := spawn topology_server(mut seed, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: topology_slots(seed_port) },
			TopologyStep{ args: ['GET', 'foo'], reply: '-ASK 12182 127.0.0.1:${target_port}\r\n' },
			TopologyStep{ args: ['GET', 'foo'], reply: topology_bulk('original') },
		]
	}])
	target_worker := spawn topology_server(mut target, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['ASKING'], reply: '+OK\r\n' },
			TopologyStep{ args: ['GET', 'foo'], reply: topology_bulk('temporary') },
		]
	}])
	mut cluster := connect_cluster([topology_config(seed_port)])!
	defer { cluster.close() or {} }
	assert cluster.get[string]('foo')! == 'temporary'
	assert cluster.slots[12182] == '127.0.0.1:${seed_port}'
	assert cluster.get[string]('foo')! == 'original'
	seed_worker.wait()!
	target_worker.wait()!
}

fn test_cluster_slot_discovery_rejects_invalid_ranges() {
	mut seed := topology_listener()!
	port := seed.addr()!.port()!
	worker := spawn topology_server(mut seed, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: '*1\r\n*3\r\n:0\r\n:16384\r\n*2\r\n$9\r\n127.0.0.1\r\n:6379\r\n' },
		]
	}])
	if mut cluster := connect_cluster([topology_config(port)]) {
		cluster.close() or {}
		assert false, 'invalid slot range accepted'
	} else {
		assert err is ConnectionError
		assert err.msg().contains('invalid cluster slot range')
	}
	worker.wait()!
}

fn test_cluster_rejects_a_nonnumeric_redirect_slot() {
	mut seed := topology_listener()!
	port := seed.addr()!.port()!
	worker := spawn topology_server(mut seed, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: topology_slots(port) },
			TopologyStep{ args: ['GET', 'foo'], reply: '-MOVED invalid 127.0.0.1:${port}\r\n' },
		]
	}])
	mut cluster := connect_cluster([topology_config(port)])!
	defer { cluster.close() or {} }
	if value := cluster.get[string]('foo') {
		assert false, 'invalid redirect was accepted: ${value}'
	} else {
		assert err is ProtocolError
	}
	worker.wait()!
}

fn test_cluster_discovers_slots_from_the_next_available_seed() {
	mut first := topology_listener()!
	mut second := topology_listener()!
	first_port := first.addr()!.port()!
	second_port := second.addr()!.port()!
	first_worker := spawn topology_server(mut first, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: '-ERR cluster discovery unavailable\r\n' },
		]
	}])
	second_worker := spawn topology_server(mut second, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['CLUSTER', 'SLOTS'], reply: topology_slots(second_port) },
			TopologyStep{ args: ['GET', 'foo'], reply: topology_bulk('second seed') },
		]
	}])
	mut cluster := connect_cluster([topology_config(first_port), topology_config(second_port)])!
	defer { cluster.close() or {} }
	assert cluster.get[string]('foo')! == 'second seed'
	first_worker.wait()!
	second_worker.wait()!
}

fn test_sentinel_readonly_rediscovery_verifies_master_role() {
	mut sentinel := topology_listener()!
	mut old_master := topology_listener()!
	mut new_master := topology_listener()!
	sentinel_port := sentinel.addr()!.port()!
	old_port := old_master.addr()!.port()!
	new_port := new_master.addr()!.port()!
	sentinel_worker := spawn topology_server(mut sentinel, [
		TopologySession{
			steps: [topology_hello(),
				TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(old_port) }]
		},
		TopologySession{
			steps: [topology_hello(),
				TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(new_port) }]
		},
	])
	old_worker := spawn topology_server(mut old_master, [TopologySession{
		steps: [
			topology_hello(),
			topology_role(),
			TopologyStep{ args: ['SET', 'key', 'value'], reply: '-READONLY You cannot write against a read only replica.\r\n' },
		]
	}])
	new_worker := spawn topology_server(mut new_master, [TopologySession{
		steps: [
			topology_hello(),
			topology_role(),
			TopologyStep{ args: ['SET', 'key', 'value'], reply: '+OK\r\n' },
			TopologyStep{ args: ['GET', 'key'], reply: topology_bulk('value') },
		]
	}])
	mut client := connect_sentinel(
		sentinels:     [topology_config(sentinel_port)]
		master_name:   'test-master'
		master_config: topology_config(6379)
	)!
	defer { client.close() or {} }
	assert client.cmd('SET', 'key', 'value')! as string == 'OK'
	assert (client.cmd('GET', 'key')! as []u8).bytestr() == 'value'
	sentinel_worker.wait()!
	old_worker.wait()!
	new_worker.wait()!
}

fn test_sentinel_transport_failure_does_not_replay_a_write() {
	mut sentinel := topology_listener()!
	mut old_master := topology_listener()!
	mut new_master := topology_listener()!
	sentinel_port := sentinel.addr()!.port()!
	old_port := old_master.addr()!.port()!
	new_port := new_master.addr()!.port()!
	sentinel_worker := spawn topology_server(mut sentinel, [
		TopologySession{
			steps: [topology_hello(),
				TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(old_port) }]
		},
		TopologySession{
			steps: [topology_hello(),
				TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(new_port) }]
		},
	])
	old_worker := spawn topology_server(mut old_master, [TopologySession{
		steps: [
			topology_hello(),
			topology_role(),
			TopologyStep{ args: ['INCR', 'counter'], disconnect: true },
		]
	}])
	new_worker := spawn topology_server(mut new_master, [TopologySession{
		steps: [
			topology_hello(),
			topology_role(),
			TopologyStep{ args: ['GET', 'counter'], reply: topology_bulk('1') },
		]
	}])
	mut client := connect_sentinel(
		sentinels:     [topology_config(sentinel_port)]
		master_name:   'test-master'
		master_config: topology_config(6379)
	)!
	defer { client.close() or {} }
	if value := client.cmd('INCR', 'counter') {
		assert false, 'transport failure was hidden: ${value}'
	} else {
		assert err is ConnectionError
	}
	assert (client.cmd('GET', 'counter')! as []u8).bytestr() == '1'
	sentinel_worker.wait()!
	old_worker.wait()!
	new_worker.wait()!
}

fn test_sentinel_skips_a_discovered_replica() {
	mut first_sentinel := topology_listener()!
	mut second_sentinel := topology_listener()!
	mut replica := topology_listener()!
	mut master := topology_listener()!
	first_port := first_sentinel.addr()!.port()!
	second_port := second_sentinel.addr()!.port()!
	replica_port := replica.addr()!.port()!
	master_port := master.addr()!.port()!
	first_worker := spawn topology_server(mut first_sentinel, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(replica_port) },
		]
	}])
	second_worker := spawn topology_server(mut second_sentinel, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['SENTINEL', 'GET-MASTER-ADDR-BY-NAME', 'test-master'], reply: topology_master_address(master_port) },
		]
	}])
	replica_worker := spawn topology_server(mut replica, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['ROLE'], reply: '*1\r\n$5\r\nslave\r\n' },
		]
	}])
	master_worker := spawn topology_server(mut master, [TopologySession{
		steps: [
			topology_hello(),
			topology_role(),
			TopologyStep{ args: ['PING'], reply: '+PONG\r\n' },
		]
	}])
	mut client := connect_sentinel(
		sentinels:     [topology_config(first_port), topology_config(second_port)]
		master_name:   'test-master'
		master_config: topology_config(6379)
	)!
	defer { client.close() or {} }
	assert client.cmd('PING')! as string == 'PONG'
	first_worker.wait()!
	second_worker.wait()!
	replica_worker.wait()!
	master_worker.wait()!
}

fn protocol_db_with_response(response string, version int) !DB {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	address := listener.addr()!
	mut client := net.dial_tcp(address.str())!
	client.set_read_timeout(time.second)
	mut server := listener.accept()!
	defer { server.close() or {} }
	server.write_string(response)!
	return DB{
		version: version
		conn:    client
	}
}

fn test_resp3_null_does_not_consume_next_response() {
	mut db := protocol_db_with_response('_\r\n+PONG\r\n', 3)!
	defer { db.close() or {} }
	assert db.read_response()! is RedisNull
	assert db.read_response()! as string == 'PONG'
}

fn test_resp3_double_parses_special_values_and_rejects_invalid_text() {
	mut db := protocol_db_with_response(',inf\r\n,-inf\r\n,nan\r\n,1.5\r\n,not-a-number\r\n', 3)!
	defer { db.close() or {} }
	assert math.is_inf(db.read_response()! as f64, 1)
	assert math.is_inf(db.read_response()! as f64, -1)
	assert math.is_nan(db.read_response()! as f64)
	assert db.read_response()! as f64 == 1.5
	if value := db.read_response() {
		assert false, 'invalid RESP3 double was accepted as ${value}'
	} else {
		assert err is ProtocolError
	}
}

fn test_score_values_parse_special_values_and_reject_invalid_text() {
	for version in [2, 3] {
		mut listener := topology_listener()!
		port := listener.addr()!.port()!
		hello_reply := if version == 3 {
			topology_hello().reply
		} else {
			"-ERR unknown command 'HELLO'\r\n"
		}
		inf_reply := if version == 3 { ',inf\r\n' } else { topology_bulk('inf') }
		neginf_reply := if version == 3 { ',-inf\r\n' } else { topology_bulk('-inf') }
		invalid_reply := if version == 3 {
			',not-a-number\r\n'
		} else {
			topology_bulk('not-a-number')
		}
		worker := spawn topology_server(mut listener, [TopologySession{
			steps: [
				TopologyStep{ args: ['HELLO', '3'], reply: hello_reply },
				TopologyStep{ args: ['ZSCORE', 'z', 'a'], reply: inf_reply },
				TopologyStep{ args: ['ZSCORE', 'z', 'b'], reply: neginf_reply },
				TopologyStep{ args: ['ZSCORE', 'z', 'c'], reply: invalid_reply },
			]
		}])
		mut db := connect(topology_config(port))!
		assert math.is_inf(db.zscore('z', 'a')!, 1)
		assert math.is_inf(db.zscore('z', 'b')!, -1)
		if score := db.zscore('z', 'c') {
			assert false, 'invalid score was accepted as ${score}'
		} else {
			assert err is ProtocolError
		}
		db.close() or {}
		worker.wait()!
	}
}

fn test_float_command_values_parse_special_values_and_reject_invalid_text() {
	for version in [2, 3] {
		mut listener := topology_listener()!
		port := listener.addr()!.port()!
		hello_reply := if version == 3 {
			topology_hello().reply
		} else {
			"-ERR unknown command 'HELLO'\r\n"
		}
		inf_reply := if version == 3 { ',inf\r\n' } else { topology_bulk('inf') }
		invalid_reply := if version == 3 {
			',not-a-number\r\n'
		} else {
			topology_bulk('not-a-number')
		}
		worker := spawn topology_server(mut listener, [TopologySession{
			steps: [
				TopologyStep{ args: ['HELLO', '3'], reply: hello_reply },
				TopologyStep{ args: ['INCRBYFLOAT', 'k', '1.0'], reply: inf_reply },
				TopologyStep{ args: ['GEODIST', 'g', 'a', 'b', 'm'], reply: inf_reply },
				TopologyStep{ args: ['INCRBYFLOAT', 'k', '1.0'], reply: invalid_reply },
			]
		}])
		mut db := connect(topology_config(port))!
		assert math.is_inf(db.incrbyfloat('k', 1)!, 1)
		assert math.is_inf(db.geodist('g', 'a', 'b', .m)!, 1)
		if value := db.incrbyfloat('k', 1) {
			assert false, 'invalid float was accepted as ${value}'
		} else {
			assert err is ProtocolError
		}
		db.close() or {}
		worker.wait()!
	}
}

fn test_resp3_array_preserves_null_and_empty_bulk_string() {
	mut db := protocol_db_with_response('*3\r\n$5\r\nfirst\r\n_\r\n$0\r\n\r\n+OK\r\n',
		3)!
	defer { db.close() or {} }
	values := db.read_response()! as []RedisValue
	assert values.len == 3
	assert values[0] as []u8 == 'first'.bytes()
	assert values[1] is RedisNull
	assert values[2] as []u8 == []u8{}
	assert db.read_response()! as string == 'OK'
}

fn test_resp3_attribute_frame_is_consumed_before_the_reply() {
	// The attribute annotates the reply, so the reply itself must still be returned
	// and the stream must stay in sync for the next read.
	mut db := protocol_db_with_response('|1\r\n$3\r\nttl\r\n:60\r\n+PONG\r\n+OK\r\n', 3)!
	defer { db.close() or {} }
	assert db.read_response()! as string == 'PONG'
	assert db.read_response()! as string == 'OK'
}

fn test_resp3_nested_attribute_frames_are_consumed() {
	// The outer attribute's value is itself an attribute annotated reply (:42);
	// the outer attribute then annotates :7, which is what the caller receives.
	mut db := protocol_db_with_response('|1\r\n$1\r\na\r\n|1\r\n$1\r\nb\r\n:1\r\n:42\r\n:7\r\n', 3)!
	defer { db.close() or {} }
	assert db.read_response()! as i64 == 7
}

fn test_resp3_attribute_value_can_be_an_aggregate() {
	mut db := protocol_db_with_response('|1\r\n$1\r\na\r\n*2\r\n:1\r\n:2\r\n$3\r\nfoo\r\n', 3)!
	defer { db.close() or {} }
	assert (db.read_response()! as []u8).bytestr() == 'foo'
}

fn test_resp3_attribute_before_error_reply() {
	mut db := protocol_db_with_response('|0\r\n-ERR boom\r\n', 3)!
	defer { db.close() or {} }
	db.read_response() or {
		assert err is CommandError
		return
	}
	assert false, 'error reply behind an attribute was not reported'
}

fn test_resp3_attribute_is_rejected_in_resp2_mode() {
	mut db := protocol_db_with_response('|0\r\n+PONG\r\n', 2)!
	defer { db.close() or {} }
	db.read_response() or {
		assert err is ProtocolError
		return
	}
	assert false, 'RESP3 attribute frame was accepted in RESP2 mode'
}

fn test_resp3_null_requires_crlf_terminator() {
	for frame in ['_x\r\n', '_\r'] {
		mut db := protocol_db_with_response(frame, 3)!
		defer { db.close() or {} }
		db.read_response() or {
			continue
		}
		assert false, 'malformed null frame was accepted'
	}
}

fn test_resp2_null_bulk_string_and_resp3_null_rejection() {
	mut db := protocol_db_with_response('$-1\r\n', 2)!
	defer { db.close() or {} }
	assert db.read_response()! is RedisNull
	mut resp2_db := protocol_db_with_response('_\r\n', 2)!
	defer { resp2_db.close() or {} }
	resp2_db.read_response() or {
		assert err.msg().contains('unknown response prefix')
		return
	}
	assert false, 'RESP3 null frame was accepted in RESP2 mode'
}

fn test_resp_null_markers_are_still_accepted() {
	for frame in ['$-1\r\n', '*-1\r\n'] {
		mut db := protocol_db_with_response(frame, 2)!
		assert db.read_response()! is RedisNull
		db.close() or {}
	}
}

fn test_resp_lengths_below_null_are_protocol_errors() {
	// -1 is the RESP null marker; any other negative length used to reach an
	// allocation (e.g. `[]u8{len: -2}`) and panic the process.
	for frame in ['$-2\r\n', '*-2\r\n', '%-2\r\n', '~-2\r\n', '>-2\r\n'] {
		mut db := protocol_db_with_response(frame, 3)!
		if value := db.read_response() {
			assert false, 'invalid length in ${frame} was accepted: ${value}'
		} else {
			assert err is ProtocolError
		}
		db.close() or {}
	}
}

fn protocol_send_large_response(mut server net.TcpConn, response string) {
	defer { server.close() or {} }
	server.write_string(response) or { panic(err) }
}

// protocol_db_with_large_response writes `response` from a separate thread, so a reply larger
// than the socket buffers can be read while it is still being sent.
fn protocol_db_with_large_response(response string, version int) !(DB, thread) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	address := listener.addr()!
	mut client := net.dial_tcp(address.str())!
	client.set_read_timeout(10 * time.second)
	mut server := listener.accept()!
	server.set_write_timeout(10 * time.second)
	writer := spawn protocol_send_large_response(mut server, response)
	return DB{
		version: version
		conn:    client
	}, writer
}

fn test_resp_aggregates_with_more_than_a_million_elements_are_accepted() {
	// Redis does not limit the element count of a reply: LRANGE, KEYS, SMEMBERS or HGETALL on a
	// large data set return more than 1M elements.
	count := 1_048_586
	for prefix in ['*', '~'] {
		mut db, writer := protocol_db_with_large_response('${prefix}${count}\r\n' +
			':1\r\n'.repeat(count), 3)!
		value := db.read_response()!
		elements := match value {
			[]RedisValue { value }
			RedisSet { value.elements }
			else { []RedisValue{} }
		}
		assert elements.len == count
		assert elements[0] as i64 == 1
		assert elements[count - 1] as i64 == 1
		writer.wait()
		db.close() or {}
	}
}

fn test_resp_large_bulk_string_is_read_completely() {
	payload := 'abcdefgh'.repeat(40_000) // larger than the initial payload buffer
	mut db, writer := protocol_db_with_large_response('$${payload.len}\r\n${payload}\r\n', 2)!
	assert db.read_response()! as []u8 == payload.bytes()
	writer.wait()
	db.close() or {}
}

fn test_resp_announced_lengths_beyond_the_sent_data_are_errors() {
	// A huge announced length must neither be truncated to a small `int` (2^32 + 3 used to read
	// just `abc`) nor allocate the announced size before the data arrives.
	for frame in ['$4294967299\r\nabc\r\n', '!4294967299\r\nabc\r\n', '=4294967299\r\ntxt:abc\r\n',
		'$1099511627776\r\nabc\r\n'] {
		mut db := protocol_db_with_response(frame, 3)!
		if value := db.read_response() {
			assert false, 'truncated payload in ${frame} was accepted: ${value}'
		}
		db.close() or {}
	}
}

fn protocol_send_fragmented_empty_suffix(mut server net.TcpConn) {
	defer { server.close() or {} }
	// Give the reader time to consume the first terminator byte on its own.
	time.sleep(10 * time.millisecond)
	server.write_string('\n+PONG\r\n') or { panic(err) }
}

fn test_empty_bulk_string_accepts_fragmented_terminator() {
	for version in [2, 3] {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { listener.close() or {} }
		address := listener.addr()!
		mut client := net.dial_tcp(address.str())!
		client.set_read_timeout(2 * time.second)
		mut server := listener.accept()!
		server.set_write_timeout(2 * time.second)
		server.write_string('$0\r\n\r')!
		mut db := DB{ version: version, conn: client }
		defer { db.close() or {} }
		writer := spawn protocol_send_fragmented_empty_suffix(mut server)
		assert db.read_response()! as []u8 == []u8{}
		assert db.read_response()! as string == 'PONG'
		writer.wait()
	}
}

fn test_command_encoding_preserves_binary_arguments() {
	mut db := DB{}
	db.pipeline_start()
	payload := [u8(0), `\r`, `\n`, 0xff]
	assert db.set('key\r\n', payload)! == ''
	mut expected := '*3\r\n$3\r\nSET\r\n$5\r\nkey\r\n\r\n$4\r\n'.bytes()
	expected << payload
	expected << '\r\n'.bytes()
	assert db.pipeline_buffer == expected
	assert db.pipeline_cmd_count == 1
	assert db.get[[]u8]('key\r\n')! == []u8{}
	assert db.pipeline_cmd_count == 2
	assert db.pipeline_buffer[expected.len..] == '*2\r\n$3\r\nGET\r\n$5\r\nkey\r\n\r\n'.bytes()
}

fn test_hgetall_preserves_unsigned_values() {
	mut listener := topology_listener()!
	port := listener.addr()!.port()!
	pair := topology_bulk('n') + topology_bulk('18446744073709551615')
	worker := spawn topology_server(mut listener, [TopologySession{
		steps: [
			topology_hello(),
			TopologyStep{ args: ['HGETALL', 'h'], reply: '*2\r\n' + pair },
			TopologyStep{ args: ['HGETALL', 'h'], reply: '%1\r\n' + pair },
		]
	}])
	mut db := connect(topology_config(port))!
	defer { db.close() or {} }
	array_reply := db.hgetall[u64]('h')!
	map_reply := db.hgetall[u64]('h')!
	assert array_reply['n'] == ~u64(0)
	assert map_reply['n'] == ~u64(0)
	worker.wait()!
}

fn test_existing_wrappers_queue_without_decoding_null_placeholder() {
	mut db := DB{}
	db.pipeline_start()
	assert db.del('key')! == 0
	assert db.incr('key')! == 0
	assert db.decr('key')! == 0
	assert db.hset('hash', {
		'field': 42
	})! == 0
	assert db.hget[int]('hash', 'field')! == 0
	assert db.hgetall[string]('hash')! == map[string]string{}
	assert !db.expire('key', 60)!
	assert db.pipeline_cmd_count == 7
}

fn test_unsupported_value_does_not_add_a_pipeline_command() {
	mut db := DB{}
	db.pipeline_start()
	db.set('key', true) or {
		assert err.msg().len > 0
		assert db.pipeline_cmd_count == 0
		assert db.pipeline_buffer.len == 0
		return
	}
	assert false, 'unsupported value was accepted'
}

fn test_unsupported_return_type_does_not_add_a_pipeline_command() {
	mut db := DB{}
	db.pipeline_start()
	db.get[bool]('key') or {
		assert err.msg().len > 0
		assert db.pipeline_cmd_count == 0
		assert db.pipeline_buffer.len == 0
		return
	}
	assert false, 'unsupported return type was accepted'
}

fn test_empty_hash_with_unsupported_value_type_does_not_queue() {
	mut db := DB{}
	db.pipeline_start()
	db.hset('hash', map[string]bool{}) or {
		assert err.msg().len > 0
		assert db.pipeline_cmd_count == 0
		assert db.pipeline_buffer.len == 0
		return
	}
	assert false, 'unsupported hash value type was accepted'
}

$if !windows {
	fn test_select_fd_is_supported_checks_fd_set_bounds() {
		assert !select_fd_is_supported(-2)
		assert select_fd_is_supported(C.FD_SETSIZE - 1)
		assert !select_fd_is_supported(C.FD_SETSIZE)
	}
}

$if windows {
	fn test_select_fd_is_supported_rejects_invalid_windows_socket_values() {
		assert !select_fd_is_supported(-1)
		assert !select_fd_is_supported(-2)
		assert select_fd_is_supported(0)
		// Winsock fd_set stores socket handles, not POSIX descriptor bit indices.
		assert select_fd_is_supported(4096)
	}
}

fn test_resp_line_boundaries() {
	payload := 'x'.repeat(20_000)
	for version in [2, 3] {
		response := '+\r\n+${payload}\r\n-${payload}\r\n:42\r\n+PONG\r\n'
		mut db, writer := protocol_db_with_large_response(response, version)!
		assert db.read_response()! as string == ''
		assert db.read_response()! as string == payload
		if _ := db.read_response() {
			assert false
		} else {
			assert err.msg() == payload
		}
		assert db.read_response()! as i64 == 42
		assert db.read_response()! as string == 'PONG'
		writer.wait()
		db.close() or {}
	}
}
