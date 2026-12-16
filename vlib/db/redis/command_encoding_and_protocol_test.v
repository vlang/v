module redis

import net
import time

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
