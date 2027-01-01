module mdns

import time

fn test_name_roundtrip() ! {
	bytes := encode_name('_http._tcp.local.')!
	name, pos := decode_name(bytes, 0)!
	assert name == '_http._tcp.local.'
	assert pos == bytes.len
	// A root name is a single zero byte.
	root := encode_name('')!
	assert root == [u8(0)]
	decoded_root, _ := decode_name(root, 0)!
	assert decoded_root == '.'
}

fn test_name_compression() ! {
	first := encode_name('example.local.')!
	mut data := first.clone()
	data << u8(1)
	data << u8(`x`)
	data << u8(0xc0)
	data << u8(0)
	name, pos := decode_name(data, first.len)!
	assert name == 'x.example.local.'
	assert pos == data.len
}

fn test_name_pointer_loop_is_rejected() {
	data := [u8(0xc0), 0x00]
	decode_name(data, 0) or {
		assert err.msg().len > 0
		return
	}
	assert false, 'looping pointer was followed'
}

fn test_message_roundtrip() ! {
	m := Message{
		flags:       flag_response | flag_authoritative
		questions:   [Question{
			name:  '_test._tcp.local.'
			qtype: rtype_any
		}]
		answers:     [ptr_record('_test._tcp.local.', 'dev._test._tcp.local.', ttl_other)!]
		additionals: [
			srv_record('dev._test._tcp.local.', 'host.local.', 8080, ttl_host)!,
			txt_record('dev._test._tcp.local.', {
				'a': 'b'
			}, ttl_other),
			a_record('host.local.', '192.168.1.5', ttl_host)!,
		]
	}
	decoded := decode(m.encode()!)!
	assert decoded.flags == m.flags
	assert decoded.questions.len == 1
	assert decoded.questions[0].name == '_test._tcp.local.'
	assert decoded.questions[0].qtype == rtype_any
	assert decoded.answers.len == 1
	assert decoded.answers[0].ptr_target()! == 'dev._test._tcp.local.'
	assert decoded.additionals.len == 3
	assert decoded.additionals[0].srv_port()! == 8080
	assert decoded.additionals[0].srv_target()! == 'host.local.'
	assert decoded.additionals[1].txt_entries()!['a'] == 'b'
	assert decoded.additionals[2].a_address()! == '192.168.1.5'
}

fn test_malformed_messages_are_rejected() {
	if _ := decode([u8(0), 1, 2]) {
		assert false, 'short message decoded'
	}
	// Header declares one question but no bytes follow.
	if _ := decode([u8(0), 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0]) {
		assert false, 'missing question decoded'
	}
	// A label length that runs past the end.
	if _ := decode([u8(0), 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 5, `a`]) {
		assert false, 'truncated label decoded'
	}
}

fn run_responder(mut responder Responder) {
	responder.run() or {}
}

fn test_browse_finds_service() ! {
	mut responder := new_responder(ResponderOptions{
		port:           0
		interface_addr: '127.0.0.1'
	})!
	port := responder.port()
	responder.add_service(Service{
		instance:  r'Unit.Test\desk'
		kind:      '_test._tcp'
		host:      'test-host'
		port:      8080
		addresses: ['127.0.0.1']
		txt:       {
			'a': 'b'
		}
	})
	spawn run_responder(mut responder)
	defer {
		responder.stop()
	}
	found := browse('_test._tcp', BrowseOptions{
		port:           port
		timeout:        1500 * time.millisecond
		interface_addr: '127.0.0.1'
	})!
	assert found.len == 1, '${found}'
	service := found[0]
	assert service.instance == r'Unit.Test\desk'
	assert service.kind == '_test._tcp'
	assert service.host == 'test-host.local.'
	assert service.port == 8080
	assert '127.0.0.1' in service.addresses
	assert service.txt['a'] == 'b'
}

fn test_name_limits_and_record_boundaries() ! {
	if _, _ := decode_name([u8(0)], -1) {
		assert false, 'negative offset accepted'
	}
	if _ := encode_name(('a'.repeat(63) + '.').repeat(4)) {
		assert false, 'oversized name accepted'
	}
	if _ := a_record('host.local.', 'abc.2.3.4', 1) {
		assert false, 'nonnumeric address accepted'
	}
	wire := [u8(1), `a`, 0, 0xc0, 0]
	assert decode_rdata(wire, 3, 2, rtype_ptr)! == wire[..3]
	if _ := decode_rdata(wire, 3, 1, rtype_ptr) {
		assert false, 'compression pointer exceeded the record length'
	}
	if _ := decode_rdata(wire, 0, 4, rtype_ptr) {
		assert false, 'trailing record data accepted'
	}
}

fn test_service_cache_flush_only_on_unique_records() ! {
	service := Service{
		instance:  'Printer'
		kind:      '_printer._tcp'
		host:      'test'
		port:      8080
		addresses: ['127.0.0.1']
	}
	records := service.records()!
	assert records.len == 4
	assert records[0].rtype == rtype_ptr
	assert records[0].cls == class_in
	for record in records[1..] {
		assert record.cls == (class_in | cache_flush_bit)
	}
}

fn test_dotted_instance_is_one_label() ! {
	instance := r'Printer.1\Office'
	service := Service{ instance: instance, kind: '_printer._tcp', host: 'test', port: 80 }
	records := service.records()!
	packet := Message{ answers: records }.encode()!
	decoded := decode(packet)!
	data := decoded.answers[0].data
	assert data[0] == instance.len
	assert data[1..1 + instance.len].bytestr() == instance
	assert decoded.answers[0].ptr_target()! == decoded.answers[1].name
	assert decoded.answers[1].name == decoded.answers[2].name
}

fn test_txt_entries_ignores_empty_keys() ! {
	record := Record{
		rtype: rtype_txt
		data:  '\x02=x\x03a=b\x04flag\x02c='.bytes()
	}
	entries := record.txt_entries()!
	assert entries.len == 3
	assert entries['a'] == 'b'
	assert 'flag' in entries && entries['flag'] == ''
	assert 'c' in entries && entries['c'] == ''
}

fn test_txt_entries_first_value_wins_case_insensitively() ! {
	record := Record{
		rtype: rtype_txt
		data:  '\x02=x\x08Path=/v1\x08path=/v2\x08PATH=/v3\x04flag\x08Flag=val\x05flag=\x04a=12\x03a=9\x04b=ok\x01b\x06empty=\x09EMPTY=val\x05Empty\x07Caf\xc3\xa9=1\x07caf\xc3\xa9=2\x07CAF\xc3\x89=3'.bytes()
	}
	entries := record.txt_entries()!
	assert entries == {
		'Path':        '/v1'
		'flag':        ''
		'a':           '12'
		'b':           'ok'
		'empty':       ''
		'Caf\xc3\xa9': '1'
		'CAF\xc3\x89': '3'
	}
}
