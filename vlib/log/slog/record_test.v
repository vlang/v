module slog

import context
import io
import json2
import log
import math
import sync
import time

struct Capture {
mut:
	buf []u8
}

fn (mut c Capture) write(data []u8) !int {
	c.buf << data
	return data.len
}

fn (c &Capture) text() string {
	return c.buf.bytestr()
}

fn sattr(k string, v string) Attr {
	return Attr{ key: k, value: v }
}

fn iattr(k string, v i64) Attr {
	return Attr{ key: k, value: v }
}

fn fattr(k string, v f64) Attr {
	return Attr{ key: k, value: v }
}

fn strip_timestamp(s string) string {
	if s.len > 26 && s[4] == u8(45) {
		return s[26..]
	}
	return s
}

fn test_text_handler_plain_matches_legacy_format() {
	mut new_cap := &Capture{}
	nh := new_text_handler(io.Writer(new_cap), HandlerOptions{})
	nl := new_logger(nh)
	nl.info('hello')

	mut old_cap := &Capture{}
	mut old := log.Log{}
	old.set_output_stream(io.Writer(old_cap))
	old.info('hello')

	assert strip_timestamp(new_cap.text()) == strip_timestamp(old_cap.text())
}

fn test_text_handler_with_fields() {
	mut cap := &Capture{}
	h := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	l := new_logger(h)
	l.info('request', sattr('user', 'alice'), iattr('code', 42))
	out := cap.text()
	assert out.contains('request')
	assert out.contains('user=alice')
	assert out.contains('code=42')
}

fn test_json_handler_record() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	l := new_logger(h)
	l.info('hello', sattr('k', 'v'))
	out := cap.text().trim_space()
	decoded := json2.decode[map[string]string](out) or { panic('bad json: ${out} / ${err}') }
	assert decoded['time'] != ''
	assert decoded['level'] == 'info'
	assert decoded['msg'] == 'hello'
	assert decoded['k'] == 'v'
}

fn test_with_and_group() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	base := new_logger(h)
	child := base.with(sattr('service', 'api')).with_group('http')
	child.info('done', iattr('status', 200))
	out := cap.text()
	assert out.contains('"service":"api"')
	assert out.contains('"status":200')

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false })
	tl := new_logger(th).with(sattr('service', 'api')).with_group('http')
	tl.info('done', iattr('status', 200))
	assert tcap.text().contains(' service=api http.status=200'), tcap.text()
	assert !tcap.text().contains('http.service'), tcap.text()
}

fn test_level_filtering() {
	mut cap := &Capture{}
	mut var_level := new_level_var(.warn)
	h := new_json_handler_var(io.Writer(cap), HandlerOptions{}, var_level)
	l := new_logger(h)
	l.info('hidden')
	assert cap.text() == ''
	var_level.set(.info)
	l.info('visible')
	assert cap.text().contains('visible')
}

fn test_attrs_builder() {
	mut a := Attrs{}
	a.add(sattr('a', '1')).add(iattr('b', 2))
	assert a.values().len == 2
	assert a.values()[0].key == 'a'
	assert a.values()[1].key == 'b'
	a.clear()
	assert a.values().len == 0
	a.add(sattr('c', '3'))
	assert a.values().len == 1
	assert a.values()[0].key == 'c'
}

fn test_context_logging() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	l := new_logger(h)
	ctx := context.with_value(context.background(), 'trace', 'abc')
	l.info_context(ctx, 'with ctx')
	assert cap.text().contains('with ctx')
}

fn test_concurrent_logging() {
	mut cap := &Capture{}
	h := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	l := new_logger(h)
	mut wg := sync.new_waitgroup()
	for i in 0 .. 50 {
		wg.add(1)
		spawn fn (l &RecordLogger, wg &sync.WaitGroup, i int) {
			l.info('msg', iattr('i', i))
			wg.done()
		}(l, wg, i)
	}
	wg.wait()
	assert cap.text().split('\n').len >= 50
}

fn test_fixed_attrs_no_slice() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	l := new_logger(h)
	f := fixed2(sattr('k', 'v'), iattr('n', 7))
	l.log_fixed(.info, 'fixed', &f)
	out := cap.text()
	assert out.contains('"k":"v"')
	assert out.contains('"n":7')
	assert out.contains('"msg":"fixed"')
}

fn test_reserved_keys_are_ignored() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	l := new_logger(h)
	l.info('m', sattr('time', 'SPOOFED'), sattr('msg', 'SPOOFED'), sattr('level', 'SPOOFED'))
	out := cap.text()
	assert !out.contains('SPOOFED')
	decoded := json2.decode[map[string]string](out) or { panic('bad json: ${out}') }
	assert decoded['msg'] == 'm'
	assert decoded['level'] == 'info'

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false })
	tl := new_logger(th).with(sattr('time', 'SPOOFED'))
	f := fixed1(sattr('msg', 'SPOOFED'))
	tl.log_fixed(.info, 'm', &f)
	assert !tcap.text().contains('SPOOFED')
}

fn test_non_finite_float_is_null() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	l := new_logger(h)
	l.info('nan', Attr{ key: 'x', value: math.nan() })
	l.info('inf', Attr{ key: 'y', value: math.inf(1) })
	out := cap.text()
	assert out.contains('"x":null')
	assert out.contains('"y":null')
	decoded := json2.decode[map[string]string](out.split('\n')[0]) or { panic('bad json') }
	assert decoded['x'] == ''
}

fn test_attrs_grows_past_eight() {
	mut a := Attrs{}
	for i in 0 .. 12 {
		a.add(iattr('k${i}', i))
	}
	assert a.values().len == 12
	assert a.values()[11].key == 'k11'
	mut cap := &Capture{}
	h := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	new_logger(h).log_attrs(.info, 'built', &a)
	assert cap.text().contains('k11=11')
}

fn test_set_level_updates_level_var() {
	mut cap := &Capture{}
	lv := new_level_var(.warn)
	h := new_json_handler_var(io.Writer(cap), HandlerOptions{}, lv)
	set_handler_level(h, .debug)
	assert h.enabled(.debug)
}

fn test_direct_timestamp_matches_formatter() {
	t := time.utc()
	formats := [
		TimeFormat.tf_rfc3339_micro,
		TimeFormat.tf_ss_micro,
		TimeFormat.tf_ss_milli,
		TimeFormat.tf_ss,
		TimeFormat.tf_default,
		TimeFormat.tf_ymmdd,
		TimeFormat.tf_hhmmss,
	]
	for f in formats {
		mut buf := []u8{}
		assert append_timestamp(mut buf, t, f, false), 'format ${f} should be direct'
		assert buf.bytestr() == format_time(t, f, ''), 'format ${f} differs'
	}
}

fn test_global_structured_logger() {
	old := get_record_logger()
	defer { set_record_logger(old) }
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	set_record_logger(new_logger(h))
	get_record_logger().info('global', sattr('k', 'v'))
	assert cap.text().contains('"k":"v"')
}

fn test_attr_constructors() {
	assert str_attr('a', 'b') == Attr{ key: 'a', value: 'b' }
	assert int_attr('a', 5) == Attr{ key: 'a', value: i64(5) }
	assert float_attr('a', 1.5) == Attr{ key: 'a', value: f64(1.5) }
	assert bool_attr('a', true) == Attr{ key: 'a', value: true }
	// the module's own casts still resolve to the builtin types
	assert int(Level.warn) == 3
}

fn test_time_format_custom() {
	mut cap := &Capture{}
	opts := HandlerOptions{
		time_format:        .tf_custom_format
		custom_time_format: 'YYYY'
		color:              false
	}
	h := new_text_handler(io.Writer(cap), opts)
	l := new_logger(h)
	l.info('x')
	assert cap.text().trim_space().starts_with('${time.now().year.str()} [')
}

fn test_replace_attr_applies_to_every_attribute_source() {
	redact := fn (_ []string, a Attr) Attr {
		if a.key == 'token' {
			return Attr{}
		}
		return a
	}
	opts := HandlerOptions{ replace_attr: redact }
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), opts)
	l := new_logger(h).with(sattr('token', 'CFG'))
	f := fixed1(sattr('token', 'FIXED'))
	l.info('call', sattr('token', 'CALL'))
	l.log_fixed(.info, 'fixed', &f)
	out := cap.text()
	assert !out.contains('CFG')
	assert !out.contains('FIXED')
	assert !out.contains('CALL')
}

fn test_local_time_matches_legacy_for_plain_formats() {
	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{
		color:       false
		local_time:  true
		time_format: .tf_ss
	})
	new_logger(th).info('m')

	mut ocap := &Capture{}
	mut old := log.Log{}
	old.set_output_stream(io.Writer(ocap))
	old.set_local_time(true)
	old.set_time_format(.tf_ss)
	old.info('m')

	new_line := tcap.text()
	old_line := ocap.text()
	assert new_line[0..19] == old_line[0..19], '${new_line} vs ${old_line}'
}

fn test_invalid_utf8_is_replaced() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	bad := [u8(0xc3), u8(0x28), u8(0x80)].bytestr()
	new_logger(h).info('utf8', sattr('k', bad))
	out := cap.text()
	assert out.contains('\\ufffd')
	_ = json2.decode[map[string]string](out.trim_space()) or { panic('bad json: ${out}') }
}

fn test_json_with_group_nests_attributes() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	new_logger(h).with_group('http').info('request', iattr('status', 200))
	out := cap.text().trim_space()
	assert out.contains('"http":{"status":200}'), out
	assert !out.contains(',"status":200}'), out

	mut bcap := &Capture{}
	bh := new_json_handler(io.Writer(bcap), HandlerOptions{})
	new_logger(bh).with(sattr('service', 'api')).with_group('http').info('done', iattr('status', 200))
	bout := bcap.text()
	assert bout.contains('"service":"api","http":{"status":200}'), bout
}

// with_group only qualifies attributes added after it, like Go's slog.
fn test_with_group_keeps_earlier_attributes_outside() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	new_logger(h).with(sattr('req', 'r1')).with_group('sub').warn('w', fattr('f', 1.5))
	out := cap.text().trim_space()
	assert out.ends_with(',"msg":"w","req":"r1","sub":{"f":1.5}}'), out

	mut ncap := &Capture{}
	nh := new_json_handler(io.Writer(ncap), HandlerOptions{})
	new_logger(nh).with(sattr('a', '1')).with_group('g').with(sattr('b', '2')).with_group('h').with(sattr('c',
		'3')).info('m', iattr('d', 4))
	nout := ncap.text().trim_space()
	assert nout.ends_with(',"msg":"m","a":"1","g":{"b":"2","h":{"c":"3","d":4}}}'), nout
	_ = json2.decode[json2.Any](nout) or { panic('bad json: ${nout}') }

	// a group with no attributes is omitted
	mut ecap := &Capture{}
	eh := new_json_handler(io.Writer(ecap), HandlerOptions{})
	new_logger(eh).with(sattr('a', '1')).with_group('g').info('m')
	assert ecap.text().trim_space().ends_with(',"msg":"m","a":"1"}'), ecap.text()

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false })
	new_logger(th).with(sattr('a', '1')).with_group('g').with(sattr('b', '2')).with_group('h').info('m',
		iattr('d', 4))
	assert tcap.text().ends_with(' m a=1 g.b=2 g.h.d=4\n'), tcap.text()
}

fn test_replace_attr_applies_to_nested_group_members() {
	path_redact := fn (groups []string, a Attr) Attr {
		if a.key == 'password' && groups.len == 1 && groups[0] == 'user' {
			return Attr{}
		}
		return a
	}
	opts := HandlerOptions{ replace_attr: path_redact }
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), opts)
	new_logger(h).info('login',
		sattr('password', 'top'),
		group('user', sattr('name', 'bob'), sattr('password', 'inner')),
		group('other', sattr('password', 'stays')))
	out := cap.text()
	assert out.contains('"password":"top"'), out
	assert !out.contains('inner'), out
	assert out.contains('"name":"bob"'), out
	assert out.contains('"password":"stays"'), out

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false, replace_attr: path_redact })
	new_logger(th).info('login', group('user', sattr('password', 'secret')))
	tout := tcap.text()
	assert !tout.contains('secret'), tout

	mut fcap := &Capture{}
	fh := new_json_handler(io.Writer(fcap), opts)
	f := fixed1(group('user', sattr('password', 'fixed-secret')))
	new_logger(fh).log_fixed(.info, 'fixed', &f)
	assert !fcap.text().contains('fixed-secret'), fcap.text()
}

// Handler.with_group called directly (not through RecordLogger) must nest the
// record attributes too, and must not apply the group twice when a logger
// derives it through RecordLogger.with_group.
fn test_handler_with_group_nests_record_attributes() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{}).with_group('g')
	new_logger(h).info('m', iattr('x', 1))
	out := cap.text().trim_space()
	assert out.ends_with(',"msg":"m","g":{"x":1}}'), out

	mut acap := &Capture{}
	ah := new_json_handler(io.Writer(acap), HandlerOptions{}).with_attrs([iattr('a', 1)]).with_group('g')
	new_logger(ah).with_group('h').info('m', iattr('x', 1))
	aout := acap.text().trim_space()
	assert aout.ends_with(',"msg":"m","a":1,"g":{"h":{"x":1}}}'), aout
	_ = json2.decode[json2.Any](aout) or { panic('bad json: ${aout}') }

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false }).with_attrs([
		iattr('a', 1),
	]).with_group('g')
	new_logger(th).info('m', iattr('x', 1))
	assert tcap.text().ends_with(' m a=1 g.x=1\n'), tcap.text()

	mut mcap := &Capture{}
	mh := new_multi_handler(new_text_handler(io.Writer(mcap), HandlerOptions{ color: false })).with_group('g')
	new_logger(mh).info('m', iattr('x', 1))
	assert mcap.text().ends_with(' m g.x=1\n'), mcap.text()
}

// time/level/msg keys are reserved only at the top level; inside a group they
// cannot collide with the record fields.
fn test_reserved_keys_kept_inside_groups() {
	mut cap := &Capture{}
	h := new_json_handler(io.Writer(cap), HandlerOptions{})
	new_logger(h).with_group('req').info('m', sattr('time', 't1'), sattr('msg', 'inner'))
	out := cap.text().trim_space()
	assert out.ends_with(',"msg":"m","req":{"time":"t1","msg":"inner"}}'), out

	mut tcap := &Capture{}
	th := new_text_handler(io.Writer(tcap), HandlerOptions{ color: false })
	new_logger(th).with_group('req').info('m', sattr('level', 'x'))
	assert tcap.text().ends_with(' m req.level=x\n'), tcap.text()

	// top level reserved keys are still dropped
	mut rcap := &Capture{}
	rh := new_json_handler(io.Writer(rcap), HandlerOptions{})
	new_logger(rh).info('m', sattr('msg', 'spoof'))
	assert !rcap.text().contains('spoof'), rcap.text()
}

fn test_handlers_use_record_time() ! {
	mut json_out := &Capture{}
	mut text_out := &Capture{}
	record := Record{ time: time.fixed_zone('UTC+05:30', 19_800).unix_to_local(946684800)!, level: .info, msg: 'event' }
	opts := HandlerOptions{ time_format: .tf_ss }
	j := new_json_handler(io.Writer(json_out), opts)
	t := new_text_handler(io.Writer(text_out), opts)
	j.handle(context.background(), record.clone())!
	t.handle(context.background(), record)!
	assert json_out.text().contains('"time":"2000-01-01 00:00:00"')
	assert text_out.text().starts_with('2000-01-01 00:00:00')
	assert record.timestamp(true) == record.time.local()
}
