import strings

fn main() {
	mut sb := strings.new_builder(10)
	println(sb.cap)
	sb.write_string('0123456789')
	println('${sb.len} ${sb.cap}')
	unsafe { sb.grow_len(-5) }
	println('${sb.len} ${sb.cap}')
	unsafe { sb.grow_len(10) }
	println('${sb.len} ${sb.cap}')
	sb.ensure_cap(35)
	println('${sb.len} ${sb.cap}')
	mut e := strings.new_builder(0)
	println('${e.cap} ${e.data == unsafe { nil }}')
	println(unsafe { e.str_and_free() })
	println('${e.len} ${e.cap}')
	mut c := strings.new_builder(32)
	c.write_string('temp')
	c.clear()
	println('${c.len} ${c.cap}')
	x := unsafe { c.str_and_free() }
	println('${x} ${c.len} ${c.cap} ${c.data == unsafe { nil }}')
	c.write_string('next')
	println('${c.len} ${c.cap}')
	println(c.str())
}
