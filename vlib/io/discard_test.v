module io

fn discard_input(text string) []u8 {
	// The discard writer only reads the length of these static strings.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_discard() {
	mut d := Discard{}
	n := d.write(discard_input('hello'))!
	assert n == 5
}

fn test_discard_empty_and_repeated_writes() {
	mut d := discard
	assert d.write([]u8{})! == 0
	assert d.write(discard_input('first'))! == 5
	assert d.write([]u8{})! == 0
	assert d.write(discard_input('second'))! == 6
}

fn test_discard_implements_writer_and_preserves_input() {
	mut writer := Writer(discard)
	data := [u8(0), 127, 128, 255]
	expected := discard_input('\x00\x7f\x80\xff')
	assert writer.write(data[..2])! == 2
	assert writer.write(data[2..])! == 2
	assert writer.write(data)! == 4
	assert data == expected
}

fn test_discard_with_multi_writer() {
	mut writer := new_multi_writer(discard, Discard{})
	assert writer.write(discard_input('output'))! == 6
	assert writer.write([]u8{})! == 0
}
