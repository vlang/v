import os

// With -autofree, an alias value given to an interface parameter got the type of its parent, if another
// argument was freed after the call. Then the interface did not find the method.
const pointer_source = r"interface Writer {
mut:
	write(s string) !
}

type Lines = []string

fn (mut l Lines) write(s string) ! {
	l << s
}

fn write_all(mut w Writer, names []string) ! {
	w.write(names.join(' '))!
}

fn main() {
	mut lines := Lines([]string{})
	mut p := &lines
	write_all(mut p, ['a'.repeat(3)])!
	println(lines.len)
}
"

const forms = r"interface Writer {
mut:
	write(s string) !
}

type Lines = []string

fn (mut l Lines) write(s string) ! {
	l << s
}

type Count = int

fn (mut c Count) write(s string) ! {
	c += Count(s.len)
}

type Text = string

fn (t Text) size() int {
	return t.len
}

interface Sized {
	size() int
}

struct Holder {
mut:
	lines Lines
}

fn write_all(mut w Writer, names []string) ! {
	w.write(names.join(' '))!
}

fn size_of(s Sized, names []string) int {
	return s.size() + names.len
}

fn make(n int) Text {
	return Text('t'.repeat(n))
}

fn main() {
	mut h := Holder{}
	write_all(mut h.lines, ['a'.repeat(3)])!
	println(h.lines.len)
	mut hs := [Holder{}]
	write_all(mut hs[0].lines, ['a'.repeat(3)])!
	println(hs[0].lines)
	mut l := Lines([]string{})
	write_all(mut l, ['b'.repeat(3)])!
	println(l.len)
	mut c := Count(1)
	write_all(mut c, ['c'.repeat(3)])!
	println(int(c))
	t := Text('text')
	println(size_of(t, ['d'.repeat(3)]))
	println(size_of(make(3), ['d'.repeat(3)]))
	mut ls := [Lines([]string{})]
	for mut x in ls {
		write_all(mut x, ['e'.repeat(3)])!
	}
	println(ls[0].len)
}
"

fn run_autofree(name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	res := os.execute('${os.quoted_path(@VEXE)} -autofree -gc none run ${os.quoted_path(path)}')
	assert res.exit_code == 0, res.output
	return res.output.trim_space().replace('\r\n', '\n')
}

fn test_autofree_keeps_the_alias_of_an_interface_argument() {
	assert run_autofree('alias_pointer', pointer_source) == '1'
	assert run_autofree('alias_forms', forms) == "1\nLines(['aaa'])\n1\n4\n5\n4\n1"
}
