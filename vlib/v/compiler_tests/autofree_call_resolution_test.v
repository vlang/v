// vtest ownership
import os

struct AutofreeCallCase {
	name     string
	source   string
	expected string
}

fn test_autofree_call_resolution() {
	root := os.join_path(os.vtmp_dir(), 'autofree_call_resolution_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		AutofreeCallCase{'36014', "fn main() {\n\tmut array := []string{}\n\tarray << 'a'\n\tprintln(array)\n}", "['a']"},
		AutofreeCallCase{'36016', "struct User {\n\tname string\n}\n\nfn (u User) hello() string {\n\treturn 'hello \${u.name}'\n}\n\nfn main() {\n\tu := User{'a'}\n\tf := u.hello\n\tprintln(f())\n}", 'hello a'},
		AutofreeCallCase{'36018', "type Name = string\n\ninterface Greeter {\n\tgreet(name string) string\n}\n\nstruct English {}\n\nfn (e English) greet(name Name) string {\n\treturn 'hi \${name}'\n}\n\nfn main() {\n\tg := Greeter(English{})\n\tprintln(g.greet('x'))\n}", 'hi x'},
		AutofreeCallCase{'36023', 'const answer = answer()\n\nfn answer() int {\n\treturn 42\n}\n\nfn main() {\n\tprintln(answer)\n}', '42'},
	]
	for c in cases {
		dir := os.join_path(root, c.name)
		os.mkdir_all(dir)!
		source := os.join_path(dir, 'main.v')
		os.write_file(source, c.source)!
		result := os.exec([@VEXE, '-autofree', '-gc', 'none', 'run', source])
		assert result.exit_code == 0, '${c.name}: ${result.output}'
		assert result.output.trim_space() == c.expected, '${c.name}: ${result.output}'
	}
}
