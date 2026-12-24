// vtest ownership
import os

// Ownership/autofree codegen regressions reported in the #36002-#36032 cluster.
struct ClusterCase {
	name     string
	flags    string
	source   string
	expected string
}

fn test_autofree_ownership_codegen_cluster() {
	root := os.join_path(os.vtmp_dir(), 'ownership_codegen_cluster_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cases := [
		ClusterCase{'36002', '-autofree', "import net.http\n\nconst bad = http.new_response(body: 'bad')\n\nfn pick() http.Response {\n\treturn bad\n}\n\nfn main() {\n\tprintln(pick().body)\n}", 'bad'},
		ClusterCase{'36004', '-ownership', 'struct Ctx {\n\tdata voidptr\n}\n\nstruct Worker {\n\tctx Ctx\nmut:\n\tdata voidptr\n}\n\nfn (mut w Worker) park() {\n\tx := &w.ctx\n\tw.data = x.data\n}\n\nfn main() {\n\tmut w := Worker{}\n\tw.park()\n\tprintln(w.data == unsafe { nil })\n}', 'true'},
		ClusterCase{'36011', '-autofree', "import os\n\nstruct Query {\n\tnames []string\n}\n\nstruct Holder {\n\tquery Query\n}\n\nfn count(holder ?Holder) int {\n\tif h := holder {\n\t\tother := Holder{\n\t\t\tquery: h.query\n\t\t}\n\t\treturn other.query.names.len\n\t}\n\treturn 0\n}\n\nfn main() {\n\tholder := ?Holder(Holder{Query{['a'.repeat(os.args.len + 20)]}})\n\tprintln(count(holder))\n\tprintln(count(holder))\n}", '1\n1'},
		ClusterCase{'36012', '-autofree', "import os\n\nfn is_hex(s string) bool {\n\treturn s.len > 1 && s[0] == `0` && s[1] in [`x`, `X`]\n}\n\nfn main() {\n\tn := os.args.len + 5\n\tfor _ in 0 .. 3 {\n\t\tprintln(is_hex('0x'.repeat(n)))\n\t}\n}", 'true\ntrue\ntrue'},
		ClusterCase{'36013', '-autofree', "import os\n\nfn own(s string) string {\n\t\$if autofree {\n\t\treturn s.clone()\n\t}\n\treturn s\n}\n\nfn main() {\n\tn := os.args.len + 5\n\tfor _ in 0 .. 3 {\n\t\ts := own('a'.repeat(n))\n\t\tprintln(s.len)\n\t}\n}", '6\n6\n6'},
		ClusterCase{'36014', '-autofree', "fn main() {\n\tmut array := []string{}\n\tarray << 'a'\n\tprintln(array)\n}", "['a']"},
		ClusterCase{'36015a', '-autofree', 'type Vec3 = [3]f64\n\nfn main() {\n\tv := Vec3([1.0, 2, 3]!)\n\tprintln(v[1])\n}', '2.0'},
		ClusterCase{'36015b', '-autofree', "type MaybeName = ?string\n\nfn find() MaybeName {\n\treturn 'x'\n}\n\nfn main() {\n\tprintln(find() or { 'none' })\n}", 'x'},
		ClusterCase{'36016', '-autofree', "struct User {\n\tname string\n}\n\nfn (u User) hello() string {\n\treturn 'hello \${u.name}'\n}\n\nfn main() {\n\tu := User{'a'}\n\tf := u.hello\n\tprintln(f())\n}", 'hello a'},
		ClusterCase{'36018', '-autofree', "type Name = string\n\ninterface Greeter {\n\tgreet(name string) string\n}\n\nstruct English {}\n\nfn (e English) greet(name Name) string {\n\treturn 'hi \${name}'\n}\n\nfn main() {\n\tg := Greeter(English{})\n\tprintln(g.greet('x'))\n}", 'hi x'},
		ClusterCase{'36020', '-autofree', "struct Text {\n\ts string\n}\n\nstruct Number {\n\tn int\n}\n\ntype Value = Number | Text\n\nfn parse() Text {\n\treturn Text{'a'}\n}\n\nfn main() {\n\tmut v := Value(Number{1})\n\tv = parse()\n\tprintln(v)\n}", "Value(Text{\n    s: 'a'\n})"},
		ClusterCase{'36023', '-autofree', 'const answer = answer()\n\nfn answer() int {\n\treturn 42\n}\n\nfn main() {\n\tprintln(answer)\n}', '42'},
		ClusterCase{'36024', '-autofree', "fn main() {\n\tn := 1\n\tname := if n == 0 {\n\t\t'none'\n\t} else {\n\t\ts := 'user\${n}'\n\t\ts\n\t}\n\tprintln(name)\n}", 'user1'},
		ClusterCase{'36025', '-ownership', "fn main() {\n\tn := 1\n\tnames := if n == 0 {\n\t\t['none']\n\t} else {\n\t\tmut list := []string{}\n\t\tlist << 'user\${n}'\n\t\tlist\n\t}\n\tprintln(names)\n}", "['user1']"},
		ClusterCase{'36027', '-ownership', "struct Conf {\n\tvals map[string]string\n}\n\nfn (c Conf) get(key string) string {\n\treturn c.vals[key] or { 'none' }\n}\n\nfn main() {\n\tc := &Conf{{'a': 'one', 'b': 'two'}}\n\tprintln(c.get('a'))\n\tprintln(c.get('a'))\n\tprintln(c.vals)\n}", "one\none\n{'a': 'one', 'b': 'two'}"},
		ClusterCase{'36030', '-autofree', "struct List[T] {\n\titems []T\n}\n\nfn new_list[T](items []T) List[T] {\n\treturn List[T]{\n\t\titems: items\n\t}\n}\n\nfn main() {\n\tn := 1\n\tnames := ['a\${n}']\n\tlist := new_list[string](names)\n\tprintln(list.items)\n\tprintln(names)\n}", "['a1']\n['a1']"},
		ClusterCase{'36031', '-autofree', "struct State {\nmut:\n\tlast string\n}\n\nfn main() {\n\tn := 1\n\tshared st := State{'first\${n}'}\n\ta := rlock st {\n\t\tst.last\n\t}\n\tlock st {\n\t\tst.last = 'second\${n}'\n\t}\n\tprintln(a)\n}", 'first1'},
		ClusterCase{'36032', '-autofree', "type Value = int | string\n\nfn main() {\n\tmut s := Value('a')\n\tif mut s is string {\n\t\ts += 'b'\n\t}\n\tprintln(s)\n}", "Value('ab')"},
	]
	for c in cases {
		dir := os.join_path(root, c.name)
		os.mkdir_all(dir) or { panic(err) }
		src := os.join_path(dir, 'main.v')
		out := os.join_path(dir, 'out')
		os.write_file(src, c.source) or { panic(err) }
		build := os.exec([@VEXE, ...c.flags.split(' '), '-cc', 'gcc', '-memory-limit', '3G', '-gc',
			'none', '-o', out, src])
		assert build.exit_code == 0, '${c.name}: ${build.output}'
		run := os.exec([out + $if windows { '.exe' } $else { '' }])
		assert run.exit_code == 0, '${c.name}: ${run.output}'
		assert run.output.trim_space() == c.expected, '${c.name}: ${run.output}'
	}

	// Bulk-appending an owned local array transfers its elements: strict ownership
	// must report the later read instead of silently emptying the source (#36026).
	dir := os.join_path(root, '36026')
	os.mkdir_all(dir) or { panic(err) }
	src := os.join_path(dir, 'main.v')
	os.write_file(src, "fn main() {\n\theader := ['a', 'b']\n\tmut out := []string{}\n\tout << header\n\tprintln(header)\n}") or { panic(err) }
	moved := os.exec([@VEXE, '-ownership', '-cc', 'gcc', '-memory-limit', '3G', '-o',
		os.join_path(dir, 'out'), src])
	assert moved.exit_code != 0 && moved.output.contains('use of moved value: `header`'), moved.output
}
