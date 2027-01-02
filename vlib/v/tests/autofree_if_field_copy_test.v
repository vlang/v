import os

const vexe = @VEXE

// A struct frees its fields, so a field that is an `if` or a `match` needs a copy of a string that
// a branch only borrows.
const if_field_source = r'struct Name {
mut:
	text string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn from_if(parts []string) !Name {
	s := parts[0]
	return Name{
		text: if s == "" { "none" } else { s }
	}
}

fn from_match(parts []string) Name {
	s := parts[0]
	return Name{
		text: match s {
			"" { "none" }
			else { s }
		}
	}
}

fn from_param(s string) Name {
	return Name{
		text: if s == "" { "none" } else { s }
	}
}

fn assigned(parts []string) Name {
	s := parts[0]
	mut name := Name{}
	name.text = if s == "" { "none" } else { s }
	return name
}

fn use(parts []string) !int {
	a := from_if(parts)!
	b := from_match(parts)
	c := from_param(parts[0])
	d := assigned(parts)
	return a.text.len + b.text.len + c.text.len + d.text.len
}

fn check() ! {
	// The strings are made at run time, because a literal is not freed.
	parts := [text(`a`, 3), text(`b`, 3)]
	assert use(parts)! == 12
	// These strings take the memory of a string that was freed too early.
	more := [text(`x`, 3), text(`y`, 3), text(`z`, 3), text(`w`, 3)]
	assert parts == ["aaa", "bbb"]
	assert more == ["xxx", "yyy", "zzz", "www"]
}

fn main() {
	check()!
	println("ok")
}
'

fn test_autofree_copies_a_borrowed_branch_into_a_field() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_if_field_copy_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, if_field_source)!
	for jobs in ['1', '4'] {
		binary := os.join_path(dir, 'main_${jobs}')
		os.setenv('VJOBS', jobs, true)
		build := os.execute('${os.quoted_path(vexe)} -autofree -gc none -o ${os.quoted_path(binary)} ${os.quoted_path(source)}')
		assert build.exit_code == 0, build.output
		run := os.execute(os.quoted_path(binary))
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ok'
	}
}
