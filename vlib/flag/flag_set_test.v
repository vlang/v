import flag
import time

fn test_typed_set() {
	mut fs := flag.new_flag_set('demo', .continue_on_error)
	assert !fs.parsed()
	n := fs.define('n', 1, 'count')
	b := fs.define('b', false, 'verbose')
	s := fs.define('s', '', 'file')
	d := fs.duration('d', time.second, 'timeout')
	u := fs.define('u', u64(0), 'unsigned')
	i := fs.define('i', i64(0), 'signed')
	f := fs.define('f', 0.0, 'ratio')
	fs.parse(['-n=0x20', '--b', '-s=a=b', '--d', '1m2s', '-u=18446744073709551615', '-i', '-42',
		'-f=1.5', 'rest', '-b=false'])!
	assert fs.parsed()
	assert fs.nflag() == 7
	assert n.value == 32
	assert b.value
	assert s.value == 'a=b'
	assert d.value == 62 * time.second
	assert u.value == max_u64
	assert i.value == -42
	assert f.value == 1.5
	assert fs.args() == ['rest', '-b=false']
	assert fs.arg(0) == 'rest'
	assert fs.arg(2) == ''
	assert fs.narg() == 2
	fs.set('n', '010')!
	assert n.value == 8
	fs.parse(['-b=0', '--', '-n'])!
	assert !b.value
	assert fs.args() == ['-n']
	assert (fs.lookup('n') or { panic('missing') }).default_value == '1'
}

struct Names {
mut:
	items []string
}

fn (n Names) str() string {
	return n.items.join(',')
}

fn (mut n Names) set(text string) ! {
	n.items << text
}

fn test_custom_values_callbacks_and_visits() {
	mut fs := flag.new_flag_set('demo', .continue_on_error)
	mut names := &Names{}
	fs.bind('z', 'add `name`', mut names, false, 'string')
	fs.define('a', false, '')
	mut events := &Names{}
	fs.on_flag('b', '', true, fn [mut events] (text string) ! {
		events.set(text)!
	})
	fs.parse(['-z', 'bob', '-b', '-b=false', '-z=amy'])!
	assert names.items == ['bob', 'amy']
	assert events.items == ['true', 'false']
	mut seen := &Names{}
	fs.visit(fn [mut seen] (def &flag.Definition) {
		seen.items << def.name
	})
	assert seen.items == ['b', 'z']
	fs.visit_all(fn [mut seen] (def &flag.Definition) {
		seen.items << def.name
	})
	assert seen.items == ['b', 'z', 'a', 'b', 'z']
}

fn test_set_errors_and_help() {
	mut fs := flag.new_flag_set('demo', .continue_on_error)
	mut log := &Names{}
	fs.output = fn [mut log] (s string) {
		log.items << s
	}
	n := fs.define('n', 2, 'set `count`')
	fs.parse(['-h']) or {
		assert err is flag.HelpRequested
	}
	assert log.items.join('').contains('-n count\n    \tset count (default 2)')
	for args in [['-n'], ['-n=x'], ['---n'], ['-unknown'], ['-=']] {
		fs.parse(args) or { continue }
		assert false
	}
	assert n.value == 2
	assert fs.nflag() == 0
}
