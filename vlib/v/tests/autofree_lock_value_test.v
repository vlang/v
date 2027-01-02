import os

// The value of a `lock` or `rlock` expression is a copy, and its block frees its own locals.
const autofree_lock_value_source = "struct Res {
mut:
	text string
	list []string
}

struct App {
mut:
	results shared map[string]Res
	res     shared Res
}

fn guard(key string) ?string {
	if key.len > 50 {
		return none
	}
	return key + '!'
}

fn field(app &App) string {
	return rlock app.res {
		app.res.text
	}
}

fn map_entry(app &App, key string) {
	last := rlock app.results {
		app.results[key] or { Res{} }
	}
	assert last.text == 'kval'
	missing := rlock app.results {
		app.results[key + '?'] or { Res{} }
	}
	assert missing.text == ''
}

fn copies(app &App) {
	first := field(app)
	second := rlock app.res {
		app.res.text
	}
	list := rlock app.res {
		app.res.list
	}
	assert first == 'kres' && second == 'kres' && list == ['kitem']
}

fn locals(app &App, key string) {
	mut text := key + '1'
	for i in 0 .. 3 {
		text = rlock app.res {
			name := app.res.text + i.str()
			longer := name + 'x'
			assert longer.len == 6
			name
		}
	}
	assert text == 'kres2'
}

fn branches(app &App, key string) {
	text := rlock app.res {
		if app.res.text.len > 3 {
			part := key + 'part'
			part + app.res.text
		} else {
			'none'
		}
	}
	assert text == 'kpartkres'
}

// The scopes after a lock value must free their own locals.
fn later_scopes(app &App, keys []string) string {
	for key in keys {
		if table := guard('query:' + key) {
			if table.len > 40 {
				return table + 'x'
			}
		}
		if stmt := guard('drop:' + key) {
			last := rlock app.results {
				app.results[key] or { Res{} }
			}
			if last.text.len > 30 {
				return last.text + stmt
			}
		}
		if other := guard('add:' + key) {
			name := other + 'b'
			assert name == 'add:k!b'
		}
	}
	return ''
}

// The compiler adds a lock to a read of a shared map.
fn implicit_lock(app &App, key string) {
	value := app.results[key]
	assert value.text == 'kval'
	if key.len > 0 {
		longer := key + 'z'
		assert longer == 'kz'
	}
}

fn main() {
	key := 'k'.repeat(arguments().len)
	app := &App{}
	lock app.results {
		app.results[key] = Res{key + 'val', []}
	}
	lock app.res {
		app.res.text = key + 'res'
		app.res.list << key + 'item'
	}
	keys := [key]
	for _ in 0 .. 2 {
		eprintln('BEGIN map_entry')
		map_entry(app, key)
		eprintln('END map_entry')
		eprintln('BEGIN copies')
		copies(app)
		eprintln('END copies')
		eprintln('BEGIN locals')
		locals(app, key)
		eprintln('END locals')
		eprintln('BEGIN branches')
		branches(app, key)
		eprintln('END branches')
		eprintln('BEGIN later_scopes')
		later_scopes(app, keys)
		eprintln('END later_scopes')
		eprintln('BEGIN implicit_lock')
		implicit_lock(app, key)
		eprintln('END implicit_lock')
	}
	assert field(app) == 'kres'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_lock_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_lock_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_lock_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['map_entry', 'copies', 'locals', 'branches', 'later_scopes', 'implicit_lock'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
