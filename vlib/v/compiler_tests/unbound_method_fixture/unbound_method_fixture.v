module unbound_method_fixture

import arrays.parallel
import os

pub const sample = 'module sample
pub struct App {
pub mut:
 base int
}
pub fn (app &App) one(x int) int { return app.base + x }
pub fn (mut app App) add(x int) int { app.base += x; return app.base }
fn (app &App) secret(x int) int { return app.base - x }
'

struct ReflectedMutCase {
	name    string
	calls   string
	targets []string
}

// missing_mut_failures reports unbound reflected calls that lack the expected receiver diagnostic.
pub fn missing_mut_failures(root string, flags []string) ![]string {
	// These diagnostics have no source locations. Only group calls with distinct
	// targets so that each missing mut argument must produce its own error.
	reflected_cases := [
		ReflectedMutCase{
			name:    'array'
			calls:   'f := T.\$method
   _ = f(&app, 1)
   _ = (T.\$method)(&app, 1)
   fs := [T.\$method]
   _ = fs[0](&app, 1)'
			targets: ['`f`', '`sample.App.add`', 'value']
		},
		ReflectedMutCase{
			name:    'parenthesized_array'
			calls:   'f := T.\$method
   _ = (f)(&app, 1)
   fs := [T.\$method]
   _ = (fs[0])(&app, 1)'
			targets: ['`f`', 'value']
		},
		ReflectedMutCase{
			name:    'map'
			calls:   'fs := {"add": T.\$method}
   _ = (fs["add"] or { panic("missing") })(&app, 1)'
			targets: ['value']
		},
		ReflectedMutCase{
			name:    'field'
			calls:   'holder := Holder[T]{f: T.\$method}
   _ = holder.f(&app, 1)'
			targets: ['value']
		},
		ReflectedMutCase{
			name:    'parenthesized_field'
			calls:   'holder := Holder[T]{f: T.\$method}
   _ = (holder.f)(&app, 1)'
			targets: ['value']
		},
	]
	mut commands := [][]string{}
	for c in reflected_cases {
		path := os.join_path(root, 'missing_mut_${c.name}.v')
		output := os.join_path(root, 'missing_mut_${c.name}.c')
		os.write_file(path, 'import sample
struct Holder[T] {
 @[required]
 f fn (mut T, int) int
}
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   ${c.calls}
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }
')!
		commands << [@VEXE, ...flags, '-o', output, path]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	mut failures := []string{}
	for i, result in results {
		c := reflected_cases[i]
		if result.exit_code == 0 {
			failures << '${c.name}: expected missing mut argument error\n${result.output}'
			continue
		}
		for target in c.targets {
			message := 'function ${target} parameter 1 is `mut`, so use'
			if result.output.count(message) != 1 {
				failures << '${c.name}: expected ${message}\n${result.output}'
			}
		}
	}
	return failures
}
