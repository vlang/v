module main

import genstream as csv
import fixtures.csv as fixture_csv

// `csv.Reader[T]` is the generic `genstream.Reader` interface here, while the
// `fixtures.csv.Reader` struct is loaded too.
fn collect[T](mut r csv.Reader[T]) []T {
	mut out := []T{}
	for {
		v := r.next() or { break }
		out << v
	}
	return out
}

fn check_local_alias() {
	mut rows := fixture_csv.new_reader(['a', 'b'])
	println(rows.read() or { []string{} })
	mut c := Counter{
		max: 3
	}
	println(collect(mut c))
}
