// vtest vflags: -gc vgc
// string.clone() under vgc takes malloc_string_buffer's uninitialised noscan
// path. Each clone must still hold exactly the source bytes and a NUL, also
// when its slot reuses memory freed by an earlier collection.
module builtin

fn test_vgc_string_clone_copies_bytes_and_terminates() {
	for round in 0 .. 4 {
		mut kept := []string{cap: 200}
		for i in 0 .. 200 {
			src := 'clone_${round}_${i}_' + 'x'.repeat(i % 37)
			c := src.clone()
			assert c == src
			assert unsafe { c.str[c.len] } == 0
			kept << c
		}
		gc_collect()
		for i, c in kept {
			assert c == 'clone_${round}_${i}_' + 'x'.repeat(i % 37)
		}
	}
}
