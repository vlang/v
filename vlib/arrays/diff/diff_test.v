import arrays.diff

fn test_diff_array() {
	mut aa := ['hi', '1', '5', '3']
	mut bb := aa.clone()
	mut ctx := diff.diff(aa, bb)
	assert ctx.changes.len == 0
	bb.insert(2, 'max')
	// aa := ['hi', '1', '5', '3']
	// bb := ['hi', '1', 'max', '5', '3']
	ctx = diff.diff(aa, bb)
	assert ctx.changes == [
		diff.DiffChange{
			a:   2
			b:   2
			del: 0
			ins: 1
		},
	]

	bb.delete(4)
	// aa := ['hi', '1', '5', '3']
	// bb := ['hi', '1', 'max', '5']
	ctx = diff.diff(aa, bb)
	assert ctx.changes == [
		diff.DiffChange{
			a:   2
			b:   2
			del: 0
			ins: 1
		},
		diff.DiffChange{
			a:   3
			b:   4
			del: 1
			ins: 0
		},
	]

	str1 := ctx.generate_patch()
	assert str1 == ' hi\n 1\n+max\n 5\n-3\n'

	str2 := ctx.generate_patch(block_header: true)
	assert str2 == '@@ -1,4 +1,4 @@\n' + str1

	str3 := ctx.generate_patch(block_header: true, unified: 1)
	assert str3 == '@@ -2,3 +2,3 @@\n 1\n+max\n 5\n-3\n'

	str4 := ctx.generate_patch(block_header: true, unified: 10)
	assert str4 == str2

	str5 := ctx.generate_patch(block_header: true, unified: -1)
	assert str5 == '@@ -2,0 +3,1 @@\n+max\n@@ -4,1 +4,0 @@\n-3\n'
}

fn test_diff_runes() {
	mut aa := 'brown fox jumps over the lazy dog'.runes()
	mut bb := 'brwn faax junps ovver the lay daog'.runes()
	mut ctx := diff.diff(aa, bb)

	str1 := ctx.generate_patch()
	assert str1 == ' b\n r\n-o\n w\n n\n  \n f\n-o\n+a\n+a\n x\n  \n j\n u\n-m\n+n\n' +
		' p\n s\n  \n o\n+v\n v\n e\n r\n  \n l\n a\n-z\n y\n  \n d\n+a\n o\n g\n'
}

fn test_patch_preserves_intervening_lines() {
	mut ctx := diff.diff(['a', 'same', 'b'], ['x', 'same', 'y'])
	assert ctx.generate_patch() == '-a\n+x\n same\n-b\n+y\n'
}

fn test_patch_joins_touching_context() {
	mut ctx := diff.diff(['a', '1', '2', 'b'], ['x', '1', '2', 'y'])
	assert ctx.generate_patch(block_header: true, unified: 1) == '@@ -1,4 +1,4 @@\n-a\n+x\n 1\n 2\n-b\n+y\n'
}

fn test_patch_does_not_modify_changes() {
	mut ctx := diff.diff(['1', '2', '3', '4', '5'], ['x', '2', '3', '4', 'y'])
	before := ctx.changes.clone()
	ctx.generate_patch()
	assert ctx.changes == before
	assert ctx.generate_patch(block_header: true, unified: 1) == '@@ -1,2 +1,2 @@\n-1\n+x\n 2\n@@ -4,2 +4,2 @@\n 4\n-5\n+y\n'
}

fn test_patch_marks_context_lines() {
	mut ctx := diff.diff(['- old', 'x', '+ new'], ['- old', 'y', '+ new'])
	assert ctx.generate_patch() == ' - old\n-x\n+y\n + new\n'
	assert ctx.generate_patch(colorful: true).contains('\x1b[37m - old\x1b[0m')
}

fn test_patch_header_counts_only_available_lines() {
	mut ctx := diff.diff(['a', 'b'], ['a', 'c'])
	assert ctx.generate_patch(block_header: true).starts_with('@@ -1,2 +1,2 @@\n')
	mut added := diff.diff([]string{}, ['a'])
	assert added.generate_patch(block_header: true) == '@@ -0,0 +1,1 @@\n+a\n'
	mut removed := diff.diff(['a'], []string{})
	assert removed.generate_patch(block_header: true) == '@@ -1,1 +0,0 @@\n-a\n'
}
