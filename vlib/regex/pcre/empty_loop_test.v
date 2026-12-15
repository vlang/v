import regex.pcre

struct EmptyLoopCase {
	pattern string
	text    string
	start   int
	end     int
	groups  []string
}

// An unbounded loop stops when an iteration matches the empty string.
// The expected results are those of Perl and Python's re module.
const empty_loop_cases = [
	EmptyLoopCase{'(?:(?:)+?)+', '', 0, 0, []},
	EmptyLoopCase{'(?:(?:)+?)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(?:(?:a?)+?)+', 'aa', 0, 2, []},
	EmptyLoopCase{'(?:(?:a?)*?)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(?:(?:a?){1,}?)+', 'aa', 0, 2, []},
	EmptyLoopCase{'(?i).{0}((?:$)+?)+', '  bcab\n_A', 9, 9, ['']},
	EmptyLoopCase{'(?:a??)+', 'aa', 0, 0, []},
	EmptyLoopCase{'(a|)+', 'aab', 0, 2, ['']},
	EmptyLoopCase{'(a*)+', 'b', 0, 0, ['']},
	EmptyLoopCase{'(a*)*b', 'aab', 0, 3, ['']},
	EmptyLoopCase{'(a|b?)+c', 'abbc', 0, 4, ['']},
	EmptyLoopCase{'(?:a|\\b)+x', 'aax', 0, 3, []},
	EmptyLoopCase{'(?:x*?)*y', 'xxy', 0, 3, []},
	EmptyLoopCase{'(ab)+', 'ababx', 0, 4, ['ab']},
]

fn test_loops_stop_after_an_empty_iteration() {
	for c in empty_loop_cases {
		r := pcre.compile(c.pattern) or { panic(err) }
		m := r.find(c.text) or {
			assert false, '${c.pattern} found no match in ${c.text}'
			continue
		}
		assert m.start == c.start, c.pattern
		assert m.end == c.end, c.pattern
		assert m.groups == c.groups, c.pattern
	}
}

fn test_empty_loop_slots_preserve_backtracking_capacity() {
	text := 'a'.repeat(800)
	r := pcre.compile('^a*(?:b?)*$')!
	m := r.find(text) or { panic('expected a match at the default depth') }
	assert m.text == text

	mut captured := pcre.compile('^(a*)(?:b?)*(?:c?)*$')!
	captured.max_stack_depth = 3600
	c := captured.find(text) or { panic('expected a match at the configured depth') }
	assert c.groups == [text]
}

fn test_empty_loop_respects_small_stack_depth() {
	mut r := pcre.compile('^a*(?:b?)*$')!
	for depth in [0, 2, 16] {
		r.max_stack_depth = depth
		assert r.find('a'.repeat(20)) == none
	}
}
