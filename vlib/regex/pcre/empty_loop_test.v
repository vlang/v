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
