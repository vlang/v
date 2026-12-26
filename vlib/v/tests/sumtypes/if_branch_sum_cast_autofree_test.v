// vtest ownership
type Msg = []string | int

fn test_if_branch_sum_cast_of_local() {
	n := 1
	m := if n > 0 {
		mut s := []string{}
		s << 'topic ${n}'
		Msg(s)
	} else {
		Msg(n)
	}
	assert m is []string
	assert (m as []string) == ['topic 1']
}

fn test_match_branch_sum_cast_of_local() {
	n := 2
	m := match n {
		1 { Msg(n) }
		else {
			mut s := []string{}
			s << 'other ${n}'
			Msg(s)
		}
	}
	assert (m as []string) == ['other 2']
}
