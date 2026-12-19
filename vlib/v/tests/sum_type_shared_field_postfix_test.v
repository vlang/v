struct PostfixAlpha {
mut:
	count int
}

struct PostfixBeta {
mut:
	count int
}

type PostfixCountable = PostfixAlpha | PostfixBeta

fn test_postfix_updates_active_sum_variant() {
	mut a := PostfixCountable(PostfixAlpha{ count: 3 })
	mut b := PostfixCountable(PostfixBeta{ count: 7 })
	a.count++
	b.count--
	assert a.count == 4
	assert b.count == 6
}
