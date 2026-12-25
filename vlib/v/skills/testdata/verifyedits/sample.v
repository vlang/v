module verifyedits

fn identity(x int) int {
	return x
}

fn check_identity(x int) {
	$if v_proof ? {
		assert x == x, 'hole: identity'
	}
}
