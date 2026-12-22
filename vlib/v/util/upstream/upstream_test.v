module upstream

// An older target, whether it is an ancestor or only older by commit time,
// would move the checkout backwards. A newer or equal target would not, and an
// unknown time is not evidence of a downgrade.
fn test_target_is_older() {
	assert target_is_older(200, 100, false), 'an older target was not detected'
	assert target_is_older(200, 200, true), 'an ancestor target was not detected'
	assert !target_is_older(100, 200, false), 'a newer target was reported as a rollback'
	assert !target_is_older(200, 200, false), 'an equal target was reported as a rollback'
	assert !target_is_older(0, 100, false), 'an unknown current time was treated as a rollback'
	assert !target_is_older(200, 0, false), 'an unknown target time was treated as a rollback'
}
