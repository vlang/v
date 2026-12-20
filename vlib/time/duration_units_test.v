import time

fn test_duration_unit_accessors_for_whole_units() {
	assert time.nanosecond.nanoseconds() == 1
	assert time.microsecond.microseconds() == 1
	assert time.millisecond.milliseconds() == 1
	assert time.second.seconds() == 1.0
	assert time.minute.minutes() == 1.0
	assert time.hour.hours() == 1.0
	assert time.Duration(24 * time.hour).days() == 1.0
}

fn test_duration_unit_accessors_split_a_mixed_duration() {
	d := time.Duration(time.hour + 30 * time.minute + 15 * time.second + 250 * time.millisecond +
		125 * time.microsecond)
	assert d.nanoseconds() == 5_415_250_125_000
	assert d.microseconds() == 5_415_250_125
	assert d.milliseconds() == 5_415_250
	assert d.seconds() == 5_415.250125
	assert d.minutes() == 90.25416875
}

fn test_duration_unit_accessors_return_fractions() {
	assert time.Duration(90 * time.minute).minutes() == 90.0
	assert time.Duration(90 * time.minute).hours() == 1.5
	assert time.Duration(36 * time.hour).hours() == 36.0
	assert time.Duration(36 * time.hour).days() == 1.5
	assert time.Duration(12 * time.hour).days() == 0.5
	assert time.Duration(1500 * time.millisecond).seconds() == 1.5
}

fn test_duration_unit_accessors_truncate_smaller_units() {
	assert time.Duration(7 * time.nanosecond).microseconds() == 0
	assert time.Duration(1500 * time.microsecond).milliseconds() == 1
	// Integer division truncates towards zero, also for negative durations.
	assert time.Duration(-1500 * time.microsecond).milliseconds() == -1
	assert time.Duration(-7 * time.nanosecond).microseconds() == 0
}

fn test_duration_unit_accessors_keep_the_sign() {
	assert time.Duration(-90 * time.minute).minutes() == -90.0
	assert time.Duration(-90 * time.minute).hours() == -1.5
	assert time.Duration(-36 * time.hour).days() == -1.5
	assert time.Duration(-1500 * time.millisecond).seconds() == -1.5
}

fn test_duration_unit_accessors_of_zero() {
	zero := time.Duration(0)
	assert zero.nanoseconds() == 0
	assert zero.microseconds() == 0
	assert zero.milliseconds() == 0
	assert zero.seconds() == 0.0
	assert zero.minutes() == 0.0
	assert zero.hours() == 0.0
	assert zero.days() == 0.0
}
