module spi

fn test_mode_values() {
	assert Mode.mode_0.value() == u8(0)
	assert Mode.mode_1.value() == u8(1)
	assert Mode.mode_2.value() == u8(2)
	assert Mode.mode_3.value() == u8(3)
}

fn test_config_defaults() {
	config := Config{}
	assert config.mode == .mode_0
	assert config.bits_per_word == 8
	assert config.max_speed_hz == 1_000_000
}

fn test_valid_config() {
	validate_config(Config{})!
	validate_config(Config{
		mode:          .mode_3
		bits_per_word: 16
		max_speed_hz:  500_000
	})!
}

fn test_bits_per_word_validation() {
	validate_bits_per_word(8)!
	validate_bits_per_word(16)!
	if _ := validate_bits_per_word(7) {
		assert false, '7 bits per word must be rejected'
	} else {
		assert err.msg().contains('bits_per_word')
	}
}

fn test_max_speed_hz_validation() {
	validate_max_speed_hz(1)!
	if _ := validate_max_speed_hz(0) {
		assert false, 'a zero speed must be rejected'
	} else {
		assert err.msg().contains('max_speed_hz')
	}
}

fn test_open_rejects_invalid_config() {
	if _ := open('/dev/spidev0.0', bits_per_word: 12) {
		assert false, 'open must reject an invalid bits_per_word'
	} else {
		assert err.msg().contains('bits_per_word')
	}
	if _ := open('/dev/spidev0.0', max_speed_hz: 0) {
		assert false, 'open must reject a zero max_speed_hz'
	} else {
		assert err.msg().contains('max_speed_hz')
	}
}

fn test_open_is_linux_only() {
	$if !linux {
		if _ := open('/dev/spidev0.0', Config{}) {
			assert false, 'open must fail without a Linux SPI device'
		} else {
			assert err.msg() == 'spi: only Linux /dev/spidevN.M devices are supported'
		}
	}
}
