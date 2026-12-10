module spi

// Mode is the SPI clock polarity (CPOL) and phase (CPHA) combination.
pub enum Mode {
	mode_0
	mode_1
	mode_2
	mode_3
}

// value returns the numeric value of the mode, as expected by the Linux kernel.
pub fn (m Mode) value() u8 {
	return u8(m)
}

// Config holds the settings applied to an SPI device when it is opened.
// The defaults are mode 0, 8 bits per word and a 1 MHz clock.
@[params]
pub struct Config {
pub:
	mode          Mode = .mode_0
	bits_per_word u8   = 8
	max_speed_hz  u32  = 1_000_000
}

// Device is an open SPI device.
pub struct Device {
pub:
	path string
pub mut:
	config Config
mut:
	fd int = -1
}

// open opens the SPI device at `path`, for example '/dev/spidev0.0'.
// The config is validated before the device is opened.
pub fn open(path string, config Config) !&Device {
	validate_config(config)!
	return open_device(path, config)!
}

// validate_config checks the fields of the config that the kernel would reject.
fn validate_config(config Config) ! {
	validate_bits_per_word(config.bits_per_word)!
	validate_max_speed_hz(config.max_speed_hz)!
}

// validate_bits_per_word accepts only the word sizes supported by the Linux SPI core.
fn validate_bits_per_word(bits_per_word u8) ! {
	if bits_per_word != 8 && bits_per_word != 16 {
		return error('spi: bits_per_word must be 8 or 16, got ${bits_per_word}')
	}
}

// validate_max_speed_hz rejects a zero clock speed.
fn validate_max_speed_hz(max_speed_hz u32) ! {
	if max_speed_hz == 0 {
		return error('spi: max_speed_hz must be greater than 0')
	}
}
