module main

struct AuthRequestDto {
	username string @[required; min: 3; max: 64]
	password string @[required; min: 8; max: 128]
}
