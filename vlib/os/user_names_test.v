module os

fn test_parse_wmic_user_names_skips_the_header_and_padding() {
	output := 'Name      \r\r\nAdministrator  \r\r\nGuest          \r\r\n\r\r\n'
	assert parse_wmic_user_names(output) == ['Administrator', 'Guest']
}

fn test_parse_wmic_user_names_keeps_account_named_name() {
	output := '\r\r\nName   \r\r\nName   \r\r\nGuest  \r\r\n'
	assert parse_wmic_user_names(output) == ['Name', 'Guest']
}

fn test_parse_passwd_user_names_skips_comments_and_empty_lines() {
	lines := [
		'##',
		'# User Database',
		'',
		'root:*:0:0:System Administrator:/var/root:/bin/sh',
		'nobody:*:-2:-2:Unprivileged User:/var/empty:/usr/bin/false',
	]
	assert parse_passwd_user_names(lines) == ['root', 'nobody']
}
