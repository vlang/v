module tzdata

fn test_embedded_zip_serves_a_shipped_zone() {
	data := load_from_embedded_zoneinfo('Asia/Shanghai')!
	assert data.len > 0
	assert data[0..4].bytestr() == 'TZif'
}

fn test_embedded_zip_rejects_an_unknown_zone() {
	if _ := load_from_embedded_zoneinfo('Not/AZone') {
		assert false, 'an unknown zone must not be found in the embedded zip'
	} else {
		assert err.msg().contains('unknown time zone location')
	}
}

fn test_embedded_zip_rejects_empty_data() {
	if _ := read_uncompressed_zip_entry([]u8{}, 'UTC') {
		assert false, 'empty data is not a zip archive'
	} else {
		assert err.msg() == 'invalid embedded zoneinfo.zip'
	}
}
