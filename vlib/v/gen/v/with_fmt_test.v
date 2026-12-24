module v

fn test_with_block_formats_and_roundtrips() {
	source := "fn demo(alloc int) {\n\twith alloc {\n\t\tprintln(alloc)\n\t\tif alloc > 0 {\n\t\t\tprintln('nested')\n\t\t}\n\t}\n}\n"
	formatted := format_text(source)!
	assert formatted == source
}
