module font

// An OTTO container with a CID-keyed Top DICT, which names ROS and uses
// per-font Private dicts instead of a Top DICT Private entry.
fn test_cid_cff_face_reports_unsupported_outline() {
	mut cff := [u8(1), 0, 4, 1]
	cff << cff_write_index(['CIDFont'.bytes()])!
	// ROS (registry SID, ordering SID, supplement), CharStrings, FDArray,
	// FDSelect. Only the Top DICT is needed to reject this outline kind.
	cff << cff_write_index([[u8(139), 139, 139, 12, 30, 139, 17, 139, 12, 36, 139, 12, 37]])!
	cff << [u8(0), 0, 0, 0] // empty String and Global Subrs INDEXes
	mut builder := new_builder(0x4f54544f)
	builder.set(tag_head, build_head(1000, [0, 0, 0, 0]!, false)!)!
	builder.set(tag_cff, cff)!
	data := builder.build()!
	if _ := new_face(data) {
		assert false, 'CID-keyed CFF must not load as a drawable face'
	} else {
		assert err.msg().contains('CID-keyed CFF fonts are not supported')
	}
}

fn test_name_keyed_cff_face_still_loads() {
	cff := build_cff_table([GlyfOutline{}], 1, 'TestFont')!
	mut builder := new_builder(0x4f54544f)
	builder.set(tag_head, build_head(1000, [0, 0, 0, 0]!, false)!)!
	builder.set(tag_cff, cff)!
	builder.set(tag_maxp, build_maxp_05(1)!)!
	face := new_face(builder.build()!)!
	assert face.num_glyphs == 1
}
