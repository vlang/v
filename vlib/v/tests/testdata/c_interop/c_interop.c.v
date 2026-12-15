module c_interop

#include "@VMODROOT/vlib/v/tests/testdata/c_escaped_fields.h"
#include "@VMODROOT/vlib/v/tests/testdata/enum_named_like_c_typedef.h"

@[typedef]
struct C.EscapedFieldRecord {
	@type   u32
	@module u32
	bytes   [4]u8
}

pub struct Record {
	native C.EscapedFieldRecord
}

// new_record builds a record with escaped C field names.
pub fn new_record(kind u32, module_id u32) Record {
	return Record{
		native: C.EscapedFieldRecord{
			@type:   kind
			@module: module_id
		}
	}
}

pub enum Playback {
	stopped = C.MEDIA_STATE_STOPPED
	paused  = C.MEDIA_STATE_PAUSED
	playing = C.MEDIA_STATE_PLAYING
}
