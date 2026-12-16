module types

import v.flat

// OwnershipTemporaryCallSpec carries a concrete generic call identity from
// lowering into the ownership checker. An empty name means no specialization.
pub struct OwnershipTemporaryCallSpec {
pub:
	call            flat.NodeId
	name            string
	template        flat.NodeId
	result_type     u32
	template_intact bool
}
