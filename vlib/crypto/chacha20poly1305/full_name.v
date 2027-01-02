module chacha20poly1305

// `x.crypto.chacha20poly1305` has the same last name. The compiler shortens a module to its last name, and with
// the module cache it can then take the types of one of the two for those of the other. A check
// such as `if mut c is chacha20poly1305.T` is silently false then, so a key is not wiped. It keeps the full
// path of a module that imports something under its own name, in any build order.
import crypto.subtle as chacha20poly1305

// own_name_import_is_used keeps the import above from being reported as unused.
fn own_name_import_is_used() bool {
	return chacha20poly1305.constant_time_byte_eq(0, 0) == 1
}
