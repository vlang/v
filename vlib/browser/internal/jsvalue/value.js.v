module jsvalue

// V3 resolves JS names globally. Declare the opaque JavaScript value once,
// even when a program imports several browser modules.
// A foreign struct passes the value through without interface boxing.
pub struct JS.Any {}
