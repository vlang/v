@[wasm_import_namespace: 'browser']
fn WASM.host_seed() int

fn main() {
	println('hello from the container guest')
	println(WASM.host_seed())
}
