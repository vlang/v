// vtest build: !tinyc // -prod rejects TinyCC.
// vtest vflags: -prod
import io.fs

const assets = $embed_dir('embed_dir')
const all_assets = $embed_dir('embed_dir', all)
const texts = $embed_files('embed_dir/**/*.txt')

fn test_prod_payloads_are_embedded() {
	assert assets.files.map(it.name) == ['a.txt', 'sub/b.txt']
	assert all_assets.files.len == 4
	assert texts.files.len == 2
	assert fs.read_file(assets, 'a.txt')! == 'alpha\n'.bytes()
	assert fs.read_file(assets, 'sub/b.txt')! == 'beta\n'.bytes()
	assert fs.read_dir(assets, '.')!.map(it.name()) == ['a.txt', 'sub']
}
