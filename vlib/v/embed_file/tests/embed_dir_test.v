import io.fs
import v.embed_file

const assets = $embed_dir('embed_dir')
const all_assets = $embed_dir('embed_dir', all)
const texts = $embed_files('embed_dir/**/*.txt')

fn test_embed_dir_file_lists() {
	assert assets.files.map(it.name) == ['a.txt', 'sub/b.txt']
	assert all_assets.files.map(it.name) == ['.hidden.txt', 'a.txt', 'sub/.hidden2.txt', 'sub/b.txt']
	assert texts.files.map(it.name) == ['a.txt', 'sub/b.txt']
	assert assets.root == 'embed_dir'
	assert assets.aroot != ''
}

fn test_embed_dir_as_a_filesystem() {
	assert fs.read_file(assets, 'a.txt')! == 'alpha\n'.bytes()
	assert fs.read_file(assets, 'sub/b.txt')! == 'beta\n'.bytes()
	assert fs.read_dir(assets, '.')!.map(it.name()) == ['a.txt', 'sub']
	assert fs.read_dir(assets, 'sub')!.map(it.name()) == ['b.txt']
	assert fs.stat(assets, 'sub')!.is_dir()
	assert !fs.stat(assets, 'a.txt')!.is_dir()
	assert fs.glob(assets, '*.txt')! == ['a.txt']
	sub := fs.sub(assets, 'sub')!
	assert fs.read_file(sub, 'b.txt')! == 'beta\n'.bytes()
}

fn test_embed_dir_rejects_escaping_paths() {
	if _ := assets.open('../a.txt') {
		assert false
	}
	if _ := assets.open('/a.txt') {
		assert false
	}
	if _ := assets.open('missing.txt') {
		assert false
	}
}
