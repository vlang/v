import v.vmod
import os

fn test_from_file() {
	os.chdir(os.dir(os.getenv('VEXE'))) or {}
	data := vmod.from_file('./v.mod') or { panic(err) }
	assert data.name == 'V'
	assert data.description == 'The V programming language.'
	// assert data.version == '0.2.1'
	assert data.version.contains('.')
	assert data.version.starts_with('0.')
	assert data.dependencies.len == 0
}

fn test_decode() {
	content := "
	  Module {
		name: 'foobar',
		description: 'Just a sample module'
		version: '0.2.0',
		repo_url: 'https://gitlab.com',
		author: 'Fooz Bar',
		license: 'GPL-2.0',
		dependencies: ['hello'],
		test: 'foo'
	  }
	"
	data := vmod.decode(content) or {
		println(err)
		exit(1)
	}
	assert data.name == 'foobar'
	assert data.version == '0.2.0'
	assert data.description == 'Just a sample module'
	assert data.repo_url == 'https://gitlab.com'
	assert data.author == 'Fooz Bar'
	assert data.license == 'GPL-2.0'
	assert data.dependencies[0] == 'hello'
	assert data.unknown['test'][0] == 'foo'
	vmod.decode('') or {
		assert err.msg() == 'vmod: no content.'
		exit(0)
	}
}

fn test_decode_with_comptime_vmod_file() {
	mod := vmod.decode(@VMOD_FILE) or { panic('Error decoding v.mod') }
	assert mod.name == 'V'
	assert mod.repo_url == 'https://github.com/vlang/v'
	assert mod.license == 'MIT'
}

fn test_required_vprod_manifest_field() {
	required := vmod.decode("Module { required_vprod: true, name: 'app' }")!
	assert required.required_vprod
	assert required.name == 'app'
	assert vmod.decode(vmod.encode(required))!.required_vprod

	disabled := vmod.decode('Module { required_vprod: false }')!
	assert !disabled.required_vprod
	assert !vmod.decode('Module {}')!.required_vprod
	assert !vmod.encode(disabled).contains('required_vprod')

	for invalid in ["'true'", '1', 'yes', '[]'] {
		vmod.decode('Module { required_vprod: ${invalid} }') or {
			assert err.msg().contains('value of field "required_vprod" must be a boolean')
			continue
		}
		assert false, 'accepted required_vprod: ${invalid}'
	}
}
