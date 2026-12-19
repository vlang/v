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

fn test_require_vprod_manifest_field() {
	required := vmod.decode("Module { require_vprod: true, name: 'app' }")!
	assert required.require_vprod
	assert required.name == 'app'
	assert vmod.decode(vmod.encode(required))!.require_vprod

	disabled := vmod.decode('Module { require_vprod: false }')!
	assert !disabled.require_vprod
	assert !vmod.decode('Module {}')!.require_vprod
	assert !vmod.encode(disabled).contains('require_vprod')

	for invalid in ["'true'", '1', 'yes', '[]'] {
		vmod.decode('Module { require_vprod: ${invalid} }') or {
			assert err.msg().contains('value of field "require_vprod" must be a boolean')
			continue
		}
		assert false, 'accepted require_vprod: ${invalid}'
	}
}

fn test_value_semantics_manifest_field() {
	library := vmod.decode("Module { name: 'ui2', value_semantics: true }")!
	assert library.value_semantics
	assert library.name == 'ui2'
	assert vmod.decode(vmod.encode(library))!.value_semantics

	disabled := vmod.decode('Module { value_semantics: false }')!
	assert !disabled.value_semantics
	assert !vmod.decode('Module {}')!.value_semantics
	assert !vmod.encode(disabled).contains('value_semantics')

	for invalid in ["'true'", '1', '[]'] {
		vmod.decode('Module { value_semantics: ${invalid} }') or {
			assert err.msg().contains('value of field "value_semantics" must be a boolean')
			continue
		}
		assert false, 'accepted value_semantics: ${invalid}'
	}
}
