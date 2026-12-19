type Version = string
type OtherVersion = string
type VersionAlias = Version

type VersionValue = OtherVersion | Version | VersionAlias | int | string

fn version_flags(value VersionValue) []bool {
	version := value is Version
	other := value is OtherVersion
	chained := value is VersionAlias
	text := value is string
	number := value is int
	return [version, other, chained, text, number]
}

fn version_match(value VersionValue) string {
	return match value {
		Version { 'Version' }
		OtherVersion { 'OtherVersion' }
		VersionAlias { 'VersionAlias' }
		string { 'string' }
		int { 'int' }
	}
}

fn version_branch(value VersionValue) string {
	if value is Version {
		return 'Version:${value}'
	}
	if value is OtherVersion {
		return 'OtherVersion:${value}'
	}
	if value is VersionAlias {
		return 'VersionAlias:${value}'
	}
	return version_match(value)
}

fn not_version(value VersionValue) bool {
	return value !is Version
}

fn test_sum_is_distinguishes_aliases_and_their_base_variant() {
	plain := VersionValue('plain')
	version := VersionValue(Version('go1'))
	other := VersionValue(OtherVersion('go2'))
	chained := VersionValue(VersionAlias('go3'))
	number := VersionValue(1)
	assert version_flags(plain) == [false, false, false, true, false]
	assert version_flags(version) == [true, false, false, false, false]
	assert version_flags(other) == [false, true, false, false, false]
	assert version_flags(chained) == [false, false, true, false, false]
	assert version_flags(number) == [false, false, false, false, true]
	assert not_version(plain)
	assert !not_version(version)
	assert not_version(other)
	assert not_version(chained)
	assert version_match(plain) == plain.type_name()
	assert version_match(version) == version.type_name()
	assert version_match(other) == other.type_name()
	assert version_match(chained) == chained.type_name()
	assert version_branch(plain) == 'string'
	assert version_branch(version) == 'Version:go1'
	assert version_branch(other) == 'OtherVersion:go2'
	assert version_branch(chained) == 'VersionAlias:go3'
}
