interface StorageStringer {
	str() string
}

fn storage_string(value StorageStringer) string {
	return value.str()
}

struct OptionalStringStorage {
	dynamic []?string
	fixed   [2]?string
	mapped  map[string]?string
}

fn test_interface_implicit_str_option_strings() {
	value := OptionalStringStorage{
		dynamic: [?string('hello'), none]
		fixed:   [?string('fixed'), none]!
		mapped:  {
			'present': ?string('mapped')
			'absent':  ?string(none)
		}
	}
	assert storage_string(value) == "OptionalStringStorage{
    dynamic: [Option('hello'), Option(none)]
    fixed: [Option('fixed'), Option(none)]
    mapped: {'present': Option('mapped'), 'absent': Option(none)}
}"
}

struct OptionalContainerStorage {
	arrays       []?[]int
	maps         []?map[string]int
	fixed_arrays []?[2]int
}

fn test_interface_implicit_str_option_containers() {
	entries := {
		'answer': 42
	}
	value := OptionalContainerStorage{
		arrays:       [?[]int([1, 2]), none]
		maps:         [?map[string]int(entries), none]
		fixed_arrays: [?[2]int([3, 4]!), ?[2]int(none)]
	}
	assert storage_string(value) == "OptionalContainerStorage{
    arrays: [Option([1, 2]), Option(none)]
    maps: [Option({'answer': 42}), Option(none)]
    fixed_arrays: [Option([3, 4]), Option(none)]
}"
}

struct OptionalNumberStorage {
	bytes  []?u8
	floats []?f64
	wide   []?u64
}

fn test_interface_implicit_str_option_number_layouts() {
	value := OptionalNumberStorage{
		bytes:  [?u8(7), none]
		floats: [?f64(1.25), none]
		wide:   [?u64(4294967297), none]
	}
	assert storage_string(value) == 'OptionalNumberStorage{
    bytes: [Option(7), Option(none)]
    floats: [Option(1.25), Option(none)]
    wide: [Option(4294967297), Option(none)]
}'
}

type OptionalStorageText = ?string

type OptionalStorageTexts = []OptionalStorageText

struct NestedOptionalStorage {
	aliases []OptionalStorageTexts
	fixed   [][2]?string
}

fn test_interface_implicit_str_nested_option_storage() {
	value := NestedOptionalStorage{
		aliases: [OptionalStorageTexts([?OptionalStorageText('alias'), ?OptionalStorageText(none)])]
		fixed:   [[?string('nested'), none]!]
	}
	assert storage_string(value) == "NestedOptionalStorage{
    aliases: [[Option('alias'), Option(none)]]
    fixed: [[Option('nested'), Option(none)]]
}"
}

struct SharedStringStorage {
	text   shared string
	values shared []int
	mapped shared map[string]int
}

fn test_interface_implicit_str_shared_field_storage() {
	value := SharedStringStorage{
		text:   'hello'
		values: [1, 2]
		mapped: {
			'answer': 42
		}
	}
	assert storage_string(value) == "SharedStringStorage{
    text: 'hello'
    values: [1, 2]
    mapped: {'answer': 42}
}"
}
