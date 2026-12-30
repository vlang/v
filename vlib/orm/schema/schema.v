module schema

// Dialect is the database a schema snapshot was read from.
pub enum Dialect {
	sqlite
	pg
	mysql
	mssql
	unknown
}

// str returns the name written in a snapshot header.
pub fn (d Dialect) str() string {
	return match d {
		.sqlite { 'sqlite' }
		.pg { 'pg' }
		.mysql { 'mysql' }
		.mssql { 'mssql' }
		else { 'unknown' }
	}
}

// dialect_from_str parses a snapshot header name.
pub fn dialect_from_str(name string) Dialect {
	return match name {
		'sqlite' { .sqlite }
		'pg' { .pg }
		'mysql' { .mysql }
		'mssql' { .mssql }
		else { .unknown }
	}
}

// ColumnKind is the broad family of a column type, used to compare database
// columns with V types without depending on one database's type spelling.
pub enum ColumnKind {
	integer
	float
	boolean
	text
	time
	blob
	json
	decimal
	uuid
	unknown
}

// classify returns the family of sql_type for dialect. It only recognizes
// common spellings; anything else is .unknown, which compatibility checks
// treat as "cannot tell", never as a mismatch.
pub fn classify(dialect Dialect, sql_type string) ColumnKind {
	typ := sql_type.trim_space().to_lower()
	if typ == '' || typ.ends_with('[]') {
		return .unknown
	}
	return match dialect {
		.sqlite { classify_sqlite(typ) }
		.pg { classify_pg(typ) }
		.mysql { classify_mysql(typ) }
		else { classify_generic(typ) }
	}
}

fn classify_sqlite(typ string) ColumnKind {
	// SQLite has type affinity, not fixed types; see
	// https://sqlite.org/datatype3.html#determination_of_column_affinity
	if typ.contains('bool') {
		return .boolean
	}
	if typ.contains('json') {
		return .json
	}
	if typ.contains('date') || typ.contains('time') {
		return .time
	}
	if typ.contains('int') {
		return .integer
	}
	if typ.contains('char') || typ.contains('clob') || typ.contains('text') {
		return .text
	}
	if typ.contains('blob') {
		return .blob
	}
	if typ.contains('real') || typ.contains('floa') || typ.contains('doub') {
		return .float
	}
	if typ.contains('dec') || typ.contains('num') || typ.contains('money') {
		return .decimal
	}
	return .unknown
}

fn classify_pg(typ string) ColumnKind {
	// PostgreSQL ranges and multiranges do not belong to their scalar subtype's family.
	if typ.ends_with('range') {
		return .unknown
	}
	if typ.starts_with('timestamp') || typ.starts_with('date') || typ == 'time'
		|| typ.starts_with('time ') || typ.starts_with('time(') || typ == 'interval' {
		return .time
	}
	if typ in ['boolean', 'bool'] {
		return .boolean
	}
	if typ in ['json', 'jsonb'] {
		return .json
	}
	if typ == 'uuid' {
		return .uuid
	}
	if typ in ['bytea'] {
		return .blob
	}
	if typ in ['numeric', 'decimal', 'money'] || typ.starts_with('numeric(')
		|| typ.starts_with('decimal(') {
		return .decimal
	}
	if typ in ['real', 'double precision', 'float', 'float4', 'float8'] {
		return .float
	}
	if typ in ['smallint', 'integer', 'bigint', 'int', 'int2', 'int4', 'int8', 'serial', 'bigserial',
		'smallserial', 'oid'] {
		return .integer
	}
	if typ in ['text', 'name', 'citext', 'character varying', 'character', 'varchar', 'char', 'bpchar'] || typ.starts_with('character varying(') || typ.starts_with('varchar(')
		|| typ.starts_with('character(') || typ.starts_with('char(') {
		return .text
	}
	return classify_generic(typ)
}

fn classify_mysql(typ string) ColumnKind {
	if typ.starts_with('tinyint(1)') {
		return .boolean
	}
	if typ.starts_with('int') || typ.starts_with('bigint') || typ.starts_with('smallint')
		|| typ.starts_with('mediumint') || typ.starts_with('tinyint') {
		return .integer
	}
	if typ.starts_with('decimal') || typ.starts_with('numeric') || typ.starts_with('money') {
		return .decimal
	}
	if typ.starts_with('float') || typ.starts_with('double') || typ.starts_with('real') {
		return .float
	}
	if typ.starts_with('json') {
		return .json
	}
	if typ.starts_with('datetime') || typ.starts_with('timestamp') || typ.starts_with('date')
		|| typ.starts_with('time') || typ.starts_with('year') {
		return .time
	}
	if typ.starts_with('blob') || typ.starts_with('binary') || typ.starts_with('varbinary') {
		return .blob
	}
	if typ.starts_with('varchar') || typ.starts_with('text') || typ.starts_with('char')
		|| typ.starts_with('enum') || typ.starts_with('set') {
		return .text
	}
	return classify_generic(typ)
}

fn contains_any_word(typ string, candidates []string) bool {
	mut words := []string{}
	mut word := ''
	for c in typ {
		if c.is_letter() || c.is_digit() || c == `_` {
			word += c.ascii_str()
		} else if word != '' {
			words << word
			word = ''
		}
	}
	if word != '' {
		words << word
	}
	return words.any(it in candidates)
}

fn classify_generic(typ string) ColumnKind {
	if typ.contains('bool') {
		return .boolean
	}
	if contains_any_word(typ, ['int', 'integer', 'bigint', 'smallint', 'tinyint', 'mediumint',
		'int2', 'int4', 'int8', 'serial', 'bigserial', 'smallserial']) {
		return .integer
	}
	if typ.contains('date') || typ.contains('time') {
		return .time
	}
	if typ.contains('json') {
		return .json
	}
	if typ.contains('uuid') {
		return .uuid
	}
	if typ.contains('char') || typ.contains('text') || typ.contains('clob') {
		return .text
	}
	if typ.contains('blob') || typ.contains('binary') {
		return .blob
	}
	if typ.contains('real') || typ.contains('floa') || typ.contains('doub') {
		return .float
	}
	if typ.contains('dec') || typ.contains('num') {
		return .decimal
	}
	return .unknown
}

// Column is one column of a database table.
pub struct Column {
pub mut:
	name       string
	sql_type   string // the type as the database reports it
	nullable   bool
	default    string
	is_primary bool
	is_unique  bool
}

// ForeignKey is one column that references another table's column.
pub struct ForeignKey {
pub:
	column     string
	table      string
	ref_column string
}

// Table is one database table.
pub struct Table {
pub mut:
	name         string
	columns      []Column
	foreign_keys []ForeignKey
}

// column returns the column named name.
pub fn (t &Table) column(name string) ?Column {
	for column in t.columns {
		if column.name == name {
			return column
		}
	}
	return none
}

// Schema is a snapshot of the tables of one database.
pub struct Schema {
pub mut:
	dialect Dialect
	tables  map[string]Table
}

// table returns the table named name.
pub fn (s &Schema) table(name string) ?Table {
	if name in s.tables {
		return s.tables[name]
	}
	return none
}

// column returns the column named column of table.
pub fn (s &Schema) column(table string, column string) ?Column {
	t := s.table(table) or { return none }
	return t.column(column)
}

// table_names returns the table names in sorted order.
pub fn (s &Schema) table_names() []string {
	mut names := s.tables.keys()
	names.sort()
	return names
}

const format_version = '1'

// encode renders the snapshot in the line format that `decode` reads. Tables
// are sorted, so the same schema always encodes to the same text.
pub fn (s &Schema) encode() string {
	mut lines := ['orm-schema\t${format_version}\t${s.dialect.str()}']
	for name in s.table_names() {
		table := s.tables[name]
		lines << 'table\t${escape_field(table.name)}'
		for column in table.columns {
			lines << 'column\t${escape_field(table.name)}\t${escape_field(column.name)}\t' +
				'${escape_field(column.sql_type)}\t${int(column.nullable)}\t' +
				'${int(column.is_primary)}\t${int(column.is_unique)}\t${escape_field(column.default)}'
		}
		mut fks := table.foreign_keys.clone()
		fks.sort(a.column < b.column)
		for fk in fks {
			lines << 'fk\t${escape_field(table.name)}\t${escape_field(fk.column)}\t' +
				'${escape_field(fk.table)}\t${escape_field(fk.ref_column)}'
		}
	}
	return lines.join('\n') + '\n'
}

// decode parses a snapshot written by `encode`.
pub fn decode(text string) !Schema {
	mut s := Schema{}
	mut seen_header := false
	for line_nr, line in text.split_into_lines() {
		if line.trim_space() == '' {
			continue
		}
		parts := line.split('\t')
		if !seen_header {
			if parts.len != 3 || parts[0] != 'orm-schema' {
				return error('invalid ORM schema header on line ${line_nr + 1}')
			}
			if parts[1] != format_version {
				return error('unsupported ORM schema format version `${parts[1]}` on line ${line_nr + 1}')
			}
			s.dialect = dialect_from_str(parts[2])
			seen_header = true
			continue
		}
		match parts[0] {
			'table' {
				if parts.len != 2 {
					return error('invalid table record on line ${line_nr + 1}')
				}
				name := unescape_field(parts[1])!
				if name in s.tables {
					return error('duplicate table `${name}` on line ${line_nr + 1}')
				}
				s.tables[name] = Table{
					name: name
				}
			}
			'column' {
				if parts.len != 8 {
					return error('invalid column record on line ${line_nr + 1}')
				}
				table_name := unescape_field(parts[1])!
				if table_name !in s.tables {
					return error('column for unknown table `${table_name}` on line ${line_nr + 1}')
				}
				s.tables[table_name].columns << Column{
					name:       unescape_field(parts[2])!
					sql_type:   unescape_field(parts[3])!
					nullable:   parts[4] == '1'
					is_primary: parts[5] == '1'
					is_unique:  parts[6] == '1'
					default:    unescape_field(parts[7])!
				}
			}
			'fk' {
				if parts.len != 5 {
					return error('invalid foreign key record on line ${line_nr + 1}')
				}
				table_name := unescape_field(parts[1])!
				if table_name !in s.tables {
					return error('foreign key for unknown table `${table_name}` on line ${line_nr + 1}')
				}
				s.tables[table_name].foreign_keys << ForeignKey{
					column:     unescape_field(parts[2])!
					table:      unescape_field(parts[3])!
					ref_column: unescape_field(parts[4])!
				}
			}
			else {
				return error('unknown record `${parts[0]}` on line ${line_nr + 1}')
			}
		}
	}
	if !seen_header {
		return error('empty ORM schema')
	}
	return s
}

fn escape_field(value string) string {
	mut out := []u8{}
	for c in value.bytes() {
		match c {
			`\\` {
				out << `\\`
				out << `\\`
			}
			`\t` {
				out << `\\`
				out << `t`
			}
			`\n` {
				out << `\\`
				out << `n`
			}
			`\r` {
				out << `\\`
				out << `r`
			}
			else {
				out << c
			}
		}
	}
	return out.bytestr()
}

fn unescape_field(value string) !string {
	mut out := []u8{}
	mut i := 0
	for i < value.len {
		c := value[i]
		if c != `\\` {
			out << c
			i++
			continue
		}
		i++
		if i >= value.len {
			return error('trailing escape in `${value}`')
		}
		match value[i] {
			`\\` { out << `\\` }
			`t` { out << `\t` }
			`n` { out << `\n` }
			`r` { out << `\r` }
			else { return error('unknown escape `\\${value[i].ascii_str()}` in `${value}`') }
		}
		i++
	}
	return out.bytestr()
}
