@[has_globals]
module time

const zoneinfo_unix_sources = [
	'/usr/share/zoneinfo',
	'/usr/share/lib/zoneinfo',
	'/usr/lib/locale/TZ',
	'/etc/zoneinfo',
]!

const max_posix_transition_seconds = 167 * seconds_per_hour + 59 * seconds_per_minute + 59

// The loaders are guarded by a lock of this module rather than declared `shared`:
// a shared global makes every program that imports `time` compile `sync` too.
struct ZoneinfoLoaderNode {
mut:
	loader ZoneinfoLoaderFn @[required]
	next   &ZoneinfoLoaderNode = nil
}

__global zoneinfo_loaders_head &ZoneinfoLoaderNode
__global zoneinfo_loaders_tail &ZoneinfoLoaderNode
__global zoneinfo_loaders_count int

// register_zoneinfo_loader registers a fallback loader for IANA time zone data.
// Registered loaders are used after ZONEINFO, system zoneinfo paths, and V's
// installed zoneinfo.zip have been tried.
pub fn register_zoneinfo_loader(loader ZoneinfoLoaderFn) {
	zoneinfo_loaders_lock()
	// Registry entries outlive the registering thread and its scoped allocator.
	// Scanned heap storage also keeps captured GC pointers in function values live.
	mut node := unsafe { &ZoneinfoLoaderNode(vcalloc_heap(int(sizeof(ZoneinfoLoaderNode)))) }
	node.loader = loader
	if zoneinfo_loaders_tail == nil {
		zoneinfo_loaders_head = node
	} else {
		zoneinfo_loaders_tail.next = node
	}
	zoneinfo_loaders_tail = node
	zoneinfo_loaders_count++
	zoneinfo_loaders_unlock()
}

// load_location loads an IANA time zone location from ZONEINFO, system zoneinfo
// paths, V's installed zoneinfo.zip, or registered fallback loaders.
pub fn load_location(name string) !&Location {
	if name == '' || name.contains('..') || name.starts_with('/') || name.starts_with('\\') {
		return error('invalid time zone location "${name}"')
	}
	if name == 'Local' {
		return local_location()
	}
	if name in ['UTC', 'Etc/UTC', 'Etc/GMT', 'GMT'] {
		zone_name := if name == 'GMT' || name == 'Etc/GMT' { 'GMT' } else { 'UTC' }
		return &Location{
			name:  name
			zones: [Zone{
				name:   zone_name
				offset: 0
			}]
		}
	}
	return load_zoneinfo_location(name)
}

// zone_at returns the active zone rule for `unix_time`.
pub fn (loc &Location) zone_at(unix_time i64) !Zone {
	if loc.zones.len == 0 {
		return error('time zone location "${loc.name}" has no zone rules')
	}
	if loc.has_posix
		&& (loc.transitions.len == 0 || unix_time >= loc.transitions[loc.transitions.len - 1].when) {
		return loc.posix.zone_at(unix_time)
	}
	if loc.transitions.len == 0 {
		return loc.zones[0]
	}
	if unix_time < loc.transitions[0].when {
		return loc.zones[loc.first_standard_zone_index()]
	}
	mut lo := 0
	mut hi := loc.transitions.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if loc.transitions[mid].when <= unix_time {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	tx := loc.transitions[lo - 1]
	if tx.index < 0 || tx.index >= loc.zones.len {
		return error('time zone location "${loc.name}" has an invalid transition')
	}
	return loc.zones[tx.index]
}

// offset_at returns the UTC offset in seconds for `unix_time` in the location.
pub fn (loc &Location) offset_at(unix_time i64) !int {
	return (loc.zone_at(unix_time)!).offset
}

// unix_to_local resolves a Unix timestamp to a Time in the location.
pub fn (loc &Location) unix_to_local(unix_time i64) !Time {
	return loc.unix_nanosecond_to_local(unix_time, 0)
}

// unix_nanosecond_to_local resolves a Unix timestamp and nanosecond to a Time
// in the location.
// The returned `Time` keeps `unix` as the absolute UTC epoch instant; the
// calendar fields are the wall time in `loc`. `is_local` stays false.
// A `nanosecond` outside `0 .. 999_999_999` is carried into `unix_time`, as in `unix_nanosecond`.
pub fn (loc &Location) unix_nanosecond_to_local(unix_time i64, nanosecond int) !Time {
	if nanosecond < 0 || nanosecond >= 1_000_000_000 {
		utc_time := unix_nanosecond(unix_time, nanosecond)
		return loc.unix_nanosecond_to_local(utc_time.unix, utc_time.nanosecond)
	}
	zone := loc.zone_at(unix_time)!
	local := unix_nanosecond(unix_time + i64(zone.offset), nanosecond)
	return Time{
		loc:        loc
		unix:       unix_time
		year:       local.year
		month:      local.month
		day:        local.day
		hour:       local.hour
		minute:     local.minute
		second:     local.second
		nanosecond: nanosecond
	}
}

// in resolves `t` as a Time in `loc`.
pub fn (t Time) in(loc &Location) !Time {
	return loc.unix_nanosecond_to_local(t.unix(), t.nanosecond)
}

// location returns the IANA location associated with `t`, if any.
pub fn (t Time) location() ?&Location {
	if !t.has_location() {
		return none
	}
	return t.loc
}

// zone returns the active zone rule for `t`, if it has an IANA location.
pub fn (t Time) zone() !Zone {
	if loc := t.location() {
		return loc.zone_at(t.unix())
	}
	return error('time has no IANA location')
}

fn (loc &Location) first_standard_zone_index() int {
	for i, zone in loc.zones {
		if !zone.is_dst {
			return i
		}
	}
	return 0
}

fn location_from_posix_rule(name string, rule PosixZoneRule) &Location {
	mut zones := [
		Zone{
			name:   rule.std_name
			offset: rule.std_offset
		},
	]
	if rule.has_dst {
		zones << Zone{
			name:   rule.dst_name
			offset: rule.dst_offset
			is_dst: true
		}
	}
	return &Location{
		name:      name
		zones:     zones
		posix:     rule
		has_posix: true
	}
}

fn load_zoneinfo_location(name string) !&Location {
	zoneinfo := zoneinfo_getenv('ZONEINFO') or { '' }
	mut sources := []string{}
	if zoneinfo != '' {
		sources << zoneinfo
	}
	sources << platform_zoneinfo_sources()
	return load_zoneinfo_location_from_sources(name, sources, zoneinfo_loaders_snapshot())
}

fn zoneinfo_loaders_snapshot() []ZoneinfoLoaderFn {
	zoneinfo_loaders_lock()
	mut loaders := []ZoneinfoLoaderFn{cap: zoneinfo_loaders_count}
	mut cursor := zoneinfo_loaders_head
	for cursor != nil {
		loaders << cursor.loader
		cursor = cursor.next
	}
	zoneinfo_loaders_unlock()
	return loaders
}

fn load_zoneinfo_location_from_sources(name string, sources []string, loaders []ZoneinfoLoaderFn) !&Location {
	mut first_parse_error := ?IError(none)
	for source in sources {
		if data := load_zoneinfo_from_source(source, name) {
			loc := parse_tzif_location(name, data) or {
				if first_parse_error == none {
					first_parse_error = err
				}
				continue
			}
			return loc
		}
	}
	for loader in loaders {
		if data := loader(name) {
			loc := parse_tzif_location(name, data) or {
				if first_parse_error == none {
					first_parse_error = err
				}
				continue
			}
			return loc
		}
	}
	if err := first_parse_error {
		return err
	}
	return error('unknown time zone location "${name}"')
}

fn platform_zoneinfo_sources() []string {
	mut sources := []string{}
	$if !windows {
		$if macos {
			sources << '/usr/share/zoneinfo.default'
		}
		for source in zoneinfo_unix_sources {
			sources << source
		}
	}
	sources << zoneinfo_vroot_zip
	return sources
}

fn load_zoneinfo_from_source(source string, name string) ![]u8 {
	if zoneinfo_is_dir(source) {
		return zoneinfo_read_file(zoneinfo_join(source, name))
	}
	if zoneinfo_is_file(source) {
		return read_zoneinfo_zip_entry(source, name)
	}
	return error('time zone source "${source}" does not exist')
}

fn read_zoneinfo_zip_entry(zip_path string, name string) ![]u8 {
	return read_uncompressed_zoneinfo_zip_entry(zoneinfo_read_file(zip_path)!, name)
}

fn read_uncompressed_zoneinfo_zip_entry(data []u8, name string) ![]u8 {
	eocd := find_zoneinfo_zip_end_of_central_directory(data)!
	if read_zip_u16(data, eocd + 4) != 0 || read_zip_u16(data, eocd + 6) != 0
		|| read_zip_u16(data, eocd + 8) != read_zip_u16(data, eocd + 10) {
		return error('unsupported multi-disk zoneinfo.zip')
	}
	entries := read_zip_u16(data, eocd + 10)
	central_size := u64(read_zip_u32(data, eocd + 12))
	central_offset := u64(read_zip_u32(data, eocd + 16))
	if central_offset > u64(eocd) || central_size > u64(eocd) - central_offset {
		return error('invalid zoneinfo.zip')
	}
	mut pos := int(central_offset)
	for _ in 0 .. entries {
		if pos < 0 || pos > data.len - 46 || read_zip_u32(data, pos) != 0x0201_4b50 {
			return error('invalid zoneinfo.zip')
		}
		flags := read_zip_u16(data, pos + 8)
		method := read_zip_u16(data, pos + 10)
		compressed_size := u64(read_zip_u32(data, pos + 20))
		size := u64(read_zip_u32(data, pos + 24))
		name_len := int(read_zip_u16(data, pos + 28))
		extra_len := int(read_zip_u16(data, pos + 30))
		comment_len := int(read_zip_u16(data, pos + 32))
		local_header := u64(read_zip_u32(data, pos + 42))
		record_len := 46 + name_len + extra_len + comment_len
		if record_len > data.len - pos {
			return error('invalid zoneinfo.zip')
		}
		entry_name := data[pos + 46..pos + 46 + name_len].bytestr()
		pos += record_len
		if entry_name != name {
			continue
		}
		if flags & 1 != 0 {
			return error('unsupported encrypted time zone entry "${name}"')
		}
		if method != 0 || compressed_size != size {
			return error('unsupported compressed time zone entry "${name}"')
		}
		if local_header > u64(data.len) || size > u64(data.len) {
			return error('invalid time zone entry "${name}"')
		}
		return read_zip_file_data(data, int(local_header), name, int(size))
	}
	return error('unknown time zone location "${name}"')
}

fn read_zip_file_data(data []u8, pos int, name string, size int) ![]u8 {
	if pos < 0 || size < 0 || pos > data.len - 30 || read_zip_u32(data, pos) != 0x0403_4b50 {
		return error('invalid time zone entry "${name}"')
	}
	if read_zip_u16(data, pos + 8) != 0 {
		return error('invalid time zone entry "${name}"')
	}
	name_len := int(read_zip_u16(data, pos + 26))
	extra_len := int(read_zip_u16(data, pos + 28))
	header_len := 30 + name_len + extra_len
	if header_len > data.len - pos {
		return error('invalid time zone entry "${name}"')
	}
	if data[pos + 30..pos + 30 + name_len].bytestr() != name {
		return error('invalid time zone entry "${name}"')
	}
	data_start := pos + header_len
	if size > data.len - data_start {
		return error('truncated time zone entry "${name}"')
	}
	data_end := data_start + size
	return data[data_start..data_end].clone()
}

fn find_zoneinfo_zip_end_of_central_directory(data []u8) !int {
	if data.len < 22 {
		return error('invalid zoneinfo.zip')
	}
	max_comment_len := 65_535
	min_pos := if data.len > max_comment_len + 22 { data.len - max_comment_len - 22 } else { 0 }
	for pos := data.len - 22; pos >= min_pos; pos-- {
		if read_zip_u32(data, pos) == 0x0605_4b50
			&& int(read_zip_u16(data, pos + 20)) == data.len - pos - 22 {
			return pos
		}
	}
	return error('invalid zoneinfo.zip')
}

fn read_zip_u16(data []u8, offset int) int {
	if offset < 0 || offset > data.len - 2 {
		return 0
	}
	return int(u16(data[offset]) | (u16(data[offset + 1]) << 8))
}

fn read_zip_u32(data []u8, offset int) u32 {
	if offset < 0 || offset > data.len - 4 {
		return 0
	}
	return u32(data[offset]) | (u32(data[offset + 1]) << 8) | (u32(data[offset + 2]) << 16) | (u32(data[offset + 3]) << 24)
}

fn parse_tzif_location(name string, data []u8) !&Location {
	mut pos := 0
	header := read_tzif_header(data, pos)!
	pos += 44
	if header.version == `2` || header.version == `3` || header.version == `4` {
		size := tzif_data_size(header, 4)!
		if pos > data.len || size > data.len - pos {
			return error('truncated TZif data for "${name}"')
		}
		pos += size
		header2 := read_tzif_header(data, pos)!
		pos += 44
		return parse_tzif_data(name, data, pos, header2, 8)!
	}
	return parse_tzif_data(name, data, pos, header, 4)!
}

struct TzifHeader {
	version   u8
	ttisgmt   int
	ttisstd   int
	leap      int
	time      int
	typ       int
	character int
}

fn read_tzif_header(data []u8, offset int) !TzifHeader {
	if offset < 0 || offset > data.len - 44 || data[offset..offset + 4].bytestr() != 'TZif' {
		return error('invalid TZif data')
	}
	header := TzifHeader{
		version:   data[offset + 4]
		ttisgmt:   read_be_i32(data, offset + 20)
		ttisstd:   read_be_i32(data, offset + 24)
		leap:      read_be_i32(data, offset + 28)
		time:      read_be_i32(data, offset + 32)
		typ:       read_be_i32(data, offset + 36)
		character: read_be_i32(data, offset + 40)
	}
	if header.ttisgmt < 0 || header.ttisstd < 0 || header.leap < 0 || header.time < 0
		|| header.typ < 0 || header.character < 0 {
		return error('invalid TZif header counts')
	}
	return header
}

fn tzif_data_size(header TzifHeader, time_size int) !int {
	size := i64(header.time) * i64(time_size) + i64(header.time) + i64(header.typ) * 6 +
		i64(header.character) + i64(header.leap) * i64(time_size + 4) + i64(header.ttisstd) +
		i64(header.ttisgmt)
	if size > i64(max_int) {
		return error('TZif data is too large')
	}
	return int(size)
}

fn parse_tzif_data(name string, data []u8, start int, header TzifHeader, time_size int) !&Location {
	if header.typ <= 0 {
		return error('time zone location "${name}" has no zone rules')
	}
	size := tzif_data_size(header, time_size)!
	if start < 0 || start > data.len || size > data.len - start {
		return error('truncated TZif data for "${name}"')
	}
	mut pos := start
	mut times := []i64{len: header.time}
	for i in 0 .. header.time {
		times[i] = if time_size == 8 {
			read_be_i64(data, pos)
		} else {
			i64(read_be_i32(data, pos))
		}
		pos += time_size
	}
	mut indices := []int{len: header.time}
	for i in 0 .. header.time {
		indices[i] = int(data[pos])
		pos++
	}
	mut zone_offsets := []int{len: header.typ}
	mut zone_is_dst := []bool{len: header.typ}
	mut zone_abbr_indices := []int{len: header.typ}
	for i in 0 .. header.typ {
		zone_offsets[i] = read_be_i32(data, pos)
		zone_is_dst[i] = data[pos + 4] != 0
		zone_abbr_indices[i] = int(data[pos + 5])
		pos += 6
	}
	abbreviations := data[pos..pos + header.character]
	pos += header.character
	mut zones := []Zone{cap: header.typ}
	for i in 0 .. header.typ {
		zones << Zone{
			name:   tzif_abbreviation(abbreviations, zone_abbr_indices[i])
			offset: zone_offsets[i]
			is_dst: zone_is_dst[i]
		}
	}
	mut transitions := []ZoneTransition{cap: header.time}
	for i in 0 .. header.time {
		if indices[i] >= zones.len {
			return error('invalid TZif transition in "${name}"')
		}
		transitions << ZoneTransition{
			when:  times[i]
			index: indices[i]
		}
	}
	pos += header.leap * (time_size + 4) + header.ttisstd + header.ttisgmt
	posix, has_posix := parse_posix_tail(data, pos)
	return &Location{
		name:        name
		zones:       zones
		transitions: transitions
		posix:       posix
		has_posix:   has_posix
	}
}

fn parse_posix_tail(data []u8, start int) (PosixZoneRule, bool) {
	if start >= data.len || data[start] != `\n` {
		return PosixZoneRule{}, false
	}
	mut end := start + 1
	for end < data.len && data[end] != `\n` {
		end++
	}
	if end <= start + 1 {
		return PosixZoneRule{}, false
	}
	rule := parse_posix_zone_rule(data[start + 1..end].bytestr()) or {
		return PosixZoneRule{}, false
	}
	return rule, true
}

fn parse_posix_zone_rule(text string) !PosixZoneRule {
	std_name, mut pos := parse_posix_name(text, 0)!
	std_offset, next_pos := parse_posix_offset(text, pos)!
	pos = next_pos
	if pos == text.len {
		return PosixZoneRule{
			std_name:   std_name
			std_offset: std_offset
		}
	}
	dst_name, dst_name_end := parse_posix_name(text, pos)!
	pos = dst_name_end
	mut dst_offset := std_offset + seconds_per_hour
	if pos < text.len && text[pos] != `,` {
		parsed_dst_offset, offset_end := parse_posix_offset(text, pos)!
		dst_offset = parsed_dst_offset
		pos = offset_end
	}
	if pos == text.len {
		return PosixZoneRule{
			std_name:   std_name
			std_offset: std_offset
			dst_name:   dst_name
			dst_offset: dst_offset
			start:      default_posix_dst_start_rule()
			end:        default_posix_dst_end_rule()
			has_dst:    true
		}
	}
	if pos >= text.len || text[pos] != `,` {
		return error('unsupported POSIX time zone rule "${text}"')
	}
	parts := text[pos + 1..].split(',')
	if parts.len != 2 {
		return error('unsupported POSIX time zone rule "${text}"')
	}
	return PosixZoneRule{
		std_name:   std_name
		std_offset: std_offset
		dst_name:   dst_name
		dst_offset: dst_offset
		start:      parse_posix_rule(parts[0])!
		end:        parse_posix_rule(parts[1])!
		has_dst:    true
	}
}

fn parse_posix_name(text string, start int) !(string, int) {
	if start >= text.len {
		return error('missing POSIX time zone name')
	}
	if text[start] == `<` {
		mut pos := start + 1
		for pos < text.len && text[pos] != `>` {
			pos++
		}
		if pos >= text.len {
			return error('unterminated POSIX time zone name')
		}
		// substr returns an independent copy, so the caller owns the name.
		return text.substr(start + 1, pos), pos + 1
	}
	mut pos := start
	for pos < text.len && ((text[pos] >= `A` && text[pos] <= `Z`)
		|| (text[pos] >= `a` && text[pos] <= `z`)) {
		pos++
	}
	if pos == start {
		return error('missing POSIX time zone name')
	}
	// substr returns an independent copy, so the caller owns the name.
	return text.substr(start, pos), pos
}

fn parse_posix_offset(text string, start int) !(int, int) {
	mut pos := start
	mut sign := -1
	if pos < text.len && text[pos] == `-` {
		sign = 1
		pos++
	} else if pos < text.len && text[pos] == `+` {
		pos++
	}
	hour_value, hour_end := parse_posix_number(text, pos)!
	pos = hour_end
	mut minute_value := 0
	mut second_value := 0
	if pos < text.len && text[pos] == `:` {
		minute_value, pos = parse_posix_number(text, pos + 1)!
	}
	if pos < text.len && text[pos] == `:` {
		second_value, pos = parse_posix_number(text, pos + 1)!
	}
	if hour_value > 168 || minute_value > 59 || second_value > 59 {
		return error('unsupported POSIX time zone offset "${text[start..pos]}"')
	}
	return sign * (hour_value * seconds_per_hour + minute_value * seconds_per_minute + second_value), pos
}

fn default_posix_dst_start_rule() PosixRule {
	return PosixRule{
		kind:    .month_week_day
		month:   3
		week:    2
		weekday: 0
		seconds: 2 * seconds_per_hour
	}
}

fn default_posix_dst_end_rule() PosixRule {
	return PosixRule{
		kind:    .month_week_day
		month:   11
		week:    1
		weekday: 0
		seconds: 2 * seconds_per_hour
	}
}

fn parse_posix_rule(text string) !PosixRule {
	rule_parts := text.split('/')
	if rule_parts.len == 0 || rule_parts.len > 2 {
		return error('unsupported POSIX time zone date rule "${text}"')
	}
	date := rule_parts[0]
	seconds, basis := if rule_parts.len > 1 {
		parse_posix_time(rule_parts[1])!
	} else {
		2 * seconds_per_hour, PosixTimeBasis.wall
	}
	if date.starts_with('M') {
		date_parts := date[1..].split('.')
		if date_parts.len != 3 {
			return error('unsupported POSIX time zone date rule "${text}"')
		}
		month := parse_posix_number_text(date_parts[0])!
		week := parse_posix_number_text(date_parts[1])!
		weekday := parse_posix_number_text(date_parts[2])!
		if month < 1 || month > 12 || week < 1 || week > 5 || weekday < 0 || weekday > 6 {
			return error('unsupported POSIX time zone date rule "${text}"')
		}
		return PosixRule{
			kind:    .month_week_day
			month:   month
			week:    week
			weekday: weekday
			seconds: seconds
			basis:   basis
		}
	}
	if date.starts_with('J') {
		day := parse_posix_number_text(date[1..])!
		if day < 1 || day > 365 {
			return error('unsupported POSIX time zone date rule "${text}"')
		}
		return PosixRule{
			kind:    .julian_no_leap
			day:     day
			seconds: seconds
			basis:   basis
		}
	}
	day := parse_posix_number_text(date)!
	if day < 0 || day > 365 {
		return error('unsupported POSIX time zone date rule "${text}"')
	}
	return PosixRule{
		kind:    .day_of_year
		day:     day
		seconds: seconds
		basis:   basis
	}
}

fn posix_rule_date(year int, rule PosixRule) (int, int, int) {
	match rule.kind {
		.month_week_day {
			return year, rule.month, posix_month_week_day(year, rule)
		}
		.julian_no_leap {
			mut ordinal := rule.day
			if is_leap_year(year) && ordinal >= 60 {
				ordinal++
			}
			return date_from_year_day(year, ordinal)
		}
		.day_of_year {
			return date_from_year_day(year, rule.day + 1)
		}
	}
}

fn date_from_year_day(year int, ordinal int) (int, int, int) {
	mut day := ordinal
	for month in 1 .. 13 {
		days := month_days[month - 1] + if month == 2 && is_leap_year(year) { 1 } else { 0 }
		if day <= days {
			return year, month, day
		}
		day -= days
	}
	return year + 1, 1, day
}

fn parse_posix_time(text string) !(int, PosixTimeBasis) {
	if text == '' {
		return error('unsupported POSIX time "${text}"')
	}
	mut pos := 0
	mut sign := 1
	if text[pos] == `-` {
		sign = -1
		pos++
	} else if text[pos] == `+` {
		pos++
	}
	hour_value, hour_end := parse_posix_number(text, pos)!
	pos = hour_end
	mut minute_value := 0
	mut second_value := 0
	if pos < text.len && text[pos] == `:` {
		minute_value, pos = parse_posix_number(text, pos + 1)!
	}
	if pos < text.len && text[pos] == `:` {
		second_value, pos = parse_posix_number(text, pos + 1)!
	}
	mut basis := PosixTimeBasis.wall
	if pos < text.len {
		basis = match text[pos] {
			`w` { PosixTimeBasis.wall }
			`s` { PosixTimeBasis.standard }
			`u`, `g`, `z` { PosixTimeBasis.utc }
			else { return error('unsupported POSIX time "${text}"') }
		}
		pos++
	}
	if pos != text.len || minute_value > 59 || second_value > 59 {
		return error('unsupported POSIX time "${text}"')
	}
	seconds := hour_value * seconds_per_hour + minute_value * seconds_per_minute + second_value
	if seconds > max_posix_transition_seconds {
		return error('unsupported POSIX time "${text}"')
	}
	return sign * seconds, basis
}

fn parse_posix_number(text string, start int) !(int, int) {
	mut pos := start
	for pos < text.len && text[pos] >= `0` && text[pos] <= `9` {
		pos++
	}
	if pos == start {
		return error('missing POSIX number')
	}
	return text[start..pos].int(), pos
}

fn parse_posix_number_text(text string) !int {
	value, pos := parse_posix_number(text, 0)!
	if pos != text.len {
		return error('missing POSIX number')
	}
	return value
}

fn (rule PosixZoneRule) zone_at(unix_time i64) Zone {
	if !rule.has_dst {
		return Zone{
			name:   rule.std_name
			offset: rule.std_offset
		}
	}
	// A rule at local New Year can fall in the adjacent UTC year. Find the
	// latest applicable transition around the candidate standard-time year.
	local_year := unix(unix_time + i64(rule.std_offset)).year
	mut has_transition := false
	mut latest_transition := i64(0)
	mut is_dst := false
	for year in local_year - 2 .. local_year + 2 {
		start := rule.transition_utc(year, rule.start, rule.std_offset)
		if start <= unix_time && (!has_transition || start >= latest_transition) {
			has_transition = true
			latest_transition = start
			is_dst = true
		}
		end := rule.transition_utc(year, rule.end, rule.dst_offset)
		if end <= unix_time && (!has_transition || end >= latest_transition) {
			has_transition = true
			latest_transition = end
			is_dst = false
		}
	}
	if is_dst {
		return Zone{
			name:   rule.dst_name
			offset: rule.dst_offset
			is_dst: true
		}
	}
	return Zone{
		name:   rule.std_name
		offset: rule.std_offset
	}
}

fn (rule PosixZoneRule) transition_utc(year int, date_rule PosixRule, offset_before int) i64 {
	transition_year, month, day := posix_rule_date(year, date_rule)
	local := time_fields_to_unix(Time{
		year:  transition_year
		month: month
		day:   day
	})
	basis_offset := match date_rule.basis {
		.wall { offset_before }
		.standard { rule.std_offset }
		.utc { 0 }
	}
	return local + i64(date_rule.seconds) - i64(basis_offset)
}

fn posix_month_week_day(year int, rule PosixRule) int {
	first_weekday := day_of_week(year, rule.month, 1) % 7
	mut day := 1 + ((rule.weekday - first_weekday + 7) % 7) + (rule.week - 1) * 7
	days := days_in_month(rule.month, year) or { 31 }
	if rule.week == 5 {
		for day + 7 <= days {
			day += 7
		}
		if day > days {
			day -= 7
		}
	}
	return day
}

fn tzif_abbreviation(data []u8, start int) string {
	if start < 0 || start >= data.len {
		return ''
	}
	mut end := start
	for end < data.len && data[end] != 0 {
		end++
	}
	return data[start..end].bytestr()
}

fn read_be_i32(data []u8, offset int) int {
	mut value := u32(0)
	for i in 0 .. 4 {
		value = (value << 8) | u32(data[offset + i])
	}
	if value & 0x8000_0000 != 0 {
		return -int((~value) + 1)
	}
	return int(value)
}

fn read_be_i64(data []u8, offset int) i64 {
	mut value := u64(0)
	for i in 0 .. 8 {
		value = (value << 8) | u64(data[offset + i])
	}
	if value & 0x8000_0000_0000_0000 != 0 {
		return -i64((~value) + 1)
	}
	return i64(value)
}
