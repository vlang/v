// Shared device code. All indices are 32-bit and relative to the batch.
struct State {
    uint error, pos, size, count, file_count, capacity, object_bytes, entry;
};
enum FunctionAttribute { NoReturn = 1, RequiresUnsafe = 2, EmbedsError = 4, PackedArgs = 8, PointerVarargs = 16, EmbedsRecord = 32, NoInit = 64, Disabled = 128 };
// Struct declarations reuse function-only bits. NeedsConstructor prevents
// zero-filling an array of records that require initialization.
enum { NeedsConstructor = NoReturn, UnionStorage = PointerVarargs, HasReference = PackedArgs, HasPinnedField = RequiresUnsafe };
enum Declaration { Plain, ConstantDecl, StartupDecl, Method, StaticMethod, IntegerAlias, ByteArrayAlias, EnumDecl, SumDecl, InterfaceDecl, InterfaceMethod, Signature, Variadic, LinkInput, ModuleInit, PollRevents, CachePublish, SignalBinding, AtomicBinding, RwlockPreference, StructDecl };
struct Function {
    uint name, file, body, end;
    uint mut_args;
    ushort external;
    uchar argc, second, specialization, modifiers, attributes, kind;
    uint base, limit, words, offset, error, pos, reloc_count, reloc_start;
    uint result;
};
static_assert(sizeof(Token) == 12 && sizeof(Function) <= 64 && sizeof(State) == 32,
              "device buffer layout changed");
// Share one byte between visibility and the optional '?' or '!' token
// to keep the device declaration record within its 64-byte allocation.
enum { Exported = 128 };
GPU bool is_exported(Function f) { return f.modifiers & Exported; }
GPU uint error_kind(Function f) { return f.kind == StructDecl ? 0 : f.modifiers & 127; }
// Structs have no result modifier. Keep the high bits of the field count
// there so the declaration still fits in the same 64-byte buffer slot.
GPU uint record_fields(Function f) { return f.argc | (uint(f.modifiers & 127) << 8); }

struct Input {
    GLOBAL uchar *src;
    GLOBAL uint *files;
    GLOBAL State *state;
    GLOBAL Token *tokens;
    GLOBAL Function *functions;
    GLOBAL uint *code;
    GLOBAL uint *object;
};

// Keep the comparison loop out of the many keyword sites in the Metal kernels.
GPU_NOINLINE bool word(Input b, uint i, LITERAL const char *s) {
    Token t = b.tokens[i];
    if (t.kind == InstanceRange) return false; // instruction bounds, not source bytes
    for (uint p = t.start; p < t.end; p++, s++)
        if (!*s || *s != b.src[p]) return false;
    return !*s;
}

// Target predicates describe the generated program, independently of the
// compute API. No optional build defines are set by the standalone driver.
GPU_NOINLINE uint select_branch(Input b, LOCAL uint &i, LOCAL uint &close, LOCAL uint &resume,
                                uint caller = ~0u) {
    GLOBAL Token *t = b.tokens;
    uint cursor = i, first = 0;
    for (;;) {
        bool take = true, alternate = t[cursor].kind != '$';
        if (!alternate) {
            if (!word(b, cursor+1, "if")) return 7;
            cursor += 2;
            bool any = false;
            uint groups[32], depth = 0;
            for (;;) {
                bool negate = t[cursor].kind == '!';
                if (negate) cursor++;
                if (t[cursor].kind == '(') {
                    if (depth == 32) return 11;
                    // Save the outer disjunction, conjunction and group negation.
                    groups[depth++] = (uint(any) << 2) | (uint(take) << 1) | uint(negate);
                    any = false;
                    take = true;
                    cursor++;
                    continue;
                }
                if (t[cursor].kind != Name) return 7;
                uint key = cursor++;
                bool enabled = false;
                if (t[cursor].kind == '?') cursor++;
                else if (caller != ~0u && (t[cursor].kind == '!' || word(b, cursor, "is") ||
                         word(b, cursor, "in"))) {
                    Function f = b.functions[caller];
                    TypeTest test = type_test(b.src, t, key, f.name+2, f.specialization ? f.reloc_start : 0);
                    if (!test.next) return 9;
                    cursor = test.next;
                    enabled = test.enabled;
                } else {
                    uint flag = target_predicate(b.src, t[key]);
                    if (flag == 2) return 9;
                    enabled = flag == 1;
                }
                take = take && (enabled != negate);
                while (depth && t[cursor].kind == ')') {
                    uint outer = groups[--depth];
                    take = (outer & 2) && ((any || take) != bool(outer & 1));
                    any = outer & 4;
                    cursor++;
                }
                if (t[cursor].kind == Or) { any = any || take; take = true; }
                else if (t[cursor].kind != And) break;
                cursor++;
            }
            if (depth) return 7;
            take = take || any;
        }
        if (t[cursor].kind != '{') return 7;
        uint start = ++cursor, depth = 1;
        while (depth) {
            uint k = t[cursor++].kind;
            if (!k) return 6;
            if (k == '{') depth++;
            if (k == '}') depth--;
        }
        if (take && !first) { first = start; close = cursor-1; }
        if (alternate || t[cursor].kind != '$' || !word(b, cursor+1, "else")) break;
        cursor += 2;
    }
    resume = cursor;
    i = first ? first : resume;
    return 0;
}

GPU bool has_globals(Input b, uint i) {
    return b.tokens[i].kind == '@' && b.tokens[i+1].kind == '[' && word(b, i+2, "has_globals") &&
           b.tokens[i+3].kind == ']' && word(b, i+4, "module");
}

// Select file-scope declarations before building the type and import indexes.
// Compact only this file's tokens, preserving byte positions for diagnostics.
// Function bodies keep their original tokens for statement/expression parsing.
GPU void lex(Input b, uint begin, uint end) {
    if (!tokenize(b.src, b.tokens, begin, end)) return;
    if (has_globals(b, begin)) begin += 4;
    if (!word(b, begin, "module")) return;
    GLOBAL Token *t = b.tokens;
    uint close[32], resume[32];
    uint i = begin, out = begin, braces = 0, depth = 0;
    while (t[i].kind) {
        if (depth && i == close[depth-1]) {
            i = resume[--depth];
            continue;
        }
        if (!braces && t[i].kind == '$' && word(b, i+1, "if") &&
            out > begin && t[out-1].kind != '=' && !word(b, out-1, "else")) {
            uint last = 0, next = 0;
            if (depth == 32 || select_branch(b, i, last, next)) {
                t[out++] = Token{t[i].start, t[i].end, Bad};
                break;
            }
            if (last) {
                close[depth] = last;
                resume[depth++] = next;
            }
            continue;
        }
        if (t[i].kind == '{') braces++;
        if (t[i].kind == '}' && braces) braces--;
        if (out != i) t[out] = t[i];
        out++;
        i++;
    }
    for (uint j = 0; j < 4; j++) t[out+j] = Token{end, end, Eof};
}

GPU bool same_name(Input b, Token a, uint j) {
    return same_spelling(b.src, a, b.tokens[j]);
}

GPU bool same(Input b, uint i, uint j) {
    return same_name(b, b.tokens[i], j);
}

GPU void fail(Input b, uint i, uint error) {
    b.state->error = error;
    b.state->pos = b.tokens[i].start;
}

// After the file offsets and sentinel, each file has a module ID. Zero
// denotes main. Other IDs are the first token of the import that requested
// the module. Appending files preserves token indices across dispatches.
// The high bit marks a .c.v input in both source readers.
GPU uint file_tag(Input b, uint file) {
    return b.files[b.state->file_count + 1 + file];
}

GPU uint file_module(Input b, uint file) {
    uint tag = file_tag(b, file);
    return tag & builtin_scope ? builtin_scope : tag & 0x7fffffffu;
}

GPU uint imported_module(Input b, uint first, uint last) {
    return module_for_path(b.src, b.tokens, b.files, b.state->file_count, first, last);
}

GPU uint qualifier_module(Input b, uint file, Token qualifier) {
    ImportMatch found = find_import(b.src, b.tokens, b.files[file], qualifier, false);
    return found.first ? imported_module(b, found.first, found.last) : 0;
}

GPU uint qualifier_module(Input b, uint file, uint qualifier) {
    return qualifier_module(b, file, b.tokens[qualifier]);
}

// Values use one general-purpose register. C strings are distinct from
// V strings so a V argument cannot accidentally cross the C boundary.
// Array depth occupies the high byte. Struct identity is the declaration
// index, so equal spellings in different modules remain distinct.
enum { BuiltinSymbols = 14 };
GPU LITERAL const char *runtime_symbol(uint j) {
    switch (j) {
        case 7: return "pthread_create";
        case 8: return "pthread_join";
        case 9: return "pthread_detach";
        case 10: return "dispatch_semaphore_create";
        case 11: return "dispatch_semaphore_wait";
        case 12: return "dispatch_semaphore_signal";
        default: return "pthread_mutex_init";
    }
}
enum ValueType {
    Void, Int, Bool, Str, CStr, Wide, U8, I8, I16, I32, U16, U32, U64, Nil, ErrorValue, OptionalError, NoneValue, TypeParam, RefParam, RawArray, SignalError, Timespec, OpaqueSlot, OptionalInt, OptionalWide, OptionalString, F32, F64, CTimespec, CTm, CTimeval, CTimebase, CMutex, AtomicUintptr,
    SumBase = sum_value_base, OptionalRecord = 1 << 17, SumRef = sum_ref_base, CallbackBase = 1 << 18, HandlerBase = 1 << 19,
    OptionalEnum = HandlerBase + SumBase,
    EnumBase = 1 << 20, InterfaceBase = 0x110000, ThreadBase = 0x120000, ChannelBase = 0x190000, MapBase = 1 << 21, NestedMapFlag = 1 << 16, MapArrayFlag = 1 << 17,
    MapRecordFlag = map_record_flag, MapEnumFlag = map_enum_flag, MapKeyUnit = map_key_unit,
    SumRefMap = MapBase + 4 * MapKeyUnit, RecordRefMap = SumRefMap + 4 * SumBase,
    AliasMap = RecordRefMap + 4 * SumBase, AliasKeyMap = AliasMap + 4 * SumBase,
    AliasBase = AliasKeyMap + alias_key_slots,
    Record = AliasBase + (U64 + 1) * SumBase, Reference = record_ref_base, ArrayUnit = array_unit,
    StaticScope = 2 * ArrayUnit, NestedChannelBase = ChannelBase + 256,
    ByteArrayBase = ArrayUnit + (1 << 19), FixedBase = fixed_base,
    FixedUnit = fixed_unit,
    Opaque = 1 << 30, IntPointer, I32Pointer, I64Pointer, U32Pointer, U8Pointer, U64Pointer, U16Pointer, U16PointerPointer, OpaquePointer, StringPointer, CStrPointer, TimespecPointer, CTmPointer, CTimevalPointer, CTimebasePointer, NamedPointer = map_ref_limit
};

GPU bool interface_type(uint type) { return type >= InterfaceBase && type < ThreadBase; }
GPU bool sum_value(uint type) { return type >= SumBase && type < OptionalRecord; }
GPU bool sum_ref(uint type) { return type >= SumRef && type < CallbackBase; }
GPU bool sum_type(uint type) { return sum_value(type) || sum_ref(type); }
GPU uint sum_id(uint type) { return type & 65535; }

GPU bool array_type(uint type) { return type >= ArrayUnit && type < Opaque; }
// A named byte array keeps its declaration id for method lookup while
// using ordinary array slots for elements, length and iteration.
GPU bool named_bytes(uint type) { return type >= ByteArrayBase && type < ByteArrayBase + 65536; }
// Optional sums are scalar only. Adding ArrayUnit would overlap fixed arrays.
static_assert(optional_sum_base == OptionalEnum + SumBase &&
              optional_sum_base + SumBase <= EnumBase, "optional sum range");
// Fixed arrays fit between the optional enum and enum array ranges.
static_assert(FixedBase >= ArrayUnit + OptionalEnum + SumBase &&
              FixedBase + 11 * FixedUnit <= ArrayUnit + EnumBase, "array type overlap");

GPU uint fixed_tag(uint type) {
    switch (type) {
        case U8: return 1 * FixedUnit;
        case U64: return 2 * FixedUnit;
        case I32: return 3 * FixedUnit;
        case ThreadBase: return 4 * FixedUnit;
        case OpaqueSlot: return 5 * FixedUnit;
        case Str: return 6 * FixedUnit;
        case U16: return 7 * FixedUnit;
        case U32: return 8 * FixedUnit;
        case Bool: return 9 * FixedUnit;
        case I8: return 10 * FixedUnit;
        default: return 0;
    }
}

static_assert(I32 == alias_i32 && U64 == alias_last && alias_array_base + (U64+1)*ArrayUnit <= Opaque,
              "fixed alias array layout");
GPU uint element_type(uint type) {
    if (sum_array(type)) return SumBase + array_sum_id(type);
    if (record_array(type)) return Record + array_record_id(type);
    if (alias_array(type)) return AliasBase + array_alias_id(type);
    if (matrix_type(type)) return matrix_row(type);
    if (type == ArrayUnit + OpaqueSlot) return Opaque;
    if (fixed_length(type)) {
        switch (row_tag(type)) {
            case 1: return U8;
            case 2: return U64;
            case 3: return I32;
            case 4: return ThreadBase;
            case 5: return Opaque;
            case 6: return Str;
            case 7: return U16;
            case 8: return U32;
            case 9: return Bool;
            case 10: return I8;
            default: return Int;
        }
    }
    return named_bytes(type) ? U8 : type - ArrayUnit;
}
GPU bool optional_enum(uint type) { return type >= OptionalEnum && type < OptionalEnum + SumBase; }
GPU bool boxed_optional(uint type) {
    return type == OptionalInt || type == OptionalWide || optional_enum(type);
}
// All optional values use a null pointer for none.
GPU uint optional_payload(uint type) {
    if (optional_sum(type)) return optional_sum_payload(type);
    if (optional_enum(type)) return EnumBase + (type - OptionalEnum);
    if (type == OptionalInt) return Int;
    if (type == OptionalWide) return Wide;
    if (type == OptionalString) return Str;
    if (type == OptionalError) return ErrorValue;
    return type >= OptionalRecord && type < OptionalRecord + 65536 ? Record + (type - OptionalRecord) : Void;
}
GPU bool callback_type(uint type) { return type >= CallbackBase && type < HandlerBase; }
// Native handler results carry their signature but require an explicit cast before use.
GPU bool handler_type(uint type) { return type >= HandlerBase && type < OptionalEnum; }
static_assert(Record + SumBase <= Reference && Reference + SumBase <= ArrayUnit, "record ranges");
static_assert(AliasBase <= map_ref_limit - map_ref_base, "map reference range");
static_assert(alias_pointer_limit - alias_pointer_base == Record - AliasBase, "alias pointer range");
GPU uint slot_value(uint type) {
    if (alias_pointer(type)) return AliasBase + (type-alias_pointer_base);
    return type == OpaquePointer ? Opaque : type == StringPointer ? Str : Void;
}
GPU uint slot_layout(Input b, uint type) {
    if (!alias_pointer(type)) return 8;
    uint name = b.functions[type & 65535].name;
    return scalar_layout(b.src, b.tokens[name+2]);
}
GPU bool record_value(uint type) { return type >= Record && type < Reference; }
GPU bool record_ref(uint type) { return type >= Reference && type < ArrayUnit; }
GPU bool pointer_type(uint type) {
    return type == CStr || callback_type(type) || handler_type(type) || type == SignalError ||
           record_ref(type) || sum_ref(type) || type >= Opaque;
}
GPU uint record_id(uint type) { return type - (record_ref(type) ? Reference : Record); }
GPU bool enum_type(uint type) { return type >= EnumBase && type < EnumBase + 65536; }
// An alias retains its receiver id in the low 16 bits. Arithmetic can
// recover the scalar width without reading the declaration table.
GPU bool integer_alias(uint type) { return type >= AliasBase && type < Record; }
GPU uint underlying_integer(uint type) { return integer_alias(type) ? (type - AliasBase) >> 16 : type; }
GPU bool float_type(uint type) { return type == F32 || type == F64; }
GPU bool unsigned_type(uint type) {
    type = underlying_integer(type);
    return type == U8 || type == U16 || type == U32 || type == U64;
}
GPU bool signed_type(uint type) {
    type = underlying_integer(type);
    return type == Int || type == I32 || type == Wide || type == I8 || type == I16;
}
GPU bool is_wide(uint type) {
    type = underlying_integer(type);
    return type == Int || type == Wide || type == U64 || type == F64;
}

// Keep the low 16 bits for a declaration id or scalar tag. Both handles
// occupy one slot and can themselves be stored in ordinary V arrays.
GPU bool thread_type(uint t) { return t >= ThreadBase && t < ChannelBase; }
GPU bool channel_type(uint t) { return t >= ChannelBase && t < MapBase; }
GPU uint handle_type(uint base, uint payload) {
    if (!payload) return base == ThreadBase ? base : Void;
    bool array = array_type(payload);
    if (array) payload -= ArrayUnit;
    payload = underlying_integer(payload);
    uint kind = 0;
    if (payload >= Record && payload < Record + 65536) kind = 1;
    else if (record_ref(payload)) kind = 2;
    else if (enum_type(payload) && !array) kind = 3;
    else if (!signed_type(payload) && !unsigned_type(payload) && payload != Str && payload != Bool)
        return Void;
    return base + (array ? 0x40000 : 0) + (kind << 16) + (payload & 65535);
}

GPU uint handle_payload(uint t) {
    if (t >= NestedChannelBase && t < NestedChannelBase + 256)
        return ChannelBase + (t - NestedChannelBase);
    uint value = t - (thread_type(t) ? ThreadBase : ChannelBase);
    uint kind = (value >> 16) & 3;
    uint base = kind == 1 ? Record : kind == 2 ? Reference : kind == 3 ? EnumBase : 0;
    return (value & 0x40000 ? ArrayUnit : 0) + base + (value & 65535);
}

// Four key kinds share a value layout. The low 16 bits hold the scalar
// type or declaration id. The next four bits describe the value shape.
GPU uint map_key(Input b, uint type) {
    if (type >= AliasKeyMap) return b.functions[type & 65535].result;
    // Reference maps have no array or nested-map flags. Each group
    // uses just two key bits above the declaration id.
    uint key = type >= SumRefMap ? ((type - SumRefMap) >> 16) & 3 : (type - MapBase) / MapKeyUnit;
    return key == 0 ? Str : key == 1 ? Int : key == 2 ? U32 : U64;
}

GPU bool map_type(uint type) { return type >= MapBase && type < AliasBase; }
GPU uint map_value(Input b, uint type) {
    if (!map_type(type)) return Void;
    if (type >= AliasKeyMap) return alias_key_value(type - AliasKeyMap);
    if (type >= AliasMap) return b.functions[type & 65535].result;
    if (type >= RecordRefMap) return Reference + (type - RecordRefMap) % SumBase;
    if (type >= SumRefMap) return SumRef + sum_id(type);
    uint value = (type - MapBase) % MapKeyUnit;
    if (value & NestedMapFlag) return MapBase + inner_map_offset(value & ~NestedMapFlag);
    if (channel_slot(value)) return ChannelBase + value - channel_slot_base;
    uint flags = value & (MapRecordFlag | MapEnumFlag);
    uint base = flags == MapRecordFlag ? Record : flags == MapEnumFlag ? EnumBase : flags ? SumBase : 0;
    return (value & MapArrayFlag ? ArrayUnit : 0) + base + (value & 65535);
}

// Reuse the unfilled object buffer for an open-addressed name index.
// All body workers finish their lookups before layout overwrites it.
GPU uint table_size(Input b) {
    return min(b.state->capacity * 2, b.state->object_bytes / 4);
}

GPU uint function_slot(Input b, Token t, uint mod, bool external, LITERAL const char *method = nullptr) {
    uint hash = external ? ~0u : mod;
    if (!method && t.start == t.end) hash ^= t.start;
    if (method) {
        for (uint p = 0; method[p]; p++) hash = (hash ^ method[p]) * 16777619u;
    } else {
        for (uint p = t.start; p < t.end; p++) hash = (hash ^ b.src[p]) * 16777619u;
    }
    uint n = table_size(b), slot = hash % n;
    for (uint probes = 0; probes < n; probes++) {
        uint entry = b.object[slot];
        if (!entry) return slot;
        Function f = b.functions[entry-1];
        bool matches = external == bool(f.external);
        if (!external && matches) {
            if (mod >= ArrayUnit && mod != builtin_scope) {
                bool is_static = mod >= StaticScope;
                Function owner = b.functions[mod - (is_static ? StaticScope : ArrayUnit)];
                matches = f.kind == (is_static ? StaticMethod : Method) &&
                          file_module(b, owner.file) == file_module(b, f.file) &&
                          same(b, f.name-2, owner.name);
            } else matches = f.kind != Method && f.kind != StaticMethod && file_module(b, f.file) == mod;
        }
        if (matches && (method ? word(b, f.name, method) : same_name(b, t, f.name))) return slot;
        if (++slot == n) slot = 0;
    }
    return n;
}

GPU uint function_slot(Input b, uint name, uint mod, bool external) {
    return function_slot(b, b.tokens[name], mod, external);
}

// A selection resolves to the original declaration. Never publish it in
// the importing module's symbol table or expose it to sibling files.
GPU uint lookup_slot(Input b, uint name, uint file, uint mod, bool qualified) {
    uint slot = function_slot(b, name, mod, false);
    if (qualified || mod == builtin_scope || slot == table_size(b) || b.object[slot]) return slot;
    ImportMatch found = find_import(b.src, b.tokens, b.files[file], b.tokens[name], true);
    if (found.first) {
        uint owner = imported_module(b, found.first, found.last);
        if (!owner) return table_size(b);
        slot = function_slot(b, name, owner, false);
        if (slot < table_size(b) && b.object[slot] && !is_exported(b.functions[b.object[slot]-1]))
            return table_size(b);
        return slot;
    }
    if (builtin_source(b.src, b.tokens[name])) return function_slot(b, name, builtin_scope, false);
    return slot;
}

// Check even unused selections once all forward declarations are known.
GPU_NOINLINE void validate_selections(Input b) {
    for (uint file = 0; file < b.state->file_count; file++) {
        uint begin = b.files[file], i = imports_start(b.src, b.tokens, begin);
        while (word(b, i, "import")) {
            ImportSpec spec = read_import(b.src, b.tokens, i+1);
            if (!spec.next) return fail(b, i, 2);
            if (spec.items) {
                uint owner = imported_module(b, i+1, spec.last);
                for (uint j = spec.items; j < spec.next-1; j += 2) {
                    ImportMatch found = find_import(b.src, b.tokens, begin, b.tokens[j], true);
                    uint here = function_slot(b, j, file_module(b, file), false);
                    if (found.item != j || (here < table_size(b) && b.object[here])) return fail(b, j, 4);
                    if (b.tokens[j].kind == TemplateImport) continue;
                    uint slot = function_slot(b, j, owner, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, j, 9);
                    Function f = b.functions[b.object[slot]-1];
                    if (!is_exported(f) || f.kind == ConstantDecl || f.kind == StartupDecl ||
                        f.kind == ModuleInit) return fail(b, j, 9);
                }
            }
            i = spec.next;
        }
    }
}

GPU uint integer_type(Input b, uint i) {
    if (word(b, i, "int") || word(b, i, "isize")) return Int;
    if (word(b, i, "i32")) return I32;
    if (word(b, i, "i64")) return Wide;
    if (word(b, i, "u8")) return U8;
    if (word(b, i, "i8")) return I8;
    if (word(b, i, "i16")) return I16;
    if (word(b, i, "u16")) return U16;
    if (word(b, i, "u32")) return U32;
    if (word(b, i, "u64") || word(b, i, "uint")) return U64;
    return Void;
}

// The Darwin ABI fixes these layouts independently of V's ordinary record slots.
// Keep record and pointer tags in the same order. Other C records stay opaque.
GPU bool native_record(uint type) { return type >= CTimespec && type <= CTimebase; }
GPU bool native_pointer(uint type) { return type >= TimespecPointer && type <= CTimebasePointer; }

GPU uint native_record_type(Input b, uint name) {
    if (word(b, name, "timespec")) return CTimespec;
    if (word(b, name, "tm")) return CTm;
    if (word(b, name, "timeval")) return CTimeval;
    if (word(b, name, "mach_timebase_info_data_t")) return CTimebase;
    return Void;
}

GPU uint native_field_count(uint type) { return type == CTm ? 10 : 2; }

GPU LITERAL const char *native_field_name(uint type, uint j) {
    if (type == CTimespec) return j ? "tv_nsec" : "tv_sec";
    if (type == CTimeval) return j ? "tv_usec" : "tv_sec";
    if (type == CTimebase) return j ? "denom" : "numer";
    switch (j) {
        case 0: return "tm_sec";
        case 1: return "tm_min";
        case 2: return "tm_hour";
        case 3: return "tm_mday";
        case 4: return "tm_mon";
        case 5: return "tm_year";
        case 6: return "tm_wday";
        case 7: return "tm_yday";
        case 8: return "tm_isdst";
        default: return "tm_gmtoff";
    }
}

GPU uint native_field_type(uint type, uint j) {
    if (type == CTimespec) return Int;
    if (type == CTimeval) return j ? I32 : Wide;
    if (type == CTimebase) return U32;
    return j == 9 ? Int : I32;
}

GPU_NOINLINE uint native_field(Input b, uint type, uint name, LOCAL uint &offset) {
    for (uint j = 0; j < native_field_count(type); j++) {
        if (!word(b, name, native_field_name(type, j))) continue;
        // Darwin aligns the long after tm_isdst to eight bytes.
        offset = type == CTimeval || type == CTimespec ? 8*j : j == 9 ? 40 : 4*j;
        return native_field_type(type, j);
    }
    return Void;
}

GPU uint numeric_type(Input b, uint i) {
    // Match the code point representation used for V rune literals.
    if (word(b, i, "rune")) return Int;
    if (word(b, i, "f32")) return F32;
    if (word(b, i, "f64")) return F64;
    return integer_type(b, i);
}

GPU uint fixed_element(Input b, uint i, uint file) {
    if (word(b, i, "bool")) return Bool;
    if (word(b, i, "thread")) return ThreadBase;
    if (word(b, i, "voidptr")) return OpaqueSlot;
    if (word(b, i, "string")) return Str;
    uint type = integer_type(b, i);
    if (type || b.tokens[i].kind != Name) return type;
    uint end = name_end(b.tokens, i);
    bool qualified = end == i+3;
    uint mod = qualified ? qualifier_module(b, file, i) : file_module(b, file);
    if (qualified && !mod) return Void;
    uint slot = lookup_slot(b, end-1, file, mod, qualified);
    if (slot == table_size(b) || !b.object[slot]) return Void;
    Function f = b.functions[b.object[slot]-1];
    if (qualified && (f.kind != SumDecl || !is_exported(f))) return Void;
    return f.kind == IntegerAlias || f.kind == StructDecl || f.kind == SumDecl ? f.result : Void;
}

// Resolve a single earlier decimal constant without recursing through
// arbitrary expressions while declarations are still being indexed.
GPU Token decimal_token(Input b, uint i, uint file) {
    if (b.tokens[i].kind != Name) return b.tokens[i];
    uint slot = function_slot(b, i, file_module(b, file), false);
    if (slot == table_size(b) || !b.object[slot]) return Token{};
    Function f = b.functions[b.object[slot]-1];
    if (f.kind != ConstantDecl || f.end != f.body+1) return Token{};
    return b.tokens[f.body];
}

// Dimensions must be available when signatures are indexed.
GPU uint array_dimension(Input b, uint i, uint file) {
    Token n = b.tokens[i];
    if (n.kind == Name) {
        uint slot = function_slot(b, i, file_module(b, file), false);
        if (slot == table_size(b) || !b.object[slot]) return 0;
        Function size = b.functions[b.object[slot]-1];
        if (size.kind != ConstantDecl) return 0;
        if (size.end == size.body+3 && b.tokens[size.body+1].kind == Append)
            return shifted_dimension(b.src, decimal_token(b, size.body, size.file),
                                     decimal_token(b, size.body+2, size.file));
        if (size.end != size.body+1) return 0;
        n = b.tokens[size.body];
    }
    return dimension_value(b.src, n);
}

GPU_NOINLINE uint plain_type(Input b, LOCAL uint &i, bool external, uint file) {
    uint marker = b.tokens[i].kind;
    if (!external && callback_type(marker)) {
        i = b.functions[marker - CallbackBase].end;
        return marker;
    }
    uint start = i, rank = 0;
    while (!external && b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
        if (++rank > 32) return Void;
        i += 2;
    }
    if (!external && b.tokens[i].kind == '[' && b.tokens[i+2].kind == ']') {
        uint rows = 0, count = array_dimension(b, i+1, file);
        if (!count || rank == 32) { i = start; return Void; }
        i += 3;
        if (!rank && b.tokens[i].kind == '[' && b.tokens[i+2].kind == ']') {
            rows = count;
            count = array_dimension(b, i+1, file);
            if (!count || count > matrix_dim || rows > matrix_dim) { i = start; return Void; }
            i += 3;
        }
        uint elem = fixed_element(b, i, file);
        if (sum_value(elem)) {
            uint type = array_of_sums(count, sum_id(elem));
            if (!type || rows || rank) { i = start; return Void; }
            i = name_end(b.tokens, i);
            return type;
        }
        if (elem >= Record && elem < Reference) {
            uint type = array_of_records(count, elem - Record);
            if (!type || rows || rank) { i = start; return Void; }
            i++;
            return type;
        }
        if (integer_alias(elem)) {
            uint type = array_of_alias(count, elem - AliasBase);
            if (!type || rows || rank) { i = start; return Void; }
            i++;
            return type;
        }
        if (elem != Int && !fixed_tag(elem)) { i = start; return Void; }
        i++;
        uint row = fixed_row(count, fixed_tag(elem), rank);
        if (!row) { i = start; return Void; }
        return rows ? matrix_of(rows, row) : row;
    }
    uint key = external ? 4 : map_prefix_key(b.src, b.tokens, i);
    if (!external && key == 4) {
        uint end = alias_key_end(b.src, b.tokens, i);
        if (end) {
            bool qualified = end == i+5;
            uint mod = qualified ? qualifier_module(b, file, i+2) : file_module(b, file);
            if (qualified && !mod) { i = start; return Void; }
            uint slot = lookup_slot(b, end-1, file, mod, qualified);
            if (slot == table_size(b) || !b.object[slot]) { i = start; return Void; }
            uint id = b.object[slot]-1;
            Function decl = b.functions[id];
            if (decl.kind != IntegerAlias || (qualified && !is_exported(decl))) { i = start; return Void; }
            i = end+1;
            bool list = b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']';
            if (list) i += 2;
            uint value = word(b, i, "string") ? Str : word(b, i, "bool") ? Bool : integer_type(b, i);
            if (!value) { i = start; return Void; }
            i++;
            return rank * ArrayUnit + AliasKeyMap + alias_key_offset(id, value, list);
        }
    }
    bool map = key < 4;
    uint flags = 0;
    if (map) {
        flags = key * MapKeyUnit;
        i += 4;
        if (word(b, i, "chan")) {
            uint elem = fixed_element(b, i+1, file);
            if (elem != Str && elem != Bool && !signed_type(elem) && !unsigned_type(elem)) {
                i = start;
                return Void;
            }
            i += 2;
            return rank * ArrayUnit + MapBase + flags + channel_slot_base + underlying_integer(elem);
        }
        uint inner = map_prefix_key(b.src, b.tokens, i);
        if (inner < 4) {
            flags |= NestedMapFlag | (inner << inner_key_shift);
            i += 4;
        }
        if (b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
            flags |= MapArrayFlag;
            i += 2;
        }
        if (inner > 0 && inner < 4 && !integer_type(b, i) &&
            !word(b, i, "bool") && !word(b, i, "string")) { i = start; return Void; }
    }
    uint type = external ? integer_type(b, i) : numeric_type(b, i);
    if (type) {
        i++;
        return (map ? MapBase + flags + type : type) + rank * ArrayUnit;
    }
    if (rank == 1 && !map && b.tokens[i].kind == '&' && word(b, i+1, "char")) {
        i += 2;
        return ArrayUnit + CStr;
    }
    bool reference = b.tokens[i].kind == '&';
    bool optional = !external && !rank && !map && b.tokens[i].kind == '?';
    if (optional) {
        i++;
        if (word(b, i, "IError")) { i++; return OptionalError; }
        if (word(b, i, "int")) { i++; return OptionalInt; }
        if (word(b, i, "i64")) { i++; return OptionalWide; }
        if (word(b, i, "string")) { i++; return OptionalString; }
    } else if (map && reference) {
        if (flags % MapKeyUnit) { i = start; return Void; }
        i++;
    } else if (rank && reference) {
        // Dynamic arrays store record references in ordinary pointer-sized slots.
        i++;
    } else if (!map && word(b, i, "voidptr")) type = rank ? OpaqueSlot : Opaque;
    else if (!rank && !map && b.tokens[i].kind == And && word(b, i+1, "char")) {
        i += 2;
        return CStrPointer;
    } else if (!rank && !map && b.tokens[i].kind == And && word(b, i+1, "u16")) {
        i += 2;
        return U16PointerPointer;
    } else if (!external && !rank && !map && b.tokens[i].kind == And) {
        reference = true;
        i++;
    } else if (reference) {
        if (word(b, i+1, "voidptr")) { i += 2; return OpaquePointer; }
        if (!external && word(b, i+1, "string")) { i += 2; return StringPointer; }
        if (word(b, i+1, "int")) { i += 2; return IntPointer; }
        if (word(b, i+1, "u32")) { i += 2; return U32Pointer; }
        if (word(b, i+1, "i32")) { i += 2; return I32Pointer; }
        if (word(b, i+1, "i64")) { i += 2; return I64Pointer; }
        if (word(b, i+1, "u8")) { i += 2; return U8Pointer; }
        if (word(b, i+1, "u64")) { i += 2; return U64Pointer; }
        if (word(b, i+1, "u16")) { i += 2; return U16Pointer; }
        if (word(b, i+1, "char")) { i += 2; return CStr; }
        // Only the V declaration names the pointee. Never inspect its C layout.
        if (word(b, i+1, "C") && b.tokens[i+2].kind == '.' && b.tokens[i+3].kind == Name) {
            i += 4;
            uint record = native_record_type(b, i-1);
            if (record) return TimespecPointer + (record - CTimespec);
            return NamedPointer + (i-1);
        }
        if (external || b.tokens[i+1].kind != Name) return Void;
        i++;
    } else if (word(b, i, "C") && b.tokens[i+1].kind == '.' && word(b, i+2, "time_t")) {
        i += 3;
        return rank * ArrayUnit + (map ? MapBase + flags : 0) + Wide;
    } else if (!external && !map && !rank && word(b, i, "C") && b.tokens[i+1].kind == '.') {
        uint record = native_record_type(b, i+2);
        if (record) i += 3;
        return record;
    } else if (external) {
        if (word(b, i, "bool")) { i++; return Bool; }
        if (!word(b, i, "C") || b.tokens[i+1].kind != '.') return Void;
        // Mach port names in the Darwin runtime declarations are 32-bit values.
        if (word(b, i+2, "host_t") || word(b, i+2, "task_t")) { i += 3; return U32; }
        if (!word(b, i+2, "ptrdiff_t")) return Void;
        i += 3;
        return Wide;
    } else if (word(b, i, "IError")) type = ErrorValue;
    else if (word(b, i, "bool")) type = Bool;
    else if (word(b, i, "string")) type = Str;
    if (!type && b.tokens[i].kind == Name) {
        uint mod = file_module(b, file);
        bool qualified = b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name;
        if (qualified) {
            mod = qualifier_module(b, file, i);
            if (!mod) { i = start; return Void; }
            i += 2;
        }
        uint slot = lookup_slot(b, i, file, mod, qualified);
        if (slot < table_size(b) && b.object[slot]) {
            uint index = b.object[slot]-1;
            if (index >= b.state->count) { i = start; return Void; }
            Function f = b.functions[index];
            if (f.kind == InterfaceDecl && !reference && (!qualified || is_exported(f)))
                type = f.result;
            else if (f.kind == SumDecl && (!qualified || is_exported(f)))
                type = (reference ? SumRef : SumBase) + index;
            else if (f.kind == Signature && (!qualified || is_exported(f)) && !reference)
                type = CallbackBase + index;
            else if ((f.kind == StructDecl || f.kind == IntegerAlias || f.kind == ByteArrayAlias || f.kind == EnumDecl) &&
                (!qualified || is_exported(f))) {
                if (reference && f.kind == IntegerAlias && !rank && !map)
                    type = alias_pointer_base + (f.result-AliasBase);
                else if (reference) type = f.kind == StructDecl ? Reference + index : Void;
                else type = f.result;
            }
        }
    }
    if (reference && b.tokens[start].kind == And) {
        if (!record_ref(type)) { i = start; return Void; }
        type = record_link_base + record_id(type);
    }
    if (optional) {
        if (sum_value(type)) type = optional_sum_base + sum_id(type);
        else if (enum_type(type)) type = OptionalEnum + (type - EnumBase);
        else if (type >= Record && type < Reference) type = OptionalRecord + (type - Record);
        else { i = start; return Void; }
    }
    if (map) {
        if (integer_alias(type) && flags % MapKeyUnit) type = underlying_integer(type);
        if (sum_ref(type) || record_ref(type) || integer_alias(type)) {
            i++;
            uint group = integer_alias(type) ? AliasMap + (type & 65535) :
                         sum_ref(type) ? SumRefMap + sum_id(type) : RecordRefMap + record_id(type);
            return group + (flags / MapKeyUnit) * SumBase + rank * ArrayUnit;
        }
        if (type >= Record && type < Reference) type = MapRecordFlag + (type - Record);
        else if (sum_value(type)) type = MapRecordFlag + MapEnumFlag + sum_id(type);
        else if (enum_type(type)) type = MapEnumFlag + (type - EnumBase);
        else if (type != Bool && type != Str && !signed_type(type) && !unsigned_type(type)) type = Void;
        if (type) type += MapBase + flags;
    }
    if (!type) { i = start; return Void; }
    i++;
    return type + rank * ArrayUnit;
}

GPU_NOINLINE uint read_type(Input b, LOCAL uint &i, bool external, uint file) {
    uint start = i, j = i;
    if (!external && b.tokens[i].kind == '&' && word(b, i+1, "map")) {
        j++;
        uint value = plain_type(b, j, false, file);
        if (!map_type(value)) return Void;
        i = j;
        return map_ref_base + value;
    }
    if (!external && b.tokens[j].kind == '[' && b.tokens[j+1].kind == ']') j += 2;
    if (!external && (word(b, j, "chan") || word(b, j, "thread"))) {
        bool channel = word(b, j, "chan");
        i = j+1;
        // A reply channel is itself a single pointer in the outer queue.
        bool nested = channel && word(b, i, "chan");
        if (nested) i++;
        uint payload = plain_type(b, i, false, file);
        uint type = handle_type(channel ? ChannelBase : ThreadBase, payload);
        if (nested) type = type > ChannelBase && type < ChannelBase + 256 ?
                           NestedChannelBase + (type - ChannelBase) : Void;
        if (!type) { i = start; return Void; }
        return type + (j == start ? 0 : ArrayUnit);
    }
    return plain_type(b, i, external, file);
}

// Callback signatures share the declaration table with regular functions.
// Index the signature once and tag its fn token for later field/argument reads.
GPU_NOINLINE uint declared_type(Input b, LOCAL uint &i, uint file, uint reserved = 0) {
    GLOBAL Token *t = b.tokens;
    if (!word(b, i, "fn") || t[i+1].kind != '(') return read_type(b, i, false, file);
    Function sig = {};
    sig.body = i;
    sig.name = reserved ? i-2 : i;
    if (reserved) sig.modifiers = b.functions[reserved-1].modifiers & Exported;
    sig.file = file;
    sig.kind = Signature;
    i += 2;
    while (t[i].kind != ')') {
        if (sig.argc == 32) return Void;
        // Both fn (path string) and fn (string) describe the same input.
        if (!read_type(b, i, false, file)) {
            if (t[i].kind != Name || word(b, i, "mut")) return Void;
            i++;
            if (!read_type(b, i, false, file)) return Void;
        }
        sig.argc++;
        if (t[i].kind == ')') break;
        if (t[i].kind != ',') return Void;
        i++;
    }
    i++;
    if (t[i].kind == '!' || t[i].kind == '?') sig.modifiers |= t[i++].kind;
    sig.result = read_type(b, i, false, file);
    sig.end = i;
    if (!reserved && b.state->count == b.state->capacity) return Void;
    uint index = reserved ? reserved-1 : b.state->count++;
    b.functions[index] = sig;
    t[sig.body].kind = CallbackBase + index;
    return CallbackBase + index;
}

GPU bool nil_literal(Input b, uint i) {
    return word(b, i, "unsafe") && b.tokens[i+1].kind == '{' &&
           word(b, i+2, "nil") && b.tokens[i+3].kind == '}';
}

// Field defaults may call a zero-argument factory in this or an imported module.
GPU uint factory_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    uint after = name_end(t, i);
    return after && t[after].kind == '(' && t[after+1].kind == ')' ? after+2 : 0;
}

GPU bool required_field(Input b, uint i) {
    return b.tokens[i].kind == '@' && b.tokens[i+1].kind == '[' &&
           word(b, i+2, "required") && b.tokens[i+3].kind == ']';
}

// Field attributes do not change storage or defaults.
GPU uint after_field(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (required_field(b, i)) return i+4;
    if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "json") &&
        t[i+3].kind == ':' && t[i+4].kind == StringLit && t[i+5].kind == ']') return i+6;
    return i;
}

// The indexer, field lookup and constructor must advance over the same tokens.
GPU uint field_default(Input b, uint i, uint type) {
    if (b.tokens[i].kind != '=') return i;
    i++;
    uint factory = factory_end(b, i);
    if (factory) return factory;
    if (record_ref(type) && b.tokens[i].kind == '&' && b.tokens[i+1].kind == Name) {
        i += 2;
        if (b.tokens[i].kind == '.' && b.tokens[i+1].kind == Name) i += 2;
        return b.tokens[i].kind == '{' && b.tokens[i+1].kind == '}' ? i+2 : 0;
    }
    if ((record_ref(type) || type >= Opaque) && word(b, i, "nil")) return i+1; // .c.v checked during indexing
    if (pointer_type(type) && nil_literal(b, i)) return i+4;
    if (sum_type(type)) return name_end(b.tokens, i);
    if (record_ref(type) && b.tokens[i].kind == Name) return i+1;
    if (enum_type(type) && b.tokens[i].kind == '.' && b.tokens[i+1].kind == Name) return i+2;
    if ((optional_payload(type) || type == ErrorValue) && word(b, i, "none")) return i+1;
    if (callback_type(type) && b.tokens[i].kind == Name)
        return b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name ? i+3 : i+1;
    if (float_type(type)) {
        if (b.tokens[i].kind == '-') i++;
        return b.tokens[i].kind == FloatLit ? i+1 : 0;
    }
    if (type == Str && b.tokens[i].kind == StringLit) return i+1;
    if (type == Int && b.tokens[i].kind == RuneLit) return i+1;
    if (type == Bool && (word(b, i, "true") || word(b, i, "false"))) return i+1;
    if (signed_type(type) || unsigned_type(type)) {
        if (b.tokens[i].kind == Name) return name_end(b.tokens, i);
        if (!unsigned_type(type) && b.tokens[i].kind == '-') i++;
        if (b.tokens[i].kind == Number) {
            // Literal products such as the default compiler thread stack size.
            while (type == Int && b.tokens[i+1].kind == '*' && b.tokens[i+2].kind == Number) i += 2;
            return i+1;
        }
    }
    return 0;
}

// A generic's parameter name follows the opening bracket. Its template
// keeps TypeParam in the signature until an explicit call supplies a type.
GPU uint signature_type(Input b, LOCAL uint &i, Function f) {
    if (f.kind == SignalBinding && word(b, i, "SignalHandler"))
        return read_type(b, i, false, f.file);
    if (!f.external && word(b, i, "array")) {
        // Match the parser's internal_collection_types_allowed module list.
        uint mod = file_module(b, f.file);
        if (!mod || import_path_end(b.tokens, mod) != mod ||
            !(word(b, mod, "builtin") || word(b, mod, "os") ||
              word(b, mod, "strconv") || word(b, mod, "sync"))) return Void;
        i++;
        return RawArray;
    }
    if (f.specialization) {
        uint name = f.name+2;
        if (same(b, i, name)) { i++; return f.specialization == OpaqueSlot ? Opaque : f.specialization; }
        if (b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']' && same(b, i+2, name)) {
            i += 3;
            return ArrayUnit + f.specialization;
        }
        if (b.tokens[i].kind == '&' && same(b, i+1, name)) {
            i += 2;
            return RefParam;
        }
    }
    return read_type(b, i, f.external != 0, f.file);
}

GPU_NOINLINE uint param_type(Input b, Function f, uint index) {
    if (f.kind == Variadic && index >= f.argc)
        return f.attributes & PointerVarargs ? Opaque : Int;
    if ((f.attributes & PackedArgs) && index >= f.argc) index = f.argc - 1;
    uint i = (f.kind == Signature ? f.body : f.name) + (f.specialization ? 5 : 2);
    for (uint j = (f.kind == Method || f.kind == InterfaceMethod) ? 1 : 0; j <= index; j++) {
        uint type = Void;
        if (f.kind == Signature || f.kind == InterfaceMethod || f.external) type = read_type(b, i, f.external != 0, f.file);
        if (!type) {
            i += (f.mut_args & (1u << j)) ? 2 : 1;
            if ((f.attributes & PackedArgs) && j+1 == f.argc) i += 3;
            type = signature_type(b, i, f);
        }
        if (j == index) return type;
        i++;
    }
    return Void;
}

// Only lower the exact V declarations of the stdatomic operations.
GPU_NOINLINE bool valid_atomic(Input b, Function f, uint binding) {
    if (f.kind != Plain || f.attributes) return false;
    uint op = binding & 255;
    if (op == atom_relax) return !f.argc && f.result == Void;
    if (op == atom_fence) return f.argc == 1 && f.result == Void && param_type(b, f, 0) == I32;
    if (!f.argc || param_type(b, f, 0) != Opaque) return false;
    uint size = binding >> 30;
    uint value = binding & atom_pointer ? Opaque : size == 3 ? U64 : size == 2 ? U32 : size == 1 ? U16 : U8;
    if (op == atom_load) return f.argc == 1 && f.result == value;
    if (op == atom_cas)
        return f.argc == 3 && f.result == Bool && param_type(b, f, 1) == Opaque &&
               param_type(b, f, 2) == (value == Opaque ? Wide : value);
    return f.argc == 2 && f.result == (op == atom_store ? Void : value) && param_type(b, f, 1) == value;
}

// Different files may name the same C symbol with different parameter names.
// Compare named C pointees by spelling because their token offsets differ.
GPU bool same_c_type(Input b, uint a, uint z) {
    return a == z || (a >= NamedPointer && z >= NamedPointer && same(b, a-NamedPointer, z-NamedPointer));
}

GPU_NOINLINE bool same_c_signature(Input b, Function a, Function z) {
    if (a.kind != z.kind || a.attributes != z.attributes || a.argc != z.argc ||
        !same_c_type(b, a.result, z.result)) return false;
    for (uint j = 0; j < a.argc; j++)
        if (!same_c_type(b, param_type(b, a, j), param_type(b, z, j))) return false;
    return true;
}

GPU_NOINLINE bool assignable(Input b, uint expected, uint actual) {
    expected = underlying_integer(expected);
    actual = underlying_integer(actual);
    if (expected == actual || (expected == Int && actual == I32)) return true;
    if (sum_ref(expected) && sum_value(actual)) return sum_id(expected) == sum_id(actual);
    if (optional_payload(expected)) return actual == NoneValue || actual == optional_payload(expected);
    if (record_ref(expected) || sum_ref(expected) || expected == CStr) return actual == Nil;
    if (expected >= Opaque)
        return actual == Nil || same_c_type(b, expected, actual);
    if (!callback_type(expected)) return false;
    if (actual == Nil) return true;
    if (!callback_type(actual)) return false;
    Function left = b.functions[expected - CallbackBase];
    Function right = b.functions[actual - CallbackBase];
    if (left.result != right.result || left.argc != right.argc ||
        error_kind(left) != error_kind(right)) return false;
    for (uint j = 0; j < left.argc; j++)
        if (param_type(b, left, j) != param_type(b, right, j)) return false;
    return true;
}

// Field sections persist until the next visibility or mutability marker.
GPU bool field_section(Input b, LOCAL uint &i, bool writable) {
    uint section = i;
    if (word(b, section, "pub")) section++;
    bool mut = word(b, section, "mut");
    if (mut) section++;
    if (i == section || b.tokens[section].kind != ':') return writable;
    i = section+1;
    return mut;
}

// Atomic and pthread storage can be borrowed but never read as scalar V values.
GPU uint pinned_field(Input b, uint i) {
    if (!word(b, i, "C") || b.tokens[i+1].kind != '.') return Void;
    if (word(b, i+2, "atomic_uintptr_t")) return AtomicUintptr;
    return pthread_field(b.src, b.tokens[i+2]);
}

GPU_NOINLINE uint read_field(Input b, LOCAL uint &i, uint file) {
    uint pinned = pinned_field(b, i);
    if (pinned) { i += 3; return pinned; }
    return read_type(b, i, false, file);
}

// The first slot of an embedding record holds the embedded value. The
// declaration spells the field name and type with a single identifier.
enum { EmbeddedOffset = max_record_fields };
GPU_NOINLINE uint direct_field(Input b, Function f, uint name, LOCAL uint &offset, bool writing) {
    uint i = f.body;
    bool writable = false;
    for (offset = 0; i < f.end; offset++) {
        writable = field_section(b, i, writable);
        uint key = i;
        if (offset || !(f.attributes & EmbedsRecord)) i++;
        uint value = read_field(b, i, f.file);
        i = after_field(b, field_default(b, i, value));
        if (same(b, key, name)) {
            if (f.attributes & UnionStorage) offset = union_member | scalar_layout(b.src, b.tokens[key+1]);
            return writing && !writable ? Void : value;
        }
    }
    return Void;
}

GPU_NOINLINE uint field_type(Input b, uint type, uint name, LOCAL uint &offset, bool writing = false, bool address = false) {
    if (native_record(type)) {
        if (writing && type != CTm && type != CTimespec) return Void;
        return native_field(b, type, name, offset);
    }
    if (type < Record || type >= ArrayUnit) return Void;
    Function f = b.functions[record_id(type)];
    uint value = direct_field(b, f, name, offset, writing);
    if ((value == AtomicUintptr || pthread_bytes(value)) && !address) return Void;
    if (value || writing || !(f.attributes & EmbedsRecord)) return value;
    uint i = f.body;
    uint inner = read_type(b, i, false, f.file);
    value = direct_field(b, b.functions[inner - Record], name, offset, false);
    if (value == AtomicUintptr || pthread_bytes(value)) return Void;
    offset += EmbeddedOffset;
    return value;
}

// A sum is identified by the first separator, before its variants are
// resolved. This lets signatures refer to sums declared in later files.
GPU bool sum_definition(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind == '[' && t[i+1].kind == ']') i += 2;
    if (t[i].kind != Name) return false;
    if (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
    return t[i+1].kind == '|';
}

// Imports append files after their callers. Reserve type identities before
// reading signatures, so file order never determines whether a type exists.
GPU_NOINLINE void declare_types(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    for (uint file = 0; file < st.file_count; file++) {
        uint first = b.files[file], depth = 0;
        for (uint i = first; t[i].kind; i++) {
            if (t[i].kind == '{') depth++;
            else if (t[i].kind == '}' && depth) depth--;
            if (depth || t[i+1].kind != Name) continue;
            bool definition = word(b, i, "type") && t[i+2].kind == '=';
            bool bytes = definition && t[i+3].kind == '[' && t[i+4].kind == ']' && word(b, i+5, "u8");
            bool signature = definition && word(b, i+3, "fn") && t[i+4].kind == '(';
            uint integer = definition ? integer_type(b, i+3) : Void;
            bool sum = definition && sum_definition(b, i+3);
            bool alias = sum || signature || bytes || integer;
            bool enumeration = word(b, i, "enum");
            bool iface = word(b, i, "interface") && t[i+2].kind == '{';
            if (!alias && !enumeration && !iface && !((word(b, i, "struct") || word(b, i, "union")) && t[i+2].kind == '{')) continue;
            if (enumeration && t[i+2].kind != '{' && !word(b, i+2, "as")) continue;
            uint mod = file_module(b, file);
            if (!mod && builtin_source(b.src, t[i+1])) return fail(b, i+1, 23);
            uint slot = function_slot(b, i+1, mod, false);
            if (st.count == st.capacity || slot == table_size(b)) return fail(b, i+1, 11);
            if (b.object[slot]) return fail(b, i+1, 4);
            Function f = {};
            f.kind = sum ? SumDecl : signature ? Signature : bytes ? ByteArrayAlias : alias ? IntegerAlias :
                     iface ? InterfaceDecl : enumeration ? EnumDecl : StructDecl;
            f.name = i+1;
            f.file = file;
            if (i > first && word(b, i-1, "pub")) f.modifiers |= Exported;
            f.result = sum ? SumBase + st.count : bytes ? ByteArrayBase + st.count :
                       integer ? AliasBase + (integer << 16) + st.count : signature ? Void :
                       (iface ? InterfaceBase : enumeration ? EnumBase : Record) + st.count;
            b.functions[st.count++] = f;
            b.object[slot] = st.count;
        }
    }
}

// Interface methods occupy consecutive signature slots. The declaration
// points to the first signature and each signature records its dispatch slot.
GPU_NOINLINE void index_interface(Input b, LOCAL uint &i, uint file, uint mod) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    if (t[i+1].kind != Name || t[i+2].kind != '{') return fail(b, i, 3);
    uint slot = function_slot(b, i+1, mod, false);
    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
    GLOBAL Function &decl = b.functions[b.object[slot]-1];
    decl.body = st.count;
    i += 3;
    while (t[i].kind != '}') {
        if (st.count == st.capacity || decl.argc == 255) return fail(b, i, 11);
        if (t[i].kind != Name || t[i+1].kind != '(') return fail(b, i, 3);
        for (uint j = 0; j < decl.argc; j++)
            if (same(b, i, b.functions[decl.body+j].name)) return fail(b, i, 4);
        Function sig = {};
        sig.kind = InterfaceMethod;
        sig.file = file;
        sig.name = i;
        sig.body = ++decl.argc; // slot zero holds the receiver
        sig.argc = 1;
        sig.modifiers = decl.modifiers;
        i += 2;
        while (t[i].kind != ')') {
            if (sig.argc == 32 || word(b, i, "mut")) return fail(b, i, 3);
            if (!read_type(b, i, false, file)) {
                if (t[i].kind != Name) return fail(b, i, 3);
                i++;
                if (!read_type(b, i, false, file)) return fail(b, i, 3);
            }
            sig.argc++;
            if (t[i].kind == ')') break;
            if (t[i].kind != ',') return fail(b, i, 3);
            i++;
        }
        i++;
        if (t[i].kind == '!' || t[i].kind == '?') sig.modifiers |= t[i++].kind;
        if (t[i].kind != '}' && !(t[i].kind == Name && t[i+1].kind == '(')) {
            sig.result = read_type(b, i, false, file);
            if (!sig.result) return fail(b, i, 3);
        }
        b.functions[st.count++] = sig;
    }
    i++;
}

// Darwin ABI values from VlibcErrno in builtin/macos_bare/syscalls.v.
// Only these explicit target constants are available without C headers.
GPU_NOINLINE uint darwin_constant(Input b, uint i) {
    if (word(b, i, "memory_order_relaxed")) return 0;
    if (word(b, i, "memory_order_acquire")) return 2;
    if (word(b, i, "memory_order_release")) return 3;
    // The Darwin FIONREAD request is also used in vlib/os/fd.c.v.
    if (word(b, i, "CLOCK_REALTIME")) return 0;
    if (word(b, i, "CLOCK_MONOTONIC")) return 6;
    if (word(b, i, "PTHREAD_PROCESS_PRIVATE")) return 2;
    if (word(b, i, "PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP")) return 0;
    if (word(b, i, "ETIMEDOUT")) return 60;
    if (word(b, i, "EINTR")) return 4;
    if (word(b, i, "EINVAL")) return 22;
    if (word(b, i, "SIG_BLOCK")) return 1;
    if (word(b, i, "STDIN_FILENO")) return 0;
    if (word(b, i, "STDOUT_FILENO")) return 1;
    if (word(b, i, "STDERR_FILENO")) return 2;
    if (word(b, i, "FIONREAD")) return 0x4004667f;
    if (word(b, i, "POLLIN")) return 1;
    if (word(b, i, "POLLERR")) return 8;
    if (word(b, i, "POLLHUP")) return 16;
    if (word(b, i, "POLLNVAL")) return 32;
    if (word(b, i, "EPERM")) return 1;
    if (word(b, i, "ENOENT")) return 2;
    if (word(b, i, "EACCES")) return 13;
    if (word(b, i, "EEXIST")) return 17;
    if (word(b, i, "O_RDONLY")) return 0;
    if (word(b, i, "O_RDWR")) return 2;
    if (word(b, i, "O_CREAT")) return 512;
    if (word(b, i, "LOCK_EX")) return 2;
    if (word(b, i, "LOCK_NB")) return 4;
    if (word(b, i, "ENOTDIR")) return 20;
    if (word(b, i, "MS_SYNC")) return 16;
    if (word(b, i, "PROT_READ")) return 1;
    if (word(b, i, "PROT_WRITE")) return 2;
    if (word(b, i, "MAP_SHARED")) return 1;
    if (word(b, i, "MAP_PRIVATE")) return 2;
    if (word(b, i, "MAP_ANON")) return 4096;
    if (word(b, i, "_IOFBF")) return 0;
    if (word(b, i, "_IOLBF")) return 1;
    if (word(b, i, "_IONBF")) return 2;
    return ~0u;
}

// Identify a numeric initializer without consuming the next declaration.
// The body worker uses the ordinary expression parser for precedence.
GPU uint numeric_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    uint depth = 0;
    for (;;) {
        while (t[i].kind == '-' || t[i].kind == '(') {
            if (t[i++].kind == '(') depth++;
        }
        if (t[i].kind == '$') {
            uint fallback = integer_default(b.src, t, i);
            if (!fallback) return 0;
            i = fallback + 2;
        } else if (t[i].kind == Name) {
            i++;
            if (t[i].kind == '.' && t[i+1].kind == Name) i += 2;
            if (t[i].kind == '(') continue;
        } else if (t[i].kind == Number || t[i].kind == FloatLit || t[i].kind == RuneLit) i++;
        else return 0;
        while (depth && t[i].kind == ')') { depth--; i++; }
        uint k = t[i].kind;
        if (k != '+' && k != '-' && k != '*' && k != '/' && k != '%' &&
            k != '&' && k != '|' && k != '^' && k != Append) return depth ? 0 : i;
        i++;
    }
}

// Walk the dependency graph once, without device recursion. Each initializer
// temporarily uses three words of its own unused instruction range to save
// the caller, current token and inferred type while resolving a forward name.
GPU_NOINLINE void resolve_constants(Input b) {
    for (uint root = 0; root < b.state->count; root++) {
        if (b.functions[root].kind != ConstantDecl || b.functions[root].result) continue;
        uint id = root;
        for (;;) {
            GLOBAL Function &f = b.functions[id];
            GLOBAL uint *frame = b.code + f.base;
            uint type = frame[2];
            uint i = frame[1];
            for (; i < f.end; i++) {
                // numeric_end validated the default. Its name is not a dependency.
                if (b.tokens[i].kind == '$') { i += 6; continue; }
                if (b.tokens[i].kind == FloatLit && !float_type(type)) type = F64;
                if (b.tokens[i].kind != Name) continue;
                if (b.tokens[i+1].kind == '(' && numeric_type(b, i)) {
                    type = numeric_type(b, i);
                    continue;
                }
                if (word(b, i, "C") && b.tokens[i+1].kind == '.' && darwin_constant(b, i+2) != ~0u) {
                    i += 2;
                    continue;
                }
                if (word(b, i, "max_i64") || word(b, i, "min_i64")) {
                    type = Wide;
                    continue;
                }
                uint start = i, mod = file_module(b, f.file);
                bool qualified = b.tokens[i+1].kind == '.';
                if (qualified) {
                    mod = qualifier_module(b, f.file, i);
                    if (!mod) return fail(b, i, 9);
                    i += 2;
                }
                uint slot = lookup_slot(b, i, f.file, mod, qualified);
                if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 9);
                uint target = b.object[slot]-1;
                Function dep = b.functions[target];
                if (qualified && !is_exported(dep)) return fail(b, i, 9);
                if (dep.kind != ConstantDecl && dep.kind != StartupDecl && dep.kind != IntegerAlias)
                    return fail(b, i, 18);
                if (!dep.result) {
                    if (target == root || b.code[dep.base]) return fail(b, i, 20);
                    frame[1] = start;
                    frame[2] = type;
                    b.code[dep.base] = id+1;
                    id = target;
                    break;
                }
                if (!signed_type(dep.result) && !unsigned_type(dep.result) && !float_type(dep.result))
                    return fail(b, i, 18);
                if (dep.result != Int && (!float_type(type) || dep.result == F64))
                    type = start == f.body && i+1 == f.end ? dep.result : underlying_integer(dep.result);
            }
            if (i < f.end) continue;
            // The enclosing cast determines the result, even for a forward
            // reference whose initializer has a different integer width.
            uint name = f.body;
            uint cast = b.tokens[name].kind == Name && (b.tokens[name+1].kind == '(' ||
                        (b.tokens[name+1].kind == '.' && b.tokens[name+3].kind == '('))
                        ? plain_type(b, name, false, f.file) : Void;
            f.result = cast ? cast : type;
            if (id == root) break;
            id = frame[0]-1;
        }
    }
}

// Metal has no native double. Keep the decimal as an exact ratio of two
// unsigned words and round the binary significand once, directly to its
// destination precision. This range contains only normal values and zero.
GPU_NOINLINE uint float_bits(Input b, uint i, uint type, LOCAL ulong &bits) {
    Token t = b.tokens[i];
    ulong n = 0, d = 1;
    bool fraction = false;
    int scale = 0;
    uint p = t.start;
    for (; p < t.end; p++) {
        uint ch = b.src[p];
        if (ch == '.') { fraction = true; continue; }
        if (ch == '_') {
            if (!digit(b.src[p-1]) || p+1 == t.end || !digit(b.src[p+1])) return 22;
            continue;
        }
        if (!digit(ch)) break;
        uint v = ch - '0';
        if (n > (~0ul - v) / 10) return 22;
        n = n * 10 + v;
        if (fraction) scale--;
    }
    if (p < t.end) {
        p++;
        bool negative = b.src[p] == '-';
        if (negative || b.src[p] == '+') p++;
        if (p == t.end) return 22;
        int exponent = 0;
        for (; p < t.end; p++) {
            if (exponent > 100000000) return 22;
            exponent = exponent * 10 + int(b.src[p] - '0');
        }
        scale += negative ? -exponent : exponent;
    }
    bits = 0;
    if (!n) return 0;
    while (scale < 0 && n % 10 == 0) { n /= 10; scale++; }
    if (scale < -19 || scale > 19) return 22;
    for (; scale < 0; scale++) d *= 10;
    for (; scale > 0; scale--) {
        if (n > ~0ul / 10) return 22;
        n *= 10;
    }
    // Normalize n/d to [1,2) and subtract the implicit leading bit.
    // Compare n with d-n to avoid overflow when doubling a remainder.
    uint width = type == F32 ? 23 : 52;
    int bias = type == F32 ? 127 : 1023;
    if (n >= d) {
        while (n - d >= d) { d += d; bias++; }
        n -= d;
    } else {
        while (n < d - n) { n += n; bias--; }
        n -= d - n;
        bias--;
    }
    bits = ulong(bias);
    for (uint j = 0; j < width; j++) {
        bits <<= 1;
        if (n >= d - n) { n -= d - n; bits++; }
        else n += n;
    }
    if (n > d - n || (n == d - n && (bits & 1))) bits++;
    return 0;
}

// Fold the sign in unsigned arithmetic so both signed minima are representable.
GPU_NOINLINE uint parse_integer(Input b, uint i, uint type, bool negative, LOCAL ulong &value) {
    Token token = b.tokens[i];
    type = underlying_integer(type);
    bool wide = is_wide(type);
    ulong limit = wide ? 0x7ffffffffffffffful : 0x7ffffffful;
    limit = unsigned_type(type) ? limit * 2 + 1 : limit + negative;
    if (type == U8) limit = 255;
    if (type == I8) limit = 127 + negative;
    if (type == I16) limit = 32767 + negative;
    if (type == U16) limit = 65535;
    uint p = token.start;
    bool octal = b.src[p+1] == 'o';
    bool hex = b.src[p+1] == 'x';
    if (octal || hex) p += 2;
    if (p >= token.end) return 17;
    value = 0;
    for (; p < token.end; p++) {
        if (b.src[p] == '_') {
            if (hex || octal || !digit(b.src[p-1]) || p+1 == token.end || !digit(b.src[p+1]))
                return 17;
            continue;
        }
        uint d = b.src[p] - '0';
        if (hex) {
            d = hex_digit(b.src[p]);
            if (d > 15 || value > ((limit - d) >> 4)) return 17;
            value = (value << 4) + d;
        } else if (octal) {
            if (d > 7 || value > ((limit - d) >> 3)) return 17;
            value = (value << 3) + d;
        } else {
            if (value > (limit - d) / 10) return 17;
            value = value * 10 + d;
        }
    }
    if (negative) value = 0ul - value;
    if (type == U8) value &= 255;
    return 0;
}

// Enum declarations emit no text. Their reserved code words initially hold
// initializer token indices. Resolve these after forward constants are known.
GPU_NOINLINE void resolve_enums(Input b) {
    for (uint id = 0; id < b.state->count; id++) {
        Function f = b.functions[id];
        if (f.kind != EnumDecl) continue;
        uint value = 0;
        for (uint j = f.body; j < f.end; j++) {
            uint slot = f.base + 2*(j - f.body) + 1;
            uint i = b.code[slot];
            if (f.attributes) { // @[flag] is the only enum attribute
                if (i || j - f.body >= 32) return fail(b, b.code[slot-1], 18);
                value = 1u << (j - f.body);
            } else if (i && word(b, i, "C") && b.tokens[i+1].kind == '.') {
                value = darwin_constant(b, i+2);
                if (value == ~0u) return fail(b, i+2, 9);
            } else if (i) {
                if (b.tokens[i].kind == Name) {
                    uint pos = function_slot(b, i, file_module(b, f.file), false);
                    if (pos == table_size(b) || !b.object[pos]) return fail(b, i, 9);
                    Function dep = b.functions[b.object[pos]-1];
                    if (dep.kind != ConstantDecl || dep.result != Int ||
                        dep.end != dep.body + 1 + uint(b.tokens[dep.body].kind == '-'))
                        return fail(b, i, 18);
                    i = dep.body;
                }
                bool negative = b.tokens[i].kind == '-';
                if (negative) i++;
                if (b.tokens[i].kind != Number) return fail(b, i, 18);
                ulong literal = 0;
                uint err = parse_integer(b, i, I32, negative, literal);
                if (err) return fail(b, i, err);
                value = uint(literal);
            } else if (value == 0x80000000u) return fail(b, b.code[slot-1], 17);
            if (value > 255 && word(b, f.name+1, "as")) return fail(b, b.code[slot-1], 17);
            b.code[slot] = value++;
        }
    }
}

// Recognize a complete target directive in V source. Never expand macros
// or read a C header. A different replacement body is unsupported.
GPU_NOINLINE bool directive(Input b, LOCAL uint &i, LITERAL const char *text) {
    uint p = b.tokens[i].start;
    while (*text) if (b.src[p++] != *text++) return false;
    while (b.src[p] == ' ' || b.src[p] == '\t') p++;
    if (b.src[p] && b.src[p] != '\n' && b.src[p] != '\r') return false;
    while (b.tokens[i].kind && b.tokens[i].start < p) i++;
    return true;
}

// Keep the root-relative path as a source span for the host. Both forms
// require a prebuilt object. Neither accepts free-form linker arguments.
GPU_NOINLINE uint object_flag(Input b, LOCAL uint &i) {
    GLOBAL Token *t = b.tokens;
    uint target = i+2;
    uint line = t[i].start;
    while (b.src[line] && b.src[line] != '\n' && b.src[line] != '\r') line++;
    if (t[target].start >= line) return 2;
    if (word(b, target, "windows") || word(b, target, "linux")) {
        while (t[i].kind && t[i].start < line) i++;
        return 0;
    }
    bool insert = word(b, i+1, "insert");
    bool module_file = t[target].kind == '@' && word(b, target+1, "VMODROOT");
    bool root_file = t[target].kind == '@' && word(b, target+1, "VEXEROOT");
    uint start, next;
    if (insert) {
        // Treat the native implementation as an opaque link dependency.
        // Only the explicit V declarations describe the exported symbols.
        if (t[target].kind != StringLit || t[target].end > line) return 2;
        LITERAL const char *prefix = "\"@VEXEROOT/";
        start = t[target].start;
        while (*prefix) {
            if (start >= t[target].end || b.src[start++] != *prefix++) return 2;
        }
        next = target+1;
        if (t[next].kind && t[next].start < line) return 2;
        line = t[target].end-1;
    } else {
        uint at = module_file || root_file ? target : target+1;
        if ((!module_file && !root_file && (t[target].kind != Name || !word(b, at+1, "VEXEROOT"))) ||
            t[at].kind != '@' || t[at+2].kind != '/' || t[at].end != t[at+1].start ||
            t[at+1].end != t[at+2].start) return 2;
        start = t[at+2].end;
        next = at+3;
    }
    uint end = start;
    if (start >= line) return 2;
    uint component = start;
    for (; end < line; end++) {
        uint ch = b.src[end];
        if (ch == ' ' || ch == '\t') break;
        if (ch == '/') {
            if (component == end) return 2;
            component = end+1;
        } else if (!letter(ch) && !digit(ch) && ch != '-' && (ch != '.' || component == end))
            return 2;
    }
    if (end-component < 3 || b.src[end-2] != '.') return 2;
    uint suffix = b.src[end-1];
    if (insert ? (end != line || suffix != 'h') : (suffix != 'o' && !(module_file && suffix == 'c')))
        return 2;
    while (t[next].kind && t[next].start < end) next++;
    if (t[next].kind && t[next].start < line) return 2;
    if (insert || module_file || root_file || word(b, target, "darwin") || word(b, target, "macos")) {
        if (b.state->count == b.state->capacity) return 11;
        Function input = {};
        input.kind = LinkInput;
        input.body = start;
        input.end = end;
        b.functions[b.state->count++] = input;
    }
    i = next;
    return 0;
}

GPU bool generic_call(Input b, uint name) {
    GLOBAL Token *t = b.tokens;
    return t[name+1].kind == '[' && t[name+2].kind == Name && t[name+3].kind == ']' &&
           t[name+4].kind == '(';
}

GPU uint scalar_type(Input b, uint i, Function caller) {
    if (caller.specialization && same(b, i, caller.name+2)) return caller.specialization;
    if (word(b, i, "voidptr")) return OpaqueSlot;
    if (word(b, i, "bool")) return Bool;
    if (word(b, i, "string")) return Str;
    return numeric_type(b, i);
}

// The offset field is free until object layout. Use it for a one-based
// list of concrete instances belonging to each generic declaration.
// Until object layout, a scalar instance keeps its concrete argument token
// in reloc_start. Distinct V types can have identical register layouts.
GPU uint type_argument(Input b, uint i, Function caller) {
    return caller.specialization && same(b, i, caller.name+2) ? caller.reloc_start : i;
}

GPU uint instance_id(Input b, uint id, uint arg) {
    for (uint p = b.functions[id].offset; p; p = b.functions[p-1].offset)
        if (same(b, b.functions[p-1].reloc_start, arg)) return p-1;
    return b.state->capacity;
}

GPU_NOINLINE void specialize_calls(Input b, uint templates) {
    GLOBAL State &st = *b.state;
    GLOBAL Token *t = b.tokens;
    // Newly added instances join this queue so nested calls like inner[T]()
    // are resolved with the enclosing instance's concrete type.
    for (uint id = 0; id < st.count; id++) {
        Function caller = b.functions[id];
        if (caller.specialization == TypeParam || caller.external ||
            (caller.kind != Plain && caller.kind != Method &&
             caller.kind != StaticMethod && caller.kind != ModuleInit)) continue;
        for (uint i = caller.body; i+4 < caller.end; i++) {
            if (t[i].kind != Name || !generic_call(b, i)) continue;
            uint type = scalar_type(b, i+2, caller);
            if (!type) continue;
            bool qualified = i >= caller.body+2 && t[i-1].kind == '.';
            uint mod = qualified ? qualifier_module(b, caller.file, i-2) : file_module(b, caller.file);
            if (!qualified) {
                uint slot = lookup_slot(b, i, caller.file, mod, false);
                if (slot < table_size(b) && b.object[slot]) mod = file_module(b, b.functions[b.object[slot]-1].file);
            }
            for (uint p = templates; p; p = b.functions[p-1].pos) {
                GLOBAL Function &decl = b.functions[p-1];
                if (!same(b, i, decl.name)) continue;
                if (decl.kind == Method) {
                    if (!qualified) continue;
                } else if ((qualified && !mod) || file_module(b, decl.file) != mod) continue;
                uint arg = type_argument(b, i+2, caller);
                if (instance_id(b, p-1, arg) != st.capacity) continue;
                if (st.count == st.capacity) return fail(b, i, 11);
                Function f = decl;
                f.specialization = uchar(type);
                f.reloc_start = arg;
                if (f.result == TypeParam) f.result = type == OpaqueSlot ? Opaque : type;
                else if (f.result == ArrayUnit + TypeParam) f.result = ArrayUnit + type;
                f.pos = 0;
                b.functions[st.count++] = f;
                decl.offset = st.count;
            }
        }
    }
    // Give each worker a disjoint slice of its declaration's code buffer.
    for (uint p = templates; p; p = b.functions[p-1].pos) {
        Function decl = b.functions[p-1];
        if (!decl.offset) continue;
        uint count = 0;
        for (uint q = decl.offset; q; q = b.functions[q-1].offset) count++;
        uint size = (decl.limit - decl.base) / count, base = decl.base;
        for (uint q = decl.offset; q; q = b.functions[q-1].offset) {
            b.functions[q-1].base = base;
            base += size;
            b.functions[q-1].limit = base;
        }
    }
}

// Return the final token of the supported compile-time path expression.
GPU uint root_path_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != '@' || !word(b, i+1, "VEXEROOT")) return 0;
    return t[i+2].kind == '+' && t[i+3].kind == StringLit ? i+3 : i+1;
}

GPU bool byte_replace(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    return t[i].kind == '.' && word(b, i+1, "replace") && t[i+2].kind == '(' &&
           t[i+3].kind == StringLit && t[i+4].kind == ',' && t[i+5].kind == StringLit &&
           t[i+6].kind == ')';
}

// A string constant can depend on a startup value in another module.
// Leave name lookup, visibility and operand types to the body worker.
GPU uint string_transform_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != Name && t[i].kind != StringLit) return 0;
    if (t[i].kind == Name && t[i+1].kind == '.' && t[i+2].kind == Name &&
        t[i+3].kind == '.') i += 2;
    if (!byte_replace(b, i+1)) return 0;
    return last_literal(t, i+7);
}

// Resolve signatures before launching body workers, including forward calls.
GPU void index_program(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    st.entry = st.capacity;
    uint initializers = 0, templates = 0, embeddings = 0;
    bool selections = false;
    uint signal_id = 0;
    uint next_symbol = BuiltinSymbols; // fixed symbols in layout_macho
    for (uint slot = 0; slot < table_size(b); slot++) b.object[slot] = 0;
    declare_types(b);
    if (st.error) return;
    for (uint file = 0; file < st.file_count; file++) {
        uint i = b.files[file];
        bool globals = has_globals(b, i);
        if (globals) i += 4;
        uint mod = file_module(b, file);
        if (!t[i].kind) continue;
        if (word(b, i, "module")) {
            if (mod != builtin_scope && (mod ? !same(b, i+1, import_path_end(b.tokens, mod)) : !word(b, i+1, "main")))
                return fail(b, i+1, 2);
            i += 2;
        } else if (mod) return fail(b, i, 2);
        while (word(b, i, "import")) {
            uint first = i+1;
            ImportSpec spec = read_import(b.src, t, first);
            if (!spec.next) return fail(b, first, 2);
            if (spec.items) selections = true;
            i = spec.next;
            if (!imported_module(b, first, spec.last)) {
                // Request only file I/O from the host. No object is returned
                // until all dependencies have been loaded and resolved.
                st.size = t[spec.last].end - t[first].start;
                st.count = first;
                return fail(b, first, 16);
            }
        }
        while (t[i].kind) {
            if (t[i].kind == Bad) return fail(b, i, 1);
            // The device implements the nix stdatomic shim from V declarations.
            if (t[i].kind == '#' && (directive(b, i, "#flag -I @VEXEROOT/thirdparty/stdatomic/nix") ||
                directive(b, i, "#insert \"@VEXEROOT/thirdparty/stdatomic/nix/atomic.h\""))) continue;
            bool signal_binding = t[i].kind == '#' && word(b, i+1, "define") &&
                directive(b, i, "#define v_signal_with_handler_cast(sig, handler) signal((sig), (void (*)(int))(handler))");
            if (signal_binding && (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                !word(b, i+3, "v_signal_with_handler_cast"))) return fail(b, i, 3);
            if (t[i].kind == '#' && word(b, i+1, "flag")) {
                // Darwin provides pthreads in libSystem.
                if (directive(b, i, "#flag -lpthread") ||
                    directive(b, i, "#flag darwin -I@VEXEROOT/thirdparty/legacy/include/LegacySupport")) continue;
                uint err = object_flag(b, i);
                if (err) return fail(b, i, err);
                continue;
            }
            // The Linux timerfd declarations are inert on Darwin.
            if (t[i].kind == '#' && directive(b, i, "#include linux <sys/timerfd.h>")) continue;
            // These system directives accompany explicit V declarations.
            // No preprocessing or header lookup is needed.
            if (t[i].kind == '#' && word(b, i+1, "include") && t[i+2].kind == '<' &&
                (word(b, i+3, "dirent") || word(b, i+3, "time")) &&
                t[i+4].kind == '.' && word(b, i+5, "h") &&
                t[i+6].kind == '>') {
                i += 7;
                continue;
            }
            if (t[i].kind == '#' && word(b, i+1, "include") && t[i+2].kind == '<' &&
                word(b, i+3, "sys") && t[i+4].kind == '/' && word(b, i+5, "mman") &&
                t[i+6].kind == '.' && word(b, i+7, "h") && t[i+8].kind == '>') {
                i += 9;
                continue;
            }
            // This particular V binding has a native Darwin implementation.
            // Match the directive and its declaration without opening the header.
            bool cache_binding = t[i].kind == '#' && word(b, i+1, "insert") &&
                word(b, i+2, "\"@VEXEROOT/vlib/v/driver/native_object_cache.h\"");
            if (!cache_binding && t[i].kind == '#' && word(b, i+1, "insert")) {
                uint err = object_flag(b, i);
                if (err) return fail(b, i, err);
                continue;
            }
            if (cache_binding) {
                i += 3;
                if (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                    !word(b, i+3, "v_native_object_cache_publish")) return fail(b, i, 3);
            }
            bool include = t[i].kind == '#' && word(b, i+1, "include");
            bool cmdexec_poll = include && word(b, i+2, "\"@VMODROOT/vlib/v/cmdexec/cmdexec_poll.h\"");
            bool poll_binding = cmdexec_poll || (include && word(b, i+2, "\"@DIR/fd_poll.h\""));
            if (poll_binding) {
                i += 3;
                // cmdexec declares the separate child wait object between the
                // poll directive and its V binding. Keep it in the link inputs.
                if (cmdexec_poll && t[i].kind == '#' && word(b, i+1, "flag")) {
                    uint err = object_flag(b, i);
                    if (err) return fail(b, i, err);
                }
                if (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                    !word(b, i+3, cmdexec_poll ? "v_cmdexec_poll_revents" : "v_os_fd_poll_revents"))
                    return fail(b, i, 3);
            }
            Function f = {};
            bool instance = t[i].kind == InstanceRange;
            f.base = instance ? t[i].start : t[i].start * 8;
            if (instance) f.limit = t[i++].end;
            f.file = file;
            uint alignment = 0;
            bool flags = false, trusted = false;
            bool cinit = globals && t[i].kind == '@' && t[i+1].kind == '[' &&
                         word(b, i+2, "cinit") && t[i+3].kind == ']';
            if (cinit) {
                i += 4;
                if (!word(b, i, "__global") || t[i+1].kind != Name || !word(b, i+2, "C") ||
                    t[i+3].kind != '.' || !word(b, i+4, "pthread_mutex_t") || t[i+5].kind != '=' ||
                    !word(b, i+6, "C") || t[i+7].kind != '.' || !word(b, i+8, "PTHREAD_MUTEX_INITIALIZER"))
                    return fail(b, i, 3);
            }
            while (t[i].kind == '@' && t[i+1].kind == '[') {
                uint attr = i+2;
                if (word(b, attr, "flag") && t[attr+1].kind == ']' &&
                    word(b, attr+2+uint(word(b, attr+2, "pub")), "enum")) {
                    i = attr+2;
                    flags = true;
                    break;
                }
                if (word(b, attr, "heap") || word(b, attr, "params") || word(b, attr, "c_extern") ||
                    word(b, attr, "typedef") || word(b, attr, "noinit"))
                    break;
                for (;;) {
                    if (word(b, attr, "aligned") && t[attr+1].kind == ':') {
                        if (alignment) return fail(b, attr, 3);
                        alignment = record_alignment(b.src, t[attr+2]);
                        if (!alignment) return fail(b, attr+2, 3);
                        attr += 2;
                    } else if (word(b, attr, "unsafe")) f.attributes |= RequiresUnsafe;
                    else if (word(b, attr, "trusted")) trusted = true;
                    else if (word(b, attr, "noreturn")) f.attributes |= NoReturn;
                    else if (word(b, attr, "if") && t[attr+1].kind == Name && t[attr+2].kind == '?') {
                        // Optional defines are off in this target, just as in $if.
                        f.attributes |= Disabled;
                        attr = optional_guard_end(t, attr+1);
                        if (!attr) return fail(b, i, 2);
                    }
                    else if ((word(b, attr, "deprecated") || word(b, attr, "deprecated_after") ||
                              word(b, attr, "noescape")) && t[attr+1].kind == ':' &&
                             t[attr+2].kind == StringLit) attr += 2;
                    // Optimization hints do not change the subset's checked accesses.
                    else if (!word(b, attr, "direct_array_access") && !word(b, attr, "manualfree") &&
                             !word(b, attr, "inline") && !word(b, attr, "noinline") &&
                             !word(b, attr, "noalloc") && !word(b, attr, "no_profile") && !word(b, attr, "no_trace") &&
                             !word(b, attr, "ignore_overflow") && !word(b, attr, "markused")) return fail(b, attr, 2);
                    attr++;
                    if (t[attr].kind == ']') break;
                    if (t[attr++].kind != ';') return fail(b, attr-1, 2);
                }
                i = attr+1;
            }
            if (trusted && (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.'))
                return fail(b, i, 2);
            // Struct constructors already allocate process-lifetime heap storage.
            if (t[i].kind == '@' && t[i+1].kind == '[' && t[i+3].kind == ']' &&
                (word(b, i+2, "params") || word(b, i+2, "heap")) &&
                word(b, i+4+uint(word(b, i+4, "pub")), "struct")) i += 4;
            if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "c_extern")) {
                uint end = i+3;
                if (t[end].kind == ';' && word(b, end+1, "markused")) end += 2;
                if (t[end].kind == ']' && word(b, end+1, "fn") && word(b, end+2, "C")) i = end+1;
            }
            bool noinit = t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "noinit") &&
                          t[i+3].kind == ']' && word(b, i+4+uint(word(b, i+4, "pub")), "struct");
            if (noinit) i += 4;
            bool is_typedef = t[i].kind == '@' && t[i+1].kind == '[' &&
                              word(b, i+2, "typedef") && t[i+3].kind == ']';
            if (is_typedef) i += 4;
            if (word(b, i, "pub")) { f.modifiers |= Exported; i++; }
            if (word(b, i, "const") && word(b, i+1, "C") && t[i+2].kind == '.' &&
                (word(b, i+3, "memory_order_relaxed") || word(b, i+3, "memory_order_acquire") ||
                 word(b, i+3, "memory_order_release")) && word(b, i+4, "i32")) {
                i += 5;
                continue;
            }
            if (alignment && (!word(b, i, "struct") || t[i+2].kind != '{')) return fail(b, i, 3);
            if (f.attributes && !word(b, i, "fn")) return fail(b, i, 3);
            if (word(b, i, "struct") && word(b, i+1, "C") && t[i+2].kind == '.') {
                // C records remain opaque unless the target defines a layout.
                i += 3;
                if (t[i].kind != Name || t[i+1].kind != '{') return fail(b, i, 3);
                uint record = native_record_type(b, i);
                i += 2;
                if (record) {
                    for (uint j = 0; j < native_field_count(record); j++) {
                        field_section(b, i, false);
                        if (!word(b, i, native_field_name(record, j)) ||
                            integer_type(b, i+1) != native_field_type(record, j)) return fail(b, i, 3);
                        i += 2;
                    }
                    if (t[i].kind != '}') return fail(b, i, 3);
                    i++;
                    continue;
                }
                while (t[i].kind != '}') {
                    field_section(b, i, false);
                    if (t[i].kind != Name) return fail(b, i, 3);
                    i++;
                    if (t[i].kind == '[' && t[i+2].kind == ']') {
                        ulong count = 0;
                        if (t[i+1].kind == Number) {
                            if (parse_integer(b, i+1, U32, false, count)) return fail(b, i, 3);
                        } else count = array_dimension(b, i+1, file);
                        uint elem = fixed_element(b, i+3, file);
                        if (!count || !(word(b, i+3, "char") || signed_type(elem) || unsigned_type(elem)))
                            return fail(b, i, 3);
                        i += 4;
                    } else if (!read_type(b, i, true, file)) {
                        if (t[i].kind != Name) return fail(b, i, 3);
                        uint field = read_type(b, i, false, file);
                        if (!callback_type(field) && !native_record(field) && !integer_alias(field))
                            return fail(b, i, 3);
                    }
                }
                i++;
                continue;
            }
            if (is_typedef) return fail(b, i, 3);
            if (word(b, i, "interface")) {
                index_interface(b, i, file, mod);
                if (st.error) return;
                continue;
            }
            if (word(b, i, "type")) {
                // Check the explicit V binding against the Darwin arm64 ABI.
                if (word(b, i+1, "C") && t[i+2].kind == '.' && word(b, i+3, "time_t") &&
                    t[i+4].kind == '=' && word(b, i+5, "i64")) {
                    i += 6;
                    continue;
                }
                if (t[i+1].kind != Name || t[i+2].kind != '=') return fail(b, i, 3);
                if (sum_definition(b, i+3)) {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    GLOBAL Function &decl = b.functions[b.object[slot]-1];
                    decl.base = f.base;
                    i += 3;
                    // Variant ordinals are local to this sum. Keep the type table
                    // in its unused instruction range, as for enum values.
                    for (;;) {
                        uint at = i;
                        uint type = read_type(b, i, false, file);
                        if (!signed_type(type) && !unsigned_type(type) && type != Bool &&
                            type != Str && !enum_type(type) && !array_type(type) &&
                            !(type >= Record && type < Reference)) return fail(b, at, 18);
                        if (decl.argc == 32) return fail(b, at, 11);
                        for (uint j = 0; j < decl.argc; j++)
                            if (b.code[decl.base+j] == type) return fail(b, at, 4);
                        b.code[decl.base + decl.argc++] = type;
                        if (t[i].kind != '|') break;
                        i++;
                    }
                } else if (word(b, i+3, "fn") && t[i+4].kind == '(') {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    i += 3;
                    if (!declared_type(b, i, file, b.object[slot])) return fail(b, i, 3);
                } else if (integer_type(b, i+3)) i += 4;
                else if (t[i+3].kind == '[' && t[i+4].kind == ']' && word(b, i+5, "u8")) i += 6;
                else return fail(b, i, 3);
                continue;
            }
            if (word(b, i, "enum")) {
                bool byte_enum = word(b, i+2, "as") && word(b, i+3, "u8");
                uint open = i + (byte_enum ? 4 : 2);
                if (t[i+1].kind != Name || t[open].kind != '{') return fail(b, i, 3);
                uint slot = function_slot(b, i+1, mod, false);
                if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                GLOBAL Function &decl = b.functions[b.object[slot]-1];
                decl.attributes = flags;
                i = open+1;
                decl.body = decl.end = i;
                decl.base = f.base;
                while (t[i].kind == Name) {
                    if (decl.end-decl.body >= 65536) return fail(b, i, 11);
                    for (uint j = decl.body; j < decl.end; j++)
                        if (same(b, i, b.code[decl.base + 2*(j-decl.body)])) return fail(b, i, 4);
                    uint name = i++;
                    uint init = 0;
                    if (t[i].kind == '=') {
                        init = ++i;
                        if (t[i].kind == '-') i++;
                        if (i == init && word(b, i, "C") && t[i+1].kind == '.' && t[i+2].kind == Name)
                            i += 2;
                        else if (t[i].kind != Number && !(i == init && t[i].kind == Name))
                            return fail(b, i, 18);
                        i++;
                    }
                    uint member = decl.base + 2*(decl.end - decl.body);
                    b.code[member] = name;
                    b.code[member+1] = init;
                    decl.end++;
                }
                if (decl.end == decl.body || t[i].kind != '}') return fail(b, i, 3);
                i++;
                continue;
            }
            uint id = st.count;
            bool storage = globals && word(b, i, "__global");
            bool is_union = word(b, i, "union");
            if (storage || word(b, i, "fn") || word(b, i, "const") || word(b, i, "struct") || is_union) {
                f.kind = is_union || word(b, i, "struct") ? StructDecl :
                         storage || word(b, i, "const") ? ConstantDecl : Plain;
                i++;
                uint scope = mod;
                if (f.kind == Plain && t[i].kind == '(') {
                    // Mutable methods receive the address of the caller's record slot.
                    i++;
                    if (word(b, i, "mut")) { f.mut_args = 1; i++; }
                    if (t[i].kind != Name) return fail(b, i, 3);
                    i++;
                    if (!f.mut_args && t[i].kind == '&') i++;
                    if (t[i].kind != Name || t[i+1].kind != ')') return fail(b, i, 3);
                    uint type = read_type(b, i, false, file);
                    if (enum_type(type)) scope = ArrayUnit + (type - EnumBase);
                    else if (sum_value(type)) scope = ArrayUnit + sum_id(type);
                    else if (integer_alias(type)) scope = ArrayUnit + (type & 65535);
                    else if (named_bytes(type)) scope = ArrayUnit + (type - ByteArrayBase);
                    else if (type >= Record && type < ArrayUnit) scope = ArrayUnit + (type - Record);
                    else return fail(b, i, 3);
                    i++;
                    f.kind = Method;
                    f.argc = 1;
                }
                if (f.kind == Plain && word(b, i, "C") && t[i+1].kind == '.') {
                    if (signal_binding) f.kind = SignalBinding;
                    if (next_symbol > 65535) return fail(b, i, 11);
                    f.external = ushort(next_symbol++);
                    i += 2;
                } else if (f.kind == Plain && t[i].kind == Name && t[i+1].kind == '.') {
                    uint owner = function_slot(b, i, mod, false);
                    if (owner == table_size(b) || !b.object[owner] ||
                        b.functions[b.object[owner]-1].kind != StructDecl) return fail(b, i, 3);
                    f.kind = StaticMethod;
                    scope = StaticScope + b.object[owner]-1;
                    i += 2;
                }
                bool overload = f.kind == Method && (t[i].kind == Eq || t[i].kind == '<' || t[i].kind == '-');
                if (!overload && t[i].kind != Name) return fail(b, i, 3);
                bool typed_global = storage && t[i+1].kind != '=';
                if (!f.external && (f.kind == Plain || f.kind == Method) && t[i+1].kind == '[') {
                    if (!generic_call(b, i) || word(b, i, "main") || word(b, i, "init")) return fail(b, i, 3);
                    f.specialization = TypeParam;
                    f.pos = templates;
                    templates = id+1;
                } else if (!typed_global && t[i+1].kind != (f.kind == ConstantDecl ? '=' : f.kind == StructDecl ? '{' : '('))
                    return fail(b, i, 3);
                f.name = i;
                uint slot = function_slot(b, i, scope, f.external != 0);
                if (slot == table_size(b)) return fail(b, i, 11);
                if (f.kind == StructDecl) {
                    if (is_union) f.attributes |= UnionStorage | NeedsConstructor;
                    f.second = uchar(alignment);
                    if (noinit) f.attributes |= NoInit;
                    if (!b.object[slot]) return fail(b, i, 3);
                    uint index = b.object[slot]-1;
                    i += 2;
                    // The builtin Error base is empty. Its methods need no field slot.
                    if (word(b, i, "Error")) {
                        f.attributes |= EmbedsError;
                        i++;
                    }
                    f.body = i;
                    f.result = Record + index;
                    uint fields = 0;
                    if (t[i].kind == Name && b.src[t[i].start] >= 'A' && b.src[t[i].start] <= 'Z' &&
                        (t[i+1].kind == '}' || t[i+1].kind == Name)) {
                        uint inner = read_type(b, i, false, file);
                        if (inner < Record || inner >= Reference || inner == f.result)
                            return fail(b, f.body, 3);
                        f.pos = embeddings;
                        embeddings = index+1;
                        f.attributes |= EmbedsRecord;
                        fields++;
                    }
                    while (t[i].kind != '}') {
                        field_section(b, i, false);
                        if (fields == max_record_fields || t[i].kind != Name) return fail(b, i, 3);
                        i++;
                        if (is_union) {
                            uint layout = scalar_layout(b.src, t[i]);
                            if (!layout || t[i+1].kind == '=' || required_field(b, i+1)) return fail(b, i, 3);
                            f.second = max(f.second, uchar(layout & 15));
                        }
                        uint type = pinned_field(b, i);
                        if (type) {
                            i += 3;
                            if (t[i].kind == '=') return fail(b, i, 3);
                            f.attributes |= HasPinnedField;
                        } else type = declared_type(b, i, file);
                        if (!type) return fail(b, i, 3);
                        if (fixed_length(type)) f.second |= owns_fixed_arrays;
                        if (record_ref(type)) f.attributes |= HasReference;
                        uint next = field_default(b, i, type);
                        if (!next) return fail(b, i, 3);
                        if (next != i || (!signed_type(type) && !unsigned_type(type) &&
                            type != Bool && !float_type(type))) f.attributes |= NeedsConstructor;
                        if (pointer_type(type) && next == i+2 && word(b, i+1, "nil") &&
                            !(file_tag(b, file) >> 31)) return fail(b, i+1, 21);
                        if (required_field(b, next)) {
                            // Constructors have no mutable arguments. Before layout,
                            // these two words hold a bit for each required field.
                            if (fields >= 64) return fail(b, i, 11);
                            if (fields < 32) f.mut_args |= 1u << fields;
                            else f.offset |= 1u << (fields-32);
                        }
                        i = after_field(b, next);
                        fields++;
                    }
                    if (is_union) {
                        if (!fields || (f.attributes & (EmbedsRecord | EmbedsError))) return fail(b, f.name, 3);
                        fields = 1; // one shared slot for value copies
                    }
                    f.argc = uchar(fields);
                    f.modifiers |= uchar(fields >> 8);
                    f.end = i++;
                    if (!instance) f.limit = t[f.end].end * 8;
                    b.functions[index] = f;
                    continue;
                }
                uint previous = b.object[slot];
                if (previous && !f.external) {
                    GLOBAL Function &portable = b.functions[previous-1];
                    // reloc_start is free until layout. Mark the one allowed C override.
                    if (f.kind != Plain || portable.kind != Plain || portable.reloc_start ||
                        f.specialization || portable.specialization || f.attributes || portable.attributes ||
                        f.modifiers != portable.modifiers || word(b, i, "main") ||
                        !(file_tag(b, file) >> 31) || (file_tag(b, portable.file) >> 31))
                        return fail(b, i, 4);
                    uint end = override_end(b.src, t, portable.name, portable.body, i);
                    if (!end) return fail(b, i, 4);
                    portable.reloc_start = 1;
                    i = end;
                    continue;
                }
                if (!previous) {
                    if (st.count == st.capacity) return fail(b, i, 11);
                    b.object[slot] = id + 1;
                    b.functions[st.count++] = f; // Reserve the slot before indexing callbacks.
                }
                i += f.specialization ? 5 : typed_global ? 1 : 2;
                if (f.kind == ConstantDecl) {
                    uint close = 0, resume = 0;
                    if (t[i].kind == '$' && !word(b, i+1, "d") && !word(b, i+1, "embed_file")) {
                        uint err = select_branch(b, i, close, resume);
                        if (err || !close) return fail(b, i, err ? err : 18);
                    }
                    f.body = i;
                    uint transformed = storage ? 0 : string_transform_end(b, i);
                    uint cast_end = storage ? 0 : named_cast_end(t, i), after = i;
                    uint cast_type = cast_end ? plain_type(b, after, false, file) : Void;
                    if (sum_value(cast_type)) {
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        f.result = cast_type;
                        i = cast_end;
                    } else if (t[i].kind == '$' && word(b, i+1, "embed_file")) {
                        if (storage || !embed_path(b.src, t, i).len) return fail(b, i, invalid_embed);
                        f.result = Str;
                        i += 8;
                    } else if (transformed) {
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        f.result = Str;
                        i = transformed;
                    } else if (cinit) {
                        if (initializers == 255) return fail(b, i, 11);
                        f.result = CMutex;
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i += 6;
                    } else if (!storage && t[i].kind == '@') {
                        uint last = root_path_end(b, i);
                        if (!last) return fail(b, i, 18);
                        f.result = Str;
                        i = last;
                    } else if (typed_global) {
                        if (initializers == 255) return fail(b, i, 11);
                        uint type = read_type(b, i, false, file);
                        bool dynamic = t[f.body].kind == '[' && t[f.body+1].kind == ']' && array_type(type);
                        if (!type && t[f.body].kind == '[' && t[f.body+1].kind == Name &&
                            t[f.body+2].kind == ']' && t[f.body+3].kind == Name) {
                            // Another file in this module may declare the dimension later.
                            i = f.body+4;
                        } else if (!dynamic && !record_value(type) && !fixed_length(type) && !signed_type(type) &&
                                   !unsigned_type(type) && type != Bool && !pointer_type(type))
                            return fail(b, f.body, 3);
                        if ((dynamic || record_value(type)) && t[i].kind == '=') {
                            i++;
                            if (read_type(b, i, false, file) != type || t[i].kind != '{' || t[i+1].kind != '}')
                                return fail(b, i, 3);
                            i += 2;
                        }
                        f.result = type;
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i--; // common end handling consumes the last type token
                    } else if (storage && t[i].kind == '[') {
                        if (initializers == 255) return fail(b, i, 11);
                        f.result = read_type(b, i, false, file);
                        if (sum_array(f.result)) return fail(b, i, 21);
                        if (!fixed_length(f.result) || t[i].kind != '{' || t[i+1].kind != '}')
                            return fail(b, i, 3);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i++;
                    } else if (t[i].kind == Name && (t[i+1].kind == '(' &&
                               (t[i+2].kind == ')' || (!storage && t[i+2].kind == StringLit)) ||
                               (!storage && t[i+1].kind == '.' && t[i+2].kind == Name &&
                                t[i+3].kind == '(' && (t[i+4].kind == StringLit ||
                                (word(b, i, "C") && t[i+4].kind == ')'))))) {
                        // A single-result constant can reuse the tuple offset byte as its slot.
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i += t[i+1].kind == '.' ? 4 : 2;
                        if (t[i].kind == StringLit) i++;
                        if (t[i].kind != ')') return fail(b, i, 3);
                    } else if (!storage && t[i].kind == '&' && t[i+1].kind == Name &&
                               t[i+2].kind != '{' && t[i+2].kind != '.') {
                        // Resolve the addressed constant after indexing all declarations.
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i++;
                    } else if (!storage && (t[i].kind == '&' ||
                               (t[i].kind == Name && t[i+1].kind == '{'))) {
                        if (initializers == 255) return fail(b, i, 11);
                        bool reference = t[i].kind == '&';
                        f.result = read_type(b, i, false, file);
                        if ((reference ? !record_ref(f.result) : f.result < Record || f.result >= Reference) ||
                            t[i].kind != '{' || t[i+1].kind != '}')
                            return fail(b, i, 3);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i++;
                    } else if (storage) return fail(b, i, 3);
                    else if (t[i].kind == '{') {
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        i++;
                        do {
                            if (t[i].kind != StringLit || t[i+1].kind != ':') return fail(b, i, 18);
                            i += 2;
                            uint value = t[i].kind == StringLit ? Str : t[i].kind == Number ? Int :
                                         word(b, i, "true") || word(b, i, "false") ? Bool : Void;
                            if (t[i].kind == '[') {
                                value = MapArrayFlag + Str;
                                i++;
                                if (t[i].kind != StringLit) return fail(b, i, 18);
                                while (t[i].kind == StringLit) {
                                    i++;
                                    if (t[i].kind != ',') break;
                                    i++;
                                }
                                if (t[i].kind != ']') return fail(b, i, 18);
                            }
                            if (!value || (f.result && f.result != MapBase + value)) return fail(b, i, 18);
                            f.result = MapBase + value;
                            i++;
                            if (t[i].kind == ',') i++;
                        } while (t[i].kind != '}');
                    } else if (t[i].kind == '[' && t[i+1].kind == Name &&
                               (t[i+2].kind == '(' || t[i+2].kind == '.')) {
                        // Resolve named elements after all imports and signatures.
                        // The body worker checks the entire array.
                        if (initializers == 255) return fail(b, i, 11);
                        f.kind = StartupDecl;
                        f.second = uchar(initializers++);
                        uint depth = 1;
                        while (depth) {
                            i++;
                            if (!t[i].kind) return fail(b, i, 6);
                            if (t[i].kind == '[') depth++;
                            if (t[i].kind == ']') depth--;
                        }
                        if (t[i+1].kind == '!') {
                            // A leading integer cast fixes the width of a literal table.
                            uint element = integer_type(b, f.body+1);
                            if (element != Int && !fixed_tag(element)) return fail(b, f.body+1, 18);
                            uint count = 0, at = f.body+1;
                            while (at < i) {
                                if (++count > 4095) return fail(b, at, 11);
                                uint end = numeric_end(b, at);
                                if (!end || (end != i && t[end].kind != ',')) return fail(b, at, 18);
                                at = end+1;
                            }
                            f.result = FixedBase + fixed_tag(element) + count-1;
                            i++;
                        }
                    } else if (t[i].kind == '[') {
                        // The expression pass checks named string constants and literal ranges.
                        uint element = t[i+1].kind == Number || t[i+1].kind == '-' ? Int : Str;
                        f.result = ArrayUnit + element;
                        uint count = 0;
                        do {
                            if (++count > 4095) return fail(b, i, 11);
                            i++;
                            if (element == Int) {
                                if (t[i].kind == '-') i++;
                                if (t[i].kind != Number) return fail(b, i, 18);
                                uint end = numeric_end(b, i);
                                if (!end) return fail(b, i, 18);
                                i = end-1;
                            } else if (t[i].kind == Name) {
                                if (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
                            } else if (t[i].kind != StringLit) return fail(b, i, 18);
                            i++;
                        } while (t[i].kind == ',' && t[i+1].kind != ']');
                        if (t[i].kind == ',') i++;
                        if (t[i].kind != ']') return fail(b, i, 18);
                        if (t[i+1].kind == '!') {
                            i++;
                            f.result = FixedBase + fixed_tag(element) + count - 1;
                        }
                    } else if (t[i].kind == StringLit) {
                        f.result = Str;
                        i = last_literal(t, i);
                    } else if (word(b, i, "true") || word(b, i, "false")) f.result = Bool;
                    else {
                        uint end = numeric_end(b, i);
                        if (!end) return fail(b, i, 18);
                        // Keep a lone default usable as a literal array dimension.
                        if (t[i].kind == '$' && end == i+7 && !resume) {
                            resume = end;
                            f.body = i = i+5;
                            close = end = i+1;
                        }
                        b.code[f.base] = 0;
                        b.code[f.base+1] = i;
                        b.code[f.base+2] = Int;
                        i = end-1;
                    }
                    f.end = ++i;
                    if (resume) {
                        if (i != close) return fail(b, i, 18);
                        i = resume;
                    }
                    f.limit = t[i-1].end * 8;
                    b.functions[id] = f;
                    continue;
                }
                while (t[i].kind != ')') {
                    if (f.argc == (f.external ? 16 : 32)) return fail(b, i, 3);
                    if (!f.external && word(b, i, "mut")) {
                        f.mut_args |= 1u << f.argc;
                        i++;
                    }
                    uint type = f.external ? read_type(b, i, true, file) : Void;
                    if (!type) {
                        if (t[i].kind == Name) i++;
                        else if (!f.external || !f.argc || t[i].kind != '.') return fail(b, i, 3);
                        if (f.external && f.argc && t[i].kind == '.' && t[i+1].kind == '.' &&
                            t[i+2].kind == '.' && (word(b, i+3, "int") || word(b, i+3, "voidptr"))) {
                            f.kind = Variadic;
                            if (word(b, i+3, "voidptr")) f.attributes |= PointerVarargs;
                            i += 4;
                            if (t[i].kind != ')') return fail(b, i, 3);
                            break;
                        }
                        if (!f.external && t[i].kind == '.' && t[i+1].kind == '.' && t[i+2].kind == '.') {
                            if (f.mut_args & (1u << f.argc)) return fail(b, i, 3);
                            i += 3;
                            f.attributes |= PackedArgs;
                        }
                        bool map_ref = t[i].kind == '&' && word(b, i+1, "map");
                        if (map_ref && (f.mut_args & (1u << f.argc))) return fail(b, i, 3);
                        type = f.external || f.specialization || word(b, i, "array") || map_ref ?
                            signature_type(b, i, f) : declared_type(b, i, file);
                        if (type == RawArray && ((f.mut_args & (1u << f.argc)) ||
                            (f.attributes & PackedArgs))) return fail(b, i, 3);
                        if ((f.attributes & PackedArgs) &&
                            (t[i].kind != ')' || type >= 32*ArrayUnit || optional_sum(type)))
                            return fail(b, i, 3);
                    }
                    if (!type) return fail(b, i, 3);
                    f.argc++;
                    if (t[i].kind == ')') break;
                    if (t[i].kind != ',') return fail(b, i, 3);
                    i++;
                }
                i++;
                if (!f.external && (t[i].kind == '!' || t[i].kind == '?')) {
                    f.modifiers |= t[i++].kind;
                }
                if (!f.external && t[i].kind == '(') {
                    if (f.specialization) return fail(b, i, 3);
                    i++;
                    f.result = read_type(b, i, false, file);
                    if (!f.result || t[i++].kind != ',') return fail(b, i-1, 3);
                    if (i - f.name > 255) return fail(b, i, 11);
                    f.second = uchar(i - f.name);
                    uint count = 1;
                    for (;;) {
                        if (++count > 8 || !read_type(b, i, false, file)) return fail(b, i, 3);
                        if (t[i].kind == ')') break;
                        if (t[i].kind != ',') return fail(b, i, 3);
                        i++;
                    }
                    i++;
                } else f.result = signature_type(b, i, f);
                if (overload) {
                    uint owner = scope - ArrayUnit;
                    bool valid_result = t[f.name].kind == '-' ?
                        signed_type(f.result) || unsigned_type(f.result) : f.result == Bool;
                    if (b.functions[owner].kind != StructDecl || f.argc != 2 || f.mut_args ||
                        f.specialization || f.attributes || f.second || error_kind(f) || !valid_result ||
                        param_type(b, f, 1) != Record + owner) return fail(b, f.name, 3);
                }
                if ((f.attributes & NoReturn) && f.result) return fail(b, i, 3);
                if (f.attributes & Disabled) {
                    bool plain = f.kind == Plain && !f.external && !f.mut_args && !word(b, f.name, "main");
                    bool method = f.kind == Method && f.argc == 1 && !f.mut_args;
                    if ((!plain && !method) || f.result || error_kind(f) ||
                        f.specialization || f.attributes != Disabled) return fail(b, f.name, 3);
                }
                if (f.external) {
                    if (signal_binding && (f.kind != SignalBinding || f.argc != 2 || f.result != Opaque ||
                        param_type(b, f, 0) != I32 || !callback_type(param_type(b, f, 1))))
                        return fail(b, f.name, 3);
                    if (signal_binding && !previous) signal_id = id+1;
                    if (cache_binding) {
                        if (f.kind != Plain || f.argc != 2 || f.result != I32 ||
                            param_type(b, f, 0) != CStr || param_type(b, f, 1) != CStr)
                            return fail(b, f.name, 3);
                        f.kind = CachePublish;
                    }
                    if (poll_binding) {
                        if (f.kind != Plain || f.argc != 2 || f.result != I16 ||
                            param_type(b, f, 0) != (cmdexec_poll ? Int : I32) || param_type(b, f, 1) != I16)
                            return fail(b, f.name, 3);
                        f.kind = PollRevents;
                    }
                    uint binding = atomic_binding(b.src, t[f.name]);
                    if (binding) {
                        if (!valid_atomic(b, f, binding)) return fail(b, f.name, 3);
                        f.kind = AtomicBinding;
                        f.body = binding;
                    } else if (word(b, f.name, "pthread_rwlockattr_setkind_np")) {
                        if (f.kind != Plain || f.attributes || f.argc != 2 || f.result != I32 ||
                            param_type(b, f, 0) != Opaque || param_type(b, f, 1) != I32)
                            return fail(b, f.name, 3);
                        f.kind = RwlockPreference;
                    }
                    if (previous) {
                        if (!same_c_signature(b, b.functions[previous-1], f)) return fail(b, f.name, 4);
                        next_symbol--;
                        continue;
                    }
                    if (binding || f.kind == RwlockPreference) {
                        next_symbol--; // emitted inline, no undefined Mach-O symbol
                        b.functions[id] = f;
                        continue;
                    }
                    if (word(b, f.name, "main") || word(b, f.name, "puts") ||
                        word(b, f.name, "printf")) return fail(b, f.name, 4);
                    if (word(b, f.name, "malloc")) return fail(b, f.name, 4);
                    if (word(b, f.name, "__error")) {
                        if (f.argc || f.result != I32Pointer) return fail(b, f.name, 3);
                        f.external = 6;
                        next_symbol--;
                    }
                    if (word(b, f.name, "strcmp") || word(b, f.name, "strlen")) {
                        f.external = word(b, f.name, "strcmp") ? 4 : 5;
                        next_symbol--;
                    }
                    for (uint j = 7; j < BuiltinSymbols; j++) {
                        if (word(b, f.name, runtime_symbol(j))) {
                            f.external = ushort(j);
                            next_symbol--;
                            break;
                        }
                    }
                    b.functions[id] = f;
                    continue;
                }
                if (f.kind == Plain && word(b, f.name, "init")) {
                    if (f.argc || f.result || error_kind(f) || f.attributes) return fail(b, f.name, 3);
                    if (initializers == 255) return fail(b, f.name, 11);
                    f.kind = ModuleInit;
                    f.second = uchar(initializers++);
                }
                if (!mod && f.kind == Plain && word(b, f.name, "main")) {
                    if (f.argc || f.result || (f.attributes & RequiresUnsafe)) return fail(b, f.name, 3);
                    st.entry = id;
                }
                if (t[i].kind != '{') return fail(b, i, 3);
                f.body = ++i;
                uint depth = 1;
                while (depth) {
                    if (!t[i].kind) return fail(b, i, 6);
                    if (t[i].kind == Bad) return fail(b, i, 1);
                    if (t[i].kind == '{') depth++;
                    if (t[i].kind == '}') depth--;
                    i++;
                }
                f.end = i - 1;
                if (f.attributes & Disabled) f.body = f.end;
            } else if (st.file_count == 1 && !st.count) {
                // A single script has an implicit main.
                st.entry = 0;
                st.count = 1;
                f.name = f.body = i;
                while (t[i].kind) i++;
                f.end = i;
            } else return fail(b, i, 2);
            if (!instance) f.limit = t[f.end].end * 8;
            b.functions[id] = f;
        }
    }
    if (st.entry == st.capacity) return fail(b, 0, 5);
    if (selections) {
        validate_selections(b);
        if (st.error) return;
    }
    // A named callback can be declared after the binding, in another file.
    if (signal_id) {
        GLOBAL Function &f = b.functions[signal_id-1];
        uint id = param_type(b, f, 1) - CallbackBase;
        Function sig = b.functions[id];
        if (sig.argc != 1 || sig.result || error_kind(sig)) return fail(b, f.name, 3);
        uint arg = param_type(b, sig, 0);
        if (!enum_type(arg) || !word(b, b.functions[arg-EnumBase].name, "Signal"))
            return fail(b, f.name, 3);
        f.result = HandlerBase + id;
    }
    // Forward declarations are now complete. Limit promotion to one level
    // and reject recursive embedding before constructors can call each other.
    for (uint j = embeddings; j; j = b.functions[j-1].pos) {
        Function f = b.functions[j-1];
        uint i = f.body;
        uint inner = read_type(b, i, false, f.file);
        if (b.functions[inner-Record].attributes & (EmbedsRecord | UnionStorage)) return fail(b, f.body, 3);
    }
    if (templates) {
        specialize_calls(b, templates);
        if (st.error) return;
    }
    // Resolve forward calls before inferring the types of dependent constants.
    if (initializers) {
        for (uint j = 0; j < st.count; j++) {
            GLOBAL Function &f = b.functions[j];
            if (f.kind != StartupDecl) continue;
            if (!f.result && f.body == f.name+1) {
                uint after = f.body;
                f.result = read_type(b, after, false, f.file);
                if (!fixed_length(f.result) || after != f.end) return fail(b, f.body, 3);
            }
            if (f.body == f.name+1 && record_value(f.result)) {
                // Constructors, including forward declarations, are now indexed.
                Function decl = b.functions[f.result-Record];
                if (decl.mut_args || decl.offset || (decl.attributes & (UnionStorage | HasPinnedField)) ||
                    ((decl.attributes & NoInit) && file_module(b, decl.file) != file_module(b, f.file)))
                    return fail(b, f.body, 3);
            }
            if (f.result) continue;
            bool array = t[f.body].kind == '[', address = t[f.body].kind == '&';
            uint name = f.body + (array || address ? 1 : 0), mod = file_module(b, f.file);
            if (array && t[name+1].kind == '(' && integer_type(b, name)) {
                f.result = ArrayUnit + integer_type(b, name);
                continue;
            }
            bool external = t[name+1].kind == '.' && word(b, name, "C");
            uint imported = !external && t[name+1].kind == '.' ? qualifier_module(b, f.file, name) : 0;
            if (imported) mod = imported;
            if (external || imported) name += 2;
            uint slot = external ? function_slot(b, name, mod, true) : lookup_slot(b, name, f.file, mod, imported != 0);
            if (slot == table_size(b) || !b.object[slot]) return fail(b, name, 9);
            Function target = b.functions[b.object[slot]-1];
            if (address) {
                if (target.kind != StartupDecl || target.body == target.name+1) return fail(b, name, 18);
                f.result = constant_reference(target.result, Record, t[target.body+1].kind == '{');
                if (!f.result) return fail(b, name, 18);
                continue;
            }
            if (imported && !is_exported(target)) return fail(b, name, 9);
            if (array && t[name+1].kind != '(') {
                if (target.kind != EnumDecl && target.kind != ConstantDecl && target.kind != StartupDecl)
                    return fail(b, name, 18);
                // The referenced constant may itself have a call initializer.
                b.code[f.base] = b.object[slot]-1;
                continue;
            }
            if (target.kind != Plain || target.specialization || !target.result ||
                error_kind(target) || target.second || target.attributes ||
                (array && target.result >= 32*ArrayUnit)) return fail(b, name, 18);
            f.result = target.result + (array ? ArrayUnit : 0);
        }
    }
    // The object size slot is free until layout computes the final byte count.
    st.size = initializers;
    resolve_constants(b);
    if (st.error) return;
    for (uint j = 0; j < st.count; j++) {
        GLOBAL Function &f = b.functions[j];
        if (f.kind != StartupDecl || f.result) continue;
        uint element = b.functions[b.code[f.base]].result;
        if (!element || element >= 32*ArrayUnit) return fail(b, f.body, 18);
        f.result = ArrayUnit + element;
    }
    resolve_enums(b);
}
