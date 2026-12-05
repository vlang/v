## V 0.5.3

*5 Dec 2026*

#### Highlights

- V3 is the default compiler. The V 0.5.2 compatibility fallback and the `-new-compiler` flag
  have been removed.
- Compiler builds reuse more parsed declarations and native objects through the module cache.
  C header preprocessing and declarations are left to the C toolchain.
- VPM supports semantic version ranges, pinned revisions in `v.mod.lock`, and `--locked`
  installs. Projects can also declare development dependencies and a minimum V version.
- `net.http` supports HTTP/2 for clients and servers and opt-in HTTP/3 for clients
  with `-d http3`.
- `sync.arc` provides atomic reference-counted values and weak references. Ownership mode
  also supports borrowed UTF-8 views.
- The release includes native Windows ARM64 binaries.
- The command-string APIs `os.execute` and `os.system` are deprecated. Use `os.exec` and
  `os.system_args` with argument arrays.

#### Improvements in the language

- v: pass the Windows stack size to the linker as `-Wl,--stack=` (#28530)
- v, os: fix Windows vroot resolution and the Windows cgen preparation path (#28590)
- v: explain unsuccessful fallback runs (#28641)
- v: expand environment macros in C directives (#28725)
- v: fix vvet notices in transform and types (#28740)
- v: keep fixture fallback output transparent
- v: route removed compiler module fixtures to compatibility
- v: disable module cache for exact-output fixtures
- v: route legacy parser recovery fixtures to compatibility
- v: use compatibility compiler for legacy diagnostic suites
- v: fix pointer trailing struct argument lowering (#29376)
- v: reduce repeated compiler work and remove C header scans (#29388)
- v: fix cached builds and local macOS CI regressions (#31040)
- v: fix cached native libc type layouts on macOS (#31056)
- v: fix remaining macOS SDK and Linux cross-build CI failures (#31103)
- v: suppress missing DLL dialogs in Windows child tools (#31374)
- v: select the default backend of a project in v.mod (#31995)
- v: stop later project test groups on VTEST_FAIL_FAST (#32031)
- v: retry removing the launcher's private build folder on Windows
- v: serve `-d ownership` compiler builds from a shared ownership compiler
- v: remove the `-new-compiler` option
- v: build the optional compilers once for all values of VFLAGS
- v: compare comptime operators without copying substrings (#33216)

#### V interpreter

- eval: preserve typed map literal entries

#### Checker improvements/fixes

- checker,parser: allow normal types in `$match` branches, report `$zero` type mismatches, stop vfmt
  forcing a newline after `match` (fix #27787, fix #27789, fix #27790) (#27818)
- compiler: fix master CI regressions
- checker: error on empty integer range in for-in loop (#27833)
- checker: detect recursive `.str()` method calls (#27926)
- checker, cgen: fix fixed array struct initialization (#27959)
- checker, cgen: fix three interface regressions (#27960)
- checker: fix option-wrapped function alias returns (#27967)
- checker: fix wrapped fn aliases in multiple returns (#27977)
- compiler: fix five recent option, result, and TCC regressions (#28064)
- checker: report clear error for comma in declaration assignment instead of panicking (#28145)
- v3: fix standalone comptime diagnostics (#27683)
- checker: point option-map or-unwraps at the clone form they need (fix #27867) (#28370)
- checker: reject narrow hard registers next to named intel asm operands (fix #28364) (#28369)
- checker: add an error when `high` overflows `low` in a for-in range  (#27854)
- checker,gen: fix generic type inference from a callback with Result return type (#27679)
- checker: stop reporting four classes of false notice (#28592)
- compiler: skip synthetic unused import diagnostics (#28621)
- checker: allow array.repeat outside unsafe blocks (#28624)
- checker: restore -warn-about-allocs in V3 (#28623)
- checker: count identifiers used only in a skipped compile-time branch (#28593)
- checker: accept returning matches in or blocks (#28645)
- types: add platform-width uint (#28682)
- v3: infer generic method types from nested calls (#28685)
- types: allow vsh scripts to import modules without explicit main (#28713)
- checker: prefer string literal fields over method values (#28717)
- checker: reject duplicate functions in optimized semantic paths (#28767)
- checker: allow entry writes to cloned maps with nested values (#28768)
- checker: fix method calls on string literals and slices of array aliases
- checker: allow backend source overrides
- checker: infer options from none if branches
- checker: restore duplicate function type diagnostics
- checker: validate anonymous function bodies by context
- checker: diagnose conflicting type declarations
- checker: diagnose postfix operators used as values
- checker: preserve statement context through branches
- checker: preserve script import conflict diagnostics
- checker: point builtin redeclarations to type names
- checker: diagnose unknown expression statement names
- checker: diagnose unused top-level names
- checker: reject assignment-valued or fallbacks
- checker: diagnose empty nested or fallbacks
- checker: reject result propagation from options
- checker: reject methods on builtin collection types
- checker: reject flag enum builtin method overrides
- checker: diagnose curly array field initializers
- checker: locate anonymous struct embed errors
- checker: diagnose invalid module type qualifiers
- checker: diagnose invalid struct init module paths
- checker: reject optional aliases wrapped in option
- checker: report void static method misuse
- checker: qualify unknown selective import types
- checker: reject enum shorthand for non-enum operands
- checker: reject functions that shadow selective imports
- checker: diagnose nested nonconstant fixed array sizes
- checker: preserve fixed array diagnostic order
- checker: infer enum shorthand for collection append
- checker: diagnose unused selective imports
- checker: validate interface receiver mutability
- checker: reject multi-return generic struct arguments
- checker: reject by-value recursive structs
- checker: count unresolved selective type uses
- checker: count full import path references
- checker: validate closure captures
- checker: preserve print void diagnostic order
- checker: avoid cascading unknown identifier assignments
- checker: validate comma expression statements individually
- checker: diagnose undefined identifiers in asserts
- checker: track value use through expression wrappers
- checker: preserve parenthesized expression diagnostics
- checker: unwrap parenthesized expression children correctly
- checker: locate unused embedded file values
- checker: remove stale unused expression local
- checker: diagnose unused expressions in comptime loops
- checker: require ORM result handlers
- checker: restore __addr unsafe diagnostic
- checker: restore unhandled result diagnostics
- checker: restore argument count diagnostics
- checker: preserve legacy diagnostic priority
- checker: avoid duplicate array override errors
- checker: validate array count predicate syntax
- checker: restrict implicit option array lifting
- checker: preserve array initializer diagnostic order
- checker: group array sort diagnostics
- checker: validate array insert and append element types
- checker: validate array decompose arity in calls
- checker: ignore embed paths in type diagnostics
- checker: preserve array sort diagnostic order
- checker: order array literal mutation diagnostics
- checker: order immutable reference diagnostics
- checker: order anonymous function parameter errors
- checker: simplify local redefinition diagnostics
- checker: simplify struct field type mismatches
- checker: simplify multi-assignment mismatches
- checker: retain typeless assignment mismatches
- checker: reject implicit int to f32 assignment
- checker: preserve pointer mut parameter diagnostics
- checker: preserve assignment diagnostic order
- checker: diagnose self-referential method receivers
- checker: reject mutation through immutable pointer aliases
- checker: validate generic closure captures
- checker: preserve inline assembly diagnostic order
- checker: validate Intel assembly operand widths
- checker: order struct cast diagnostics
- checker: reject mutation through aliased call results
- checker: validate empty result branch tails
- checker: order sum type string cast diagnostics
- checker: order generic sum type cast diagnostics
- checker: align interface cast diagnostics
- checker: accept matching interface call arguments
- checker: reject generic C and JS declarations
- checker: align recursive alias diagnostics
- checker: validate channel try method arguments
- checker: reject unsafe signed unsigned comparisons
- checker: recover invalid comma declarations
- checker: preserve compile error messages
- checker: report comptime mut pointer argument types
- checker: allow unsigned comparisons with positive literals
- checker: safely read comptime mut parameter types
- checker: order comptime method diagnostics
- checker: order deferred comptime diagnostics
- checker: validate known local comptime matches
- checker: align comptime field assignment error
- checker: preserve rune match range diagnostics
- checker: sort numeric duplicate match cases
- checker: report missing main after semantic errors
- checker: enforce 32-bit implicit int constants
- checker: order pointer operator diagnostics
- checker: reject concrete array interface spreads
- checker: validate field method collisions in parallel
- checker: support implicit mutability mode
- checker: reject runtime enum field values
- checker: preserve option guard diagnostic
- checker: preserve nested block literal warnings
- checker: align call argument mismatch diagnostics
- checker: reject implicit integer enum conversion
- checker: validate enum backing types in parallel
- checker: preserve empty call diagnostic
- checker: order init signature diagnostics
- checker: preserve return mismatch diagnostics
- checker: preserve unknown method diagnostics
- checker: detect bodyless alias methods
- checker: avoid duplicate recursive field errors
- checker: align pointer argument diagnostics
- checker: align mutable pointer argument diagnostics
- checker: honor unsafe blocks for unsafe calls
- checker: order fixed array assignment diagnostics
- checker: reject numeric pointer coercions
- checker: reject implicit integer argument narrowing
- checker: reject concrete sumtype array spreads
- checker: reject Result propagation with option syntax
- checker: reject literal reference arguments
- checker: avoid redundant node references
- checker: reject excess explicit pointer depth
- checker: display mutable arguments as references
- checker: preserve wrapped function return identity
- checker: detect narrow range loop overflow
- checker: order for-in diagnostics consistently
- checker: suppress warnings after invalid function calls
- checker: preserve generic closure diagnostics
- checker: align unmentioned generic diagnostics
- checker: preserve generic function fixture duplicates
- checker: order missing generic declaration errors
- checker: order undefined boolean operands first
- checker: align invalid sumtype variant diagnostics
- checker: preserve lowered method receiver shape
- checker: detect omitted interface generic names
- checker: classify unused parameter captures
- checker: diagnose mutable struct indexing
- checker: defer open generic return fallthrough
- checker: inspect chained generic struct calls
- checker: require variadic forwarding spread
- checker: validate generic struct type arguments early
- checker: allow standalone translated modules
- checker: reject 64-bit integer float coercions
- checker: restore if branch mismatch diagnostics
- checker: run control flow preflight in optimized paths
- checker: restore immutable receiver diagnostics
- checker: align optimized semantic validation
- checker: suppress redundant builtin name errors
- checker: allow byte and rune call arguments
- checker: do not apply invalid mutable smartcasts
- checker: restore unknown function diagnostics
- checker: prioritize module type suggestions
- checker: reject membership tests on strings
- checker: restore unsupported index diagnostics
- checker: restore index setter diagnostic
- checker: restore function interface diagnostic
- checker: require unsafe for value pointer comparisons
- checker: restore option infix diagnostics
- checker: clone filtered type suggestions
- checker: restore interface type test diagnostics
- checker: preserve function aliases in interface signatures
- checker: reject casts between distinct interfaces
- checker: restore unknown field diagnostics
- checker: order multi-return operand diagnostics first
- checker: preserve reserved parameter diagnostic order
- checker: order invalid none operand diagnostics first
- checker: reject casts from option values
- checker: restore nested shared lock diagnostics
- checker: order sql like diagnostics
- checker: reject float literals in f32 map values
- checker: ignore generic arguments in module qualifiers
- checker: allow option payload alias casts
- checker: ignore inaccessible pointers in map values
- checker: detail invalid interface match patterns
- checker: preserve duplicate match else diagnostic order
- checker: restore match branch mismatch diagnostics
- checker: enforce operator operand identities
- checker: order empty struct initialization diagnostics
- checker: reject primitive pointer operator dispatch
- checker: avoid duplicate boolean assignment errors
- checker: detect module name conflicts in nested fixtures
- checker: expand intermediate multi-return arguments
- checker: diagnose optional multi-return branch mismatch
- checker: reject void values in comma expressions
- checker: preserve comma statement diagnostics
- checker: do not infer receivers for function fields
- checker: show implicit mut parameter reference depth
- checker: restore mutable argument diagnostics
- checker: restore mutable receiver diagnostic
- checker: reject escaping implicit mut parameters
- checker: suppress source diagnostics in translated files
- checker: reject empty interface instantiation
- checker: do not propagate interface methods through smartcasts
- checker: restore voidptr expression diagnostic
- checker: order noreturn return diagnostics
- checker: order option alias return diagnostics
- checker: preserve wrapped call argument types
- checker: order option map index diagnostics
- checker: reject as casts on wrapped options
- checker: preserve or block fallback value types
- checker: order optional nil diagnostics
- checker: reject copies from stored option maps
- checker: order unhandled result call diagnostics
- checker: respect fallthrough smartcasts in or blocks
- checker: reject option values in or fallbacks
- checker: preserve ORM interface method order
- checker: accept synthesized ORM query data types
- checker: order invalid declaration target diagnostics
- checker: preserve export collision diagnostic order
- checker: restore reference return diagnostic
- checker: restore non-reference return diagnostic
- checker: reject references to indexed fixed arrays
- checker: restore shared receiver diagnostic
- checker: order shared access diagnostics
- checker: retain shared argument guidance in locks
- checker: allow direct option calls in as casts
- checker: reject unused embedded files in or blocks
- checker: validate unsigned interpolation formats
- checker: order nil struct field diagnostics
- checker: distinguish mutable function field parameters
- checker: reject option values for option pointer fields
- checker: reject generic struct field constructors
- checker: preserve missing reference field order
- checker: enforce sum cast syntax and variants
- checker: restore sumtype common field diagnostics
- checker: reject voidptr structured receiver matches
- checker: clarify pointer alias sumtype guidance
- checker: keep nested sumtype assignments nominal
- checker: preserve static method diagnostic names
- checker: avoid duplicate recursive str errors
- checker: preserve mutable map alias receiver semantics
- checker: preserve template fixture spans
- checker: validate empty sumtype reference fields
- checker: preserve test signature fixture diagnostics
- checker: reserve thread as a variable name
- checker: report invalid anonymous struct embeds twice
- checker: validate optional sumtype cast variants
- checker: preserve optional pointer alias mismatches
- checker: suppress related unused import warnings
- checker: order comptime condition diagnostics
- checker: preserve static names in or block errors
- checker: track fixed array pointer aliases
- checker: require unsafe for local container pointers
- checker: narrow unused selector expression spans
- checker: order wrapped result operation diagnostics
- checker: preserve repeated byte deprecation errors
- checker: stabilize option infix error ordering
- checker: distinguish named anonymous embed errors
- checker: validate JavaScript numeric conversions
- checker: classify underscore names as identifiers
- checker: diagnose unknown compile-time variables
- checker: validate global declarations
- checker: retain inferred global redeclaration notice
- checker: reject global closure captures
- checker: reject global names as method receivers
- checker: diagnose null casts to unknown pointers
- checker: reject sharing global values
- checker: underline disabled global declarations
- checker: preserve fixture array receiver diagnostics
- checker: reject JSON encoding of interface fields
- checker: defer fixture array receiver errors
- checker: defer JSON cgen errors after type errors
- checker: restore standalone array receiver errors
- checker: resolve imported C declarations
- checker: qualify project module diagnostics
- checker: report deprecated module imports
- checker: diagnose unknown imported type casts
- checker: validate selective enum conversions
- checker: validate plain noinit generic instances
- checker: allow promoted private methods
- checker: reject any fields in imported structs
- checker: allow uninitialized C function fields
- checker: reject selectors on private C structs
- checker: support legacy array initializer it
- checker: deduplicate module deprecation warnings
- checker: include pointer marker in unknown cast spans
- checker: preserve imported module paths in diagnostics
- checker: promote constants in sizeof arithmetic
- checker: accept constant integer call arguments
- checker: ignore synthetic embed type qualifiers
- checker: fix generic struct literal module detection (#28808)
- checker: accept imported sum types in match returns
- checker: distinguish fixed arrays from C generics
- checker: allow addressed values in builtin print
- checker: accept initialized embedded reference fields
- checker: accept multiline selective imports
- checker: resolve operators on pointer aliases
- checker: allow element references on array aliases
- checker: enum fix
- checker: accept aliases for inherited operators
- checker: preserve immutable sizeof constants
- ownership: preserve error sentinel const aliases
- checker: allow struct pointer value equality
- checker: allow indexing locked shared references
- checker: allow nested sum aggregate promotion
- checker: allow zero initialized C references
- checker: accept smartcast wrapper payload casts
- checker: allow methods on local element collections
- checker: complete numeric call argument promotion
- checker: allow scoped mutable method callbacks
- checker: accept addressed mutable pointer slots
- checker: allow C string byte comparisons
- checker: resolve labels on multi-init loops
- checker: resolve array initializers with element type
- checker: propagate flag enum infix context
- checker: preserve local unsafe nil call context
- checker: allow fields on C namespace values
- checker: compare unsigned values with constant expressions
- checker: allow generic variadic sum spreads
- checker: accept mutable implementations for mut interfaces
- checker: specialize generic interface implementations
- checker: preserve literal range integer calls
- checker: preserve mutable comptime locals
- checker: resolve generic interface methods in diagnostics
- checker: infer generics from interface implementations
- checker: narrow generic closure capture dependencies
- checker: normalize generic type arguments
- checker: allow contextual f32 map keys
- checker: follow comptime integer literal branches
- checker: accept pointers as interface values
- checker: allow repeated blank import aliases
- checker: resolve imported static function values
- checker: allow safe mixed-sign comparisons
- checker: allow mutable interface type checks
- checker: find interface fields through aliases
- checker: allow voidptr interface reference arguments
- checker: limit mutable interface smartcast errors
- checker: accept implicit str interface implementations
- checker: preserve aliases in interface type patterns
- checker: preserve fixed arrays in inferred maps
- checker: allow contextual option index fallbacks
- checker: propagate flag enum comparison context
- checker: scope deprecated byte diagnostics
- checker: accept terminal optional multi-return branches
- checker: fix required field init of embedded struct literals (#28763)
- checker: accept pointer values for optional pointer args
- checker: preserve optional pointer value arguments
- checker: allow optional sum variant casts
- checker: @ fix
- checker: scoped fields
- checker: allow signed comparisons with sizeof
- checker: resolve escaped keyword locals
- checker: accept diverging return match expressions
- checker: restore u32 sizeof expression type
- checker: ignore offsetof field payload as type
- checker: accept mutable interface implementations
- checker: stage signed integer float assignment fix for review (#28838)
- checker: allow signed integer literal float assignments and remove unapplied patch (#28840)
- checker: contextualize anonymous struct alias casts
- checker: contextualize anonymous struct comparisons
- checker: resolve range index overload returns
- checker: preserve embedded alias receiver names
- checker: accept inferred option void callbacks
- checker: restore translated fixed array pointer assignments
- checker: restore integer infix promotions
- checker: collect nested anonymous unions
- types: preserve implicit main mutation analysis
- checker: retain assertion smartcasts in loops
- checker: allow nested locals to shadow or err
- checker: allow test helpers in test builds
- checker: contextually type signed float literals
- checker: accept prefix array count predicates
- checker: allow integer constants in float assignments
- checker: allow module suffix locals in nested modules
- checker: apply C integer argument compatibility early
- checker: preserve typed integer float assignment checks
- checker: avoid redundant-parentheses warnings for branch hints (#28860)
- v3: keep inferred generic call result types in generic bodies (#28890)
- v3: keep same-named structs from matching interfaces in other modules (#28893)
- checker: fold imported integer const arguments
- checker: preserve left operand type for shifts
- checker: allow byte alias in type comparisons
- checker: ignore synthetic self imports
- checker: apply integer context to C macros
- checker: honor explicitly typed range bounds
- v3: allow pub fields of anon struct fields across modules (#28892)
- driver: errors fix
- types: make ownership return-alias inference terminate on recursive fns (#28937)
- types, driver, markused: keep checker work on the main thread in -d v3_no_parallel builds (#28925)
- v3: reject reading private struct fields of other modules (#28947)
- types: infer enum shorthand types in match branches (#28985)
- types: do not treat every type as an IError payload with -no-builtin (#28931)
- types: infer enum shorthand in conditional comparisons (#28987)
- v3: stop short-name matches of module-qualified and composite types (fix #28952) (#28975)
- checker: infer generic returns from unbound methods (#28999)
- checker: keep array map callback parameters in their own scope (#29046)
- checker: unify imported struct initializer diagnostics (#29009)
- checker: resolve global types after constant initializers (#29024)
- checker: allow interface fields to default to implementing pointers (#29028)
- checker: distinguish returned pointer values from field borrows (#29033)
- checker: distinguish constants from same-named function calls (#29036)
- checker: retain mutable parameter ownership in captured closures (#29037)
- checker: infer enum branch types when appending conditional expressions (#29041)
- checker: distinguish nested-field match conditions (#29043)
- checker: recognize implicit main modules in scripts with imports (#29069)
- checker: distinguish unsigned arithmetic from negative literals (#29079)
- checker: preserve static and borrowed pointer lifetimes (#29084)
- checker: preserve translated C field writes and pointer offsets (#29076)
- types: infer imported generic methods from their receiver (#29018)
- checker: infer mapper results for smart-cast array variants (#29060)
- checker: rename c_struct_decl_fields_subset's small param to avoid MSVC macro collision (#29025)
- checker: allow zeroed reference fields in translated initializers (#29071)
- checker: allow public fields of inferred private return types (#29032)
- checker: preserve interface mutability through casts and conditions (#29056)
- checker: preserve struct references in interface smart casts (#29058)
- checker: cover enum shorthand in collapsed struct call arguments (#28806)
- checker: accept concrete pointers for optional interface arguments (#29055)
- checker: preserve storage rules in translated C files (#29061)
- checker: compare full module identity for self imports (#29015)
- checker: compare complete tuple types in match branches (#29034)
- checker: inspect returned aliases in the callee scope (#29059)
- checker: don't report fns and consts used only in a skipped `$if` branch as unused (#28958)
- checker: keep returned-alias callee views within the worker's node range (#29125)
- checker: resolve imported V methods on C struct receivers (#29068)
- checker: preserve C scalar rules in translated files (#29065)
- checker: resolve escaped enum members and C fields (#29022)
- checker, transform: lock single operations on `shared` maps automatically (#29129)
- checker, transform: report the allocations -warn-about-allocs did not see (#29132)
- checker: fix double Node reference in fixed array slice checks (#29150)
- checker: distinguish copied callback arguments from borrowed storage (#29135)
- checker: report `.wait()` on non-thread arrays, unknown map methods and unknown enum values
  (#28794)
- v3: infer generic types from field-init shorthand in nested calls (fixes #28872) (#28878)
- checker: reject ordered comparisons of operands without a common order (#28854)
- v3: stop the checker recursing forever on a self-referential interface (#29182)
- checker: resolve unqualified os consts in .vsh when re-resolving idents (#29186)
- checker: check map value types and wrapper layers when matching generic type names (#29181)
- types: do not report `$embed_file` call arguments of unused `or` expressions (#29188)
- checker: reject IError messages in error constructors (#29211)
- checker: report hard errors in reachable dependency functions (#29214)
- checker: resolve comptime reflection preflight in its source module (#29218)
- checker: require mutable values for private mut receiver calls (#29221)
- checker: count SQL table references as import usage (#29247)
- types: synchronize interner probes and reservations (#29222)
- types: reject missing qualified enum values in match arms (#29245)
- types: allow module suffix locals with unknown source roots (#29265)
- types: recognize Windows invalid handle pointer constant (#29283)
- checker: count SQL value expressions as import usage (#29312)
- types, transform, cgen: fix 11 new compiler bugs found by building Doom 3 translated by c2v
  (#29298)
- checker: validate portable C for its target without losing branch metadata (#29361)
- types: let a method's receiver belong to it in editor queries (#29352)
- checker: explain how to pass args to `mut param &T` parameters (#29383)
- checker: allow fixed array writes through a mutable copy of an immutable value (#29433)
- checker: bind `err` when a fn-typed local shadows a function name (#29402)
- checker, transform: fix generic regressions exposed by the strconv Numeric constraint (#29444)
- checker: reject nested option types (fix #29418) (#29472)
- checker: leave unreachable standard library bodies unchecked in a build (#29490)
- checker: a comment ending in `...` does not make a struct field a spread (#29502)
- checker: type an array literal from its checked element type (#29488)
- types: cap the ownership prescans instead of hanging (#29501)
- checker: leave the unreachable bodies of `builtin`, `strings` and `strconv` unchecked (#29514)
- checker: enforce noinit across module boundaries (#29537)
- types: preserve wrappers around qualified single-letter structs (#29543)
- checker: preserve wrappers around one-letter concrete types (#29548)
- checker: check script statements after import separators (#29572)
- checker: reject missing mut on comptime pointer arguments (#29545)
- checker: support unbound instance method function values (#29550)
- checker: validate instantiated reflected method arguments (#29556)
- checker: fix spread arguments in reflected method calls (#29603)
- types, transform: preserve lexical generic parameter bindings (#29702)
- types: own semantic payloads retained by the type interner (#29608)
- types: resolve alias methods on their actual receiver (#29660)
- types: check int literal casts against target width (#29662)
- checker: reject optional or fallbacks in struct field values (#29674)
- types: release temporary ownership analysis state (#29720)
- types: preserve variadic function parameter metadata (#29677)
- types: own canonical interner payloads before sharing with readers (#29714)
- checker: fix imported static and instance method name collisions (#29756)
- types: bound scratch allocations during ownership analysis (#29771)
- types: fix broken smartcast (#29776)
- checker: report located errors for test files without active functions (#29787)
- checker: validate parenthesized anonymous call bodies (#29882)
- checker: validate imported reflected arguments in fixture mode (#29853)
- checker: resolve local value types in comptime conditions (#29885)
- types: resolve fields of inferred anonymous struct values (#29919)
- checker: report private members of other modules used in generic function bodies (#30075)
- checker: keep the type that an undeclared C variable takes from its use (#30132)
- checker: reject a null constant used as a reference outside unsafe (#30072)
- checker: reject methods on non-local named types (#30456)
- checker: record cleanup for loop jumps in value branches (#30661)
- types: align deferred cleanup scopes at propagation exits (#30660)
- checker: accept nonallocating boolean operations and string views (#30657)
- checker: drop cached type parse views when the transform installs its cache (#30717)
- types, transform: accept IError constants and borrowed map guards in ownership checks (#30701)
- types: keep value semantics in standard library bodies under -ownership (#30718)
- checker: infer map and callback result types before contextual checking (#30572)
- checker, transform: fix the self-host build after the u32 source type ID merges
- checker: type C.X(v) as the declared C alias, not an opaque C struct (#30786)
- checker, transform: allow `iface is OtherIface` when no type implements both (#30787)
- tests, checker: fix the Compiler CI steps before the V3 unit test stage (#30796)
- checker: keep the anonymous embed diagnostic on the embedded type (#30763)
- types: validate @[attribute] schema declarations (custom attributes, rfcs#35) (#30739)
- types, parser: validate custom attribute uses and support mod.Name (rfcs#35) (#30740)
- checker: check the receiver of builtin array and map method calls (#30727)
- types: hash sum-pattern cache resolution contexts (#30812)
- types: reject map literals and maps whose key or value types differ from the expected map (#30815)
- checker, transform: fix six Compiler CI unit tests (vsh getenv, ORM alias methods, ownership,
  generics) (#30818)
- checker, tests: fix four Compiler CI unit tests (fixed array args, enum values, reflection)
  (#30822)
- checker: preserve heap receiver references in mutable closures (#30594)
- types: retain captured heap receivers through value blocks (#30838)
- types: share soa_structs with the parallel cgen checker fork (#30848)
- checker, transform, cgen: keep builtin consts apart from main consts of the same name (#30849)
- types, transform: restore the unused import warning for a parent of a submodule import; fix two
  stale transform tests (#30861)
- types: reject arrays whose element types differ from the expected array (#30863)
- types, transform: box or reject concrete arrays used as interface arrays (#30867)
- types: a select used as an expression is a bool (#30830)
- checker: keep the inferred type for implicit generic calls in struct-init fields (fix #30823)
  (#30835)
- checker: reject result propagation on map literals (#30590)
- checker, transform, cgen, markused: infer T from thread T arguments of implicit generic calls
  (#30859)
- types: reject array and map casts that reinterpret their elements (#30870)
- checker, parser, cgen, transform, driver: speed up the self-host compile stages (#30874)
- types, driver: report array and map layout errors of generic instances (#30883)
- types: fix unresolved-name cascades, shadowed generic calls, array elements (#30886)
- checker: keep a `defer` inside the `unsafe` block around it (#29985)
- checker, transform, cgen, parser, driver: cut the self-host compile's peak memory (#30881)
- types, transform, driver: keep main's consts out of other modules, check $for bodies and
  program-requested library instances (#30914)
- types, transform, cgen: pass every `mut a ?T` payload by reference (#30937)
- types, transform: check forwarded multi-return container slots like direct returns (#30938)
- types, transform: read `mut a ?T` struct payloads as `?T`, fn literal `or`, generic guard `typeof`
  (#30947)
- types, cgen: copy pass-2 lane types by what they refer to, own the taken builder text without an
  arena (#30948)
- types: inline common CallInfo guards (#30959)
- types: preserve boxed type payloads during scoped promotion (#30977)
- types: avoid source copies in diagnostic span lookup (#30985)
- types: reject inline ORM insert literals with a variable hint (#30922)
- types: compare enum references with enum values (#30926)
- types: explain recursive sum layout errors and migration (#30990)
- types, cmd/v: fix atomic pointer load/store in TypeInterner cache and avoid reserved keyword
  (#31029)
- checker: accept lowercase C enum initializer constants (#31015)
- types, transform: fix sum type narrowing after `=` and `+=` (#31115)
- checker: resolve aliased callback return types (#30998)
- types: resolve sorted_with_compare to the receiver array type (fix #31035) (#31041)
- types: add raw inline assembly template decoder and tokenizer (#31044)
- checker: untyped int literal adopts float alias type in infix expressions (#31057)
- types: treat backend-qualified tests as test files, silence constant-condition notices in tests
  (#31081)
- types: report returned values of the wrong type in generic instances (#31090)
- types, transform: keep a caller's type through imported generic signatures (#31072)
- types: report call arguments of the wrong type in generic instances (#31097)
- types: warn on non-unique labels in raw inline assembly inside functions (#31167)
- types: track owned string pop arguments and refresh ownership fixtures (#31180)
- checker: transfer aggregate closure captures atomically (#31182)
- types: warn on unknown attribute names (custom attributes, rfcs#35) (#31183)
- ci: keep a v -N test vlib/ lane, plus one false-positive notice fix (#31194)
- types: check quoted labels in raw inline assembly (#31221)
- types: avoid interning and decoding type spellings in checker name filters (#31277)
- checker: compare const match cases by name, not by value (#31272)
- types: resolve type spellings by id across the checker (#31286)
- types: keep generic parameters, selective imports and placeholders as spelling ids (#31291)
- types: look up repeated unused-declaration notices in a set (#31276)
- checker: reject AT&T size suffixes that disagree with raw asm operand width (#31198)
- types: union member resolution and narrow-first enforcement for attribute loops (custom
  attributes, rfcs#35) (#31260)
- types: recognize flag module attribute names in warn-first pass (fix #31308) (#31311)
- types: preserve generic returns of local callbacks (#31233)
- types: preserve inferred loop values in generic argument checks (#31232)
- types: preserve caller types in imported composite generic arguments (#31235)
- types: restore unused for-loop variable warnings (#31371)
- types: resolve function aliases in their declaration scope (#31375)
- types: diagnose generic parameters without an inference source (#31471)
- types: avoid racing call flags during signature checks
- ci: fix macOS counter, semaphore, and variadic regressions
- types: validate explicit type arguments to veb.run_at (#31479)
- checker: honor declared C global types before macro inference (#31550)
- checker: recognize opaque C typedef casts from native signatures (#31512)
- checker: unwrap nested aliases when checking struct fields (#31514)
- checker: keep mutable index base types alive after unwrapping (#31541)
- types: resolve instantiated compile-time diagnostics in declaration scope (#31570)
- types: resolve promoted method results before checking call arguments (#31571)
- types: distinguish synthetic embedded-file runtime annotations (#31572)
- types: accept explicitly supplied promoted fields in struct spreads (#31568)
- types: resolve concrete generic interface patterns from their declarations (#31575)
- types: honor public aliases of native C structs (#31627)
- types: check imported enum visibility before resolving members (#31633)
- types: infer selectively imported generic struct literals (#31634)
- types: allow opaque alias fields in native C structs (#31635)
- types: honor unsafe context for mutable flag operations (#31636)
- checker: resolve unsafe attributes by declaration owner (#31763)
- checker: accept qualified enum constants in static initializers (#31786)
- checker: resolve inherited interface methods before free functions (#31789)
- types: preserve parallel node-cache ownership in query views (#31895)
- checker, testing: fix Linux CI option guards and checkpoint races (#31857)
- checker: format deprecation deadlines without CRT date limits (#31915)
- types: reject bytestr and join on arrays of other element types (#32099)
- types: preserve byte mapper results with character literal branches (#32246)
- types: resolve inferred generic fields in bitwise expressions (#32338)
- ci(debug): trace missing constrained generic-body branch witnesses (R7) (#32340)
- checker: preserve constrained generic type-term matches in optimized V (#32380)
- checker: preserve V3 branch witnesses with optimized compiler (#32384)
- types: preserve constrained operator diagnostics in optimized comptime branches (#32386)
- types: compare interner cache owners by pointer identity (#32392)
- types: drop an unused import and allocate a nil slot array in unsafe
- types: let ownership observations read the parameter table through
- types: scan struct fields without copying each one
- checker, transform: call a local function value by its own signature
- checker: let a local function value shadow a function without a body
- checker: let a local closure called with type arguments shadow a function
- types: answer mini-VLS questions about code still being written
- checker: keep a program's struct out of an imported generic of its name
- checker: visit each type once when looking for array accessor operators
- checker: index method names once when summarizing reflected method calls
- checker: fix ownership transfers through calls and returns (#32859)
- checker: copy borrowed scalar fields and retain projected pointer loans (#32884)
- ownership: keep string borrows when reading cached declarations (#32958)
- types: answer array-map storage queries from bodies as checked
- types: bind `$for` variant guards outside the main module
- types: keep same-named globals of different modules apart
- types: find same-named module globals in ownership builds
- types: do not recheck the prototypes of the module cache headers
- types: keep the static method fast paths of selector resolution in monomorphization
- types: stop the interface field proof at option and array fields
- types: read a module function's return type in its own module
- checker: count import uses in skipped $if branches (#33044)
- checker: keep references returned through a Drop receiver within its owner's scope
- checker: let a drop() of a field keep only references that it can release
- checker: reject printing a void call of a script variable, constant or module
- checker: fix mutable function variants in sum types (#33142)
- types: use interned IDs in receiver method indexes (#33211)

#### Parser improvements

- pkgconfig: support static linking (#27869)
- parser: report a clear error for the `if if cond {` typo (fix #27907) (#27919)
- compiler: fix five recent issues in v and v3 (#27966)
- parser: add error for `map` incomplete declaration (#27956)
- parser, v3: show where the conflicting signature is defined in C fn redeclaration errors (#28004)
- all: fix 3 recent issues: vfmt mut-ref params (#28070), spawn option args (#28079), root-folder
  submodule module name (#28074) (#28088)
- parser: support unnamed method receivers (#28355)
- ast, cgen: use AArch64 register names for `asm arm64` (#28375)
- ast, cgen: restore changes lost by arm64 asm update (#28438)
- asm: add raw templates and Intel syntax to v3, fix arm64 register names (#28365)
- ast: remove obsolete arm64 register setup (#28442)
- parser: avoid panic after asm lock prefix (#28009)
- scanner, cgen: fix backslash-escape corruption after \x/\u/\U hex decode (#28385)
- ast, cgen, assign: fix fixed array alias: nested empty init, ref init and reassign (#27969)
- parser: support comma-less array literals (#28635)
- parser: reject invalid assignment expressions (#28683)
- parser, checker: preserve cached header declaration semantics (#28735)
- parser: reject explicit assignment operator overloads
- parser: diagnose deprecated inline sum types
- parser: diagnose channels without element types
- parser: reject misplaced declaration modifiers
- parser: diagnose invalid prefix decrement expressions
- parser: reject internal collection types in user code
- parser: validate array type initializers
- parser: reject atomic blank identifier declarations
- parser: reject embedded fields in C structs
- parser: report missing asm lock instruction at eof
- parser: reject mutable blank identifier declarations
- parser: reject array initializers in generic types
- parser: reject qualified module declarations
- parser: support deprecated trailing mut parameters
- parser: diagnose prefixed comptime for types
- parser: restore compile-time template diagnostics
- parser: diagnose invalid prefix expressions
- parser: diagnose incomplete const declarations
- parser: diagnose incomplete comptime prefixes
- parser: position unterminated blocks at eof
- parser: validate function return type syntax
- parser: validate variadic parameter syntax
- parser: validate map type initializers
- parser: reject fixed array length attributes
- parser: validate for-in loop variables
- parser: validate attribute declarations
- parser: validate generic declarations
- parser: validate type declaration syntax
- parser: validate function type declarations
- parser: validate function parameter syntax
- parser: validate exported and interop functions
- parser: preserve invalid generic return diagnostic
- parser: diagnose nested defer blocks
- parser: diagnose duplicated if conditions
- parser: reject exclusive match ranges
- parser: diagnose missing struct mut section colon
- parser: reject mutable struct field types
- parser: reject operator names on normal functions
- parser: diagnose duplicate operator overloads
- parser: diagnose assignments after lock
- parser: diagnose incomplete selector expressions
- parser: diagnose invalid optional call expressions
- parser: restore incomplete call diagnostics
- parser: restore script declaration ordering diagnostics
- parser: reject empty flag directives
- parser: reject qualified field names
- parser: reject sql as a parameter name
- parser: reject multiple const assignments
- parser: validate deprecated after attributes
- parser: reject reserved global names
- parser: reject extra module names
- parser: diagnose structs without bodies
- parser: diagnose nested unsafe blocks
- parser: avoid cascading eof call diagnostics
- parser: diagnose duplicate interface methods
- parser: diagnose duplicate method declarations
- parser: reject late struct update spreads
- parser: diagnose invalid struct field selectors
- parser: validate embedded struct fields
- parser: avoid cascading embed diagnostics
- parser: recover deprecated map literals
- parser: reject single-letter interface names
- parser: stop malformed generic index recovery early
- parser: reject compound multi-value assignments
- parser: reject option propagation on index expressions
- parser: validate if guard expression forms
- parser: reject if guard binding redefinitions
- parser: diagnose missing match case operands
- parser: reject mixed interop source files
- parser: reject runtime generic type checks
- parser: reject defaults after field attributes
- parser: reject references to arrays
- parser: reject duplicate map key types
- parser: validate comptime reflection kinds
- parser: reject control flow in defer blocks
- parser: limit assignment expression depth
- parser: preserve typeof reflection type suffixes
- parser: reject sql as a match subject
- parser: report folded comptime match conditions
- parser: recover malformed SQL expressions
- parser: preserve template include diagnostics
- compiler: validate select branch keys
- parser: locate invalid select receive operators
- parser: stop invalid option tuple recovery
- parser: allow generic function type aliases
- parser: recover malformed binary power literals
- parser: suppress cascades after invalid characters
- parser: allow generic sum type aliases
- parser: suppress array syntax warnings in generic calls
- parser: preserve mutable comptime match conditions
- parser: preserve malformed const diagnostics
- parser: recognize top-level debugger statements
- parser: avoid script mode for conditional imports (#28799)
- parser: recover malformed module declarations
- parser: diagnose multiple modules in imports
- parser: pass flat nodes without double referencing
- compiler: restore json decode type diagnostics
- parser: preserve full import paths for diagnostics
- parser: track individual pointer prefix positions
- parser: distinguish array fields from embedded attributes
- parser: defer recursive sum fntypes to checker
- parser: capture only local template identifiers
- parser: defer duplicate self aliases to checker
- parser: scope pipe lambda parameters
- parser: suppress pseudo comptime match notices
- parser: deduplicate malformed array warnings
- scanner: warn on trailing-dot float literals
- parser: reject misplaced shebang directives
- parser: recover missing interpolation braces
- parser: quote global EOF diagnostics consistently
- parser: require global declaration types
- parser: recognize invalid qualified struct initializers
- parser: isolate unsafe scope in defer blocks
- parser: normalize extra match branch commas in fmt
- parser: accept multi-pointer fixed array initializers
- parser: reject stray closing parentheses
- compiler: preserve nested C anonymous structs
- parser: allow negative channel send values
- parser: scope implicit err in or blocks
- parser: allow populated typed map literals
- parser: allow array pointers outside struct fields
- parser: preserve nested unsafe nil block scopes
- parser: accept newline before or blocks (#28831)
- parser: stop pointer postfix calls at newlines
- parser: number positional attribute arguments
- parser, checker: stop scanning the whole program per declaration (cmd/v build 100 s+ -> seconds)
  (#28836)
- parser: keep inferred anonymous struct fields mutable
- parser: allow mut as struct field name
- parser: preserve locals in comptime type tests
- parser: recognize bare select receives
- parser: track top-level script locals
- parser: fix false duplicate attribute between struct and field attributes (#28804) (#28847)
- v3: preserve optional wrapper in if guard after none check (#28879)
- parser: keep formatter diagnostics branch-aware
- v3: fix calling fns stored in arrays with `mut &T` params (#28933)
- parser: report an empty expression before `,` instead of emitting `0` (fix #28800) (#28968)
- v3: finish optional if guard wrapper recovery (#28921)
- parser: stop array literals at unexpected closing braces (#28993)
- parser: keep VML generated source positions separate (#28995)
- parser: accept uppercase C function parameter names (#29019)
- parser: scope operator overload checks to the current file (#29020)
- parser: accept array type arguments in json.decode (#29047)
- parser: parse capitalized fields with fixed array types (fix #29113) (#29114)
- parser: support translated C expression forms (#29063)
- v3: fold imported const aliases in fixed-array lengths (#28868)
- parser: reject positional elements in braced array initializers (#29217)
- parser, checker, markused: speed up the self-host stages before C compilation (#29366)
- parser: report unbalanced braces once instead of a wall of errors (#29455)
- parser: `x++` ends the expression before a `[` on the next line (#29503)
- parser: reject `if` conditions that start with a parenthesized `if` (#29509)
- parser: do not index `builtin` for a `sizeof` of one of its types (#29513)
- parser, checker: add @[generated] to relax naming rules for generated code (fix #29413) (#29476)
- parser, flat, token, driver: remove the per-file work that dominated the parse stage (#29516)
- parser, checker, transform: support sum types with named variants (fix #29419) (#29482)
- parser: support per-field struct access modifiers (#29598)
- parser: reject redefinitions of parser builtin functions (#29670)
- parser,fmt: add parse_text and format_text for filesystem-less formatting (#29786)
- parser: accept a newline before a for-in loop body (#29793)
- parser: allow a newline before a grouped expression closing parenthesis (#29903)
- parser: parse `&&` and `&` after an array literal as binary operators (#30131)
- parser: append unescaped comptime strings in bulk (#30356)
- parser: parallelize constant-name collection in scoped worker arenas (#30734)
- compiler: avoid redundant self-host analysis and empty branch snapshots (#30800)
- parser, checker, transform, cgen: compile []shared T locals and parameters; finish
  orm_alias_method_visibility_test (#30854)
- vlang: add the $compile_notice() compile-time directive (#30514)
- parser: a `$if` flag is not a local, so a same-named local no longer defers it (#30952)
- parser: diagnose unsupported shared address arguments (#30927)
- parser, cgen, transform: named constants next to f32/small ints, `5 - -a`, f32 assert digits
  (#31102)
- parser: keep a keyword enum field after a valued field out of its value (fix #31037) (#31042)
- parser, types, transform: accept typeof(expr) as a type (#31086)
- parser, modulecache: remove $vml (#31087)
- parser: end const/global initializers at newline, fix keyword-name ICE (fix #31133) (#31134)
- parser: diagnose unsupported default parameter values (fix #31139) (#31141)
- parser: end struct field defaults at newline, fix keyword fields (fix #31130) (#31131)
- parser: preserve keyword fields after match defaults (#31226)
- parser: name the target mismatch when inline asm cannot be lowered (#31544)
- parser: isolate anonymous function local bindings (#31620)
- parser: diagnose keywords used as variable names (#31863)
- parser, types: support anonymous union literals (#31897)
- parser: retain exports in cached module headers (#31975)
- parser: support raw PowerPC assembly in the C backend (#32077)
- parser: preserve empty PowerPC assembly barriers in C (#32095)
- parser, checker: shorten the critical path of the parse and check stages in a compiler build
  (#32150)
- parser: release unscoped parallel source buffers after AST text retention (#32383)
- parser: call sysconf from an unsafe block in the merge prefault task
- parser: rebuild merged node payloads and line tables on the master
- parser: do not evaluate the conditions after a taken branch in the const prepass
- parser, scanner: replace caret lifetimes with apostrophe syntax (#33109)

#### Compiler internals

- builder: upload a self-contained reproducer for C error bug reports (#27933)
- v3: use as default compiler on macOS (#27963)
- cmd/v: enable unflagged macOS v3 dispatch
- cmd/v: run macOS v3 in process
- v3: speed up embedded compilation
- v3: avoid unused host and sync setup
- v3: use v3 for macOS directory builds
- v3: optimize cached Office builds (#27994)
- v3: fix self-hosting and test suite regressions (#28006)
- v3: make V3 the default compiler on macOS and expand compatibility (#28007)
- cmd/v: restore macOS V3 helpers for cross-generated VC (#28032)
- cmd/v: guard macOS V3 helpers with $if macos to avoid unused-declaration notices (#28048)
- cmd/v: fix macOS self bootstrap (#28060)
- v3: compile cmd/v faster than v1 (#28069)
- v3: fix macOS default compiler CI regressions (#28080)
- v3: add profiling and ownership compatibility fixes (#28100)
- v3: forward ownership define to target builds (#28111)
- v3: add vfmt + `-new-compiler` (in-process V3), fix markused helper pruning (#28124)
- pkgconfig: fix stray empty package name from parse_options arg capture (fixes CI macOS
  pkgconfig_static_test)
- fix: sync v reduce help text with actual flag definitions (#28141)
- v3: clean up transform helpers/inits; cmd/v: fix v3.v bootstrap dispatch on macOS (#28157)
- ci: fix remaining V3 platform failures
- ci: fix cross-platform regressions after V3 rollout
- v3: add self-hosting AST-free fastc backend (#28156)
- cmd/v: keep explicit v3 coutput fixtures on v3
- builder: bound V3 report env values on Windows
- compiler: fix by-ref loops and reproducible macOS builds (#28208)
- compiler: fix remaining V3 and macOS master CI regressions (#28216)
- builder: drop the "source inputs changed" V3 fallback note (#28285)
- v3: reduce FastC link overhead (#28321)
- ci: fix remaining non-FastC master failures (#28327)
- builder: restore Linux cross sysroot include path (#28332)
- ci: fix remaining master failures (#28343)
- v3: restore compatibility routing for cross builds and tools (#28422)
- ci: repair regressions after v3 compatibility routing (#28427)
- builder: rewrite gcc windows paths to short 8.3 names, like tcc (fixes #28126) (#28330)
- cmd: validate explicit C compiler before dispatch (#27871)
- cmd: fix VC bootstrap after Windows compiler validation (#28450)
- scanner: refactor new_plain_scanner to accept file_path and file_base (#27199)
- cmd: dispatch explicit build commands to V3 (#28490)
- pref: prefer system tcc when bundled tcc is unavailable (#28497)
- cmd, v3: forward the child's exit code when V re-executes itself on Windows (#28537)
- v3: promote a batch's specialization tables out of its scratch arena (#28546)
- compiler: restore `-os cross` portable C output, fixing the bootstrapping CI (#28574)
- compiler: fix `-os cross` follow-ups and restore the `-cross` contract `build-vc` checks (#28579)
- compiler: fix driver bootstrap name collision
- compiler: fix the V1 bootstrap C error on the node payload table atomics (#28586)
- compiler: embed `$embed_file` payloads into portable `-os cross` output (#28587)
- compiler: read a neighbour module, a rune escape and a tuple match tail (#28589)
- compiler, x.multiwindow: fix the next two macOS CI failures (#28603)
- cmd/v: preserve exe suffix for staged tools (#28610)
- compiler: refresh version hash during self-build (#28611)
- v3: fix Gitly compilation (#28614)
- v3: finish the outstanding #28568 review fixes (#28594)
- v3: add `-target-libc-headers`, for a target that supplies libc itself (#28578)
- v3: reject a local that shadows a global (#28599)
- cmd/v: declare renameat in generated C (#28633)
- transform: preserve locked generic return types (#28653)
- cmd/v: keep the Windows tool cache helpers buildable with the bundled TinyCC (fix #28650) (#28652)
- cmd/v: show V3 error when fallback is unavailable (#28659)
- driver: allow host clang for macOS Linux checks (#28663)
- cmdexec: return failure when executable is missing (#28661)
- v3: accept the `.exe` that gcc and clang write for the `-o out` link target on Windows (fix
  #28625) (#28658)
- cmd/v: preserve `-assert continues` through the compatibility compiler (#28688)
- cmd/v: keep v self launcher GC-free (#28703)
- cmdexec: fix executable resolution and fallback diagnostic hangs (#28705)
- v3: disable GC for cross compilation (#28704)
- driver: diagnose errors in project-owned submodules (#28707)
- cmdexec: keep timeout active after the process leader exits (#28708)
- cmd/v: forward prefix compiler options to v test (#28710)
- cmd/v: print the original C compiler error before compatibility fallback (#28706)
- cmd/v: print V compiler diagnostics before compatibility fallback (#28715)
- cmd/v: suppress run and script execution during diagnostic replay (#28716)
- cmdexec, vflags: fix inherited-pipe deadlocks and UTF-8 flags (#28718)
- fix(v3): keep branch type of if-expr values with generic calls (#28565)
- v3: resolve selectively imported ORM table types (fix #28576) (#28622)
- v3: use the memory-bounded monomorphize path for every specialization batch (#28702)
- vflags: keep adjacent quoted argument fragments together (#28730)
- compiler: preserve interface auto-str in reflected methods (#28728)
- pref: do not apply the host libc to cross targets (fix musl link errors) (#28514)
- transform: preserve interface pointer argument representation (#28744)
- driver: keep implicit output distinct from extensionless source (#28746)
- errors: match V1 diagnostic colors and preserve them during fallback replay (#28771)
- launcher: only retry C compiler errors with V 0.5.2 (#28772)
- transform: clone storage fields of ordinary appended structs (#28769)
- transform: use noscan allocation for scalar array initializers (#28775)
- driver: retain GC runtime for macOS literal output programs (#28776)
- driver: skip unsupported JavaScript tests on every OS (#28780)
- transform: collect source interface boxes before monomorphization (#28781)
- transform: fix pointer-backed generic iterators
- transform: stringify pointer-backed value receivers
- transform: specialize generic methods on nested fields
- transform: preserve alias casts in sum fields
- transform: resolve methods on generic result values
- transform: infer pointees from mutable pointer locals
- transform: infer raw string literals as strings
- transform: pass mutable sum aliases by reference
- transform: preserve explicit pointer generic arguments
- transform: infer receivers for partial generic method calls
- driver: emit fixture diagnostics without replay headings
- transform: retain bound callbacks in reflected methods (#28786)
- compiler: remove array reference parameters
- compiler: prioritize unused expression diagnostics
- driver: resolve legacy checker fixture modules
- transform: separate receiver and method generics
- scanner: validate character literals
- scanner: reject misplaced numeric separators once
- scanner: align unterminated comment diagnostics
- scanner: report unfinished string origins
- scanner: omit redundant string origin details
- transform: dump heap-promoted locals by value
- driver: restore C compiler flag compatibility
- driver: recognize inline literal println in JS compatibility
- transform: keep qualified enum membership as values
- v3: fix embedded veb context method calls (#28809)
- fastc: use usize for memchr length
- transform: keep thread handles shallow
- fastc: update compact names for v module paths
- fastc: preserve standalone module functions
- fastc: preserve functions without explicit main
- profiler: use explicit allocation size types
- driver: restore cached crun command
- transform: evaluate open slice bases once
- transform: guard array decomposition length
- transform: print bare none in dump
- transform: preserve dump reference semantics
- transform: distinguish generic mut dumps
- transform: preserve interface array element references
- transform: preserve sum casts in dump output
- transform: infer generics through composite aliases
- transform: restore fixed array pointer printing
- transform: stringify multi-level references
- transform: preserve scalar multi-pointer formatting
- driver: honor diagnostic message limits
- driver: preserve parser recovery diagnostics
- driver: fix bundled tcc native object headers (#28816)
- transform: accept alias-equivalent sum casts
- transform: preserve maps in fixed array types
- transform: preserve map guard errors
- transform: specialize generic map literal types
- transform: lower array maps before type conversion
- transform: preserve aliases in reference interpolation
- transform: qualify imported alias string names
- transform: preserve C pointer field formatting
- transform: adapt lowered method receivers
- transform: specialize aggregate match locals
- transform: preserve option payload locals in reflection
- transform: lower retained comptime or branches
- transform: match instantiated generic interfaces
- transform: defer generic pointer type bindings
- transform: qualify nested reflected field types
- transform: preserve shared interface field storage
- transform: preserve concrete generic sum returns
- transform: lower IError none comparisons safely
- transform: handle missing propagation error nodes
- transform: preserve mutable fn literal parameters
- compiler: preserve explicit mutable pointer reads
- transform: pack bare arrays in variadic calls
- transform: dereference generic mut pointer interface boxes
- compiler: preserve generic pointer defaults
- transform: preserve heap-backed pointer addresses
- compiler: retain nested generic str methods
- compiler: infer reflected prefixed generic args
- transform: retain generic match branch smartcasts
- transform: recheck generic function field results
- transform: preserve reflected types in idx tests
- transform: resolve uncached generic function values
- transform: resolve generic calls in interpolation
- transform: lower signed decimal interpolation
- transform: clear provisional selector types
- transform: preserve exact generic receiver methods
- driver: cache equivalent default compiler aliases
- transform: resolve embedded interface default methods
- compiler: support pointer interface smartcasts
- transform: share mutable interface field sources
- transform: preserve aliases in for-in bindings
- transform: retain pointer elements in mutable loops
- transform: dereference negated mutable loop bindings
- transform: own generic signature metadata
- driver: keep cache hints out of run output
- transform: preserve shadowed match result slots
- transform: preserve aliases in option payload strings
- transform: auto-heap self-referential options
- driver: invalidate cache when compiler changes
- markused: retain cached enum stringifiers
- transform: preserve dump smartcast payloads
- transform: format optional payload values
- transform: preserve unchecked option casts
- compiler: wrap mutable optional pointer arguments
- compiler: refine options after payload assignment
- transform: preserve pointer function typeof display
- transform: != fix
- transform: avoid repacking variadic tails (#28830)
- driver: compare C compiler executables by resolved path, not dev/inode (fix #28832) (#28833)
- transform: unwrap optional values in else expressions
- transform: preserve none for optional pointer fields
- transform: preserve aliases when referencing options
- transform: unwrap optional sum variants for none checks
- transform: avoid rewrapping smartcast option loops
- transform: preserve smartcast optional returns
- transform: preserve explicit pointer string calls
- transform: stringify fixed array references
- transform: keep shared heap wrappers intact
- transform: track array storage in circular strings
- transform: retain option interface names
- transform: mutate mutable pointer values
- pref: prioritize define-qualified file suffixes
- driver: include implicit main sources in tests
- cmd/v: route build-module to compatibility compiler
- modulecache: preserve trusted header metadata
- driver: support running source from stdin
- builder: restrict macOS shared library exports
- transform: specialize generic offsetof types
- markused: retain generic offsetof structs
- driver: restore -n notice suppression (#28839)
- cmdexec: pass PeekNamedPipe its byte count as voidptr, fixing gcc builds on Windows (#28741)
- v3: run the compiler phases and -prod C compilation in parallel on Windows (#28686)
- compiler: specialize generic fixed array lengths
- transform: push array sum variants as values
- compiler: forward variadic parameters to methods
- compiler: preserve translated pointer indexing
- compiler: preserve mutable builtin pointer values
- transform: preserve nested aliases in typeof metadata
- compiler: route mini VLS through compatibility frontend
- transform: compile self tests with V3 on macOS
- transform: resolve nested map key aliases
- transform: finish late generic method reachability
- driver: restore macos linux cross compilation
- transform: own cached generic module names (#28850)
- transform: fix generic callback aliases (#28848)
- cmd/v: export the build facts and defines to the test runner again (#28801)
- v3: cut self-host serial stage work and rebalance worker pools (#28899)
- transform: preserve interface storage for repeated type checks
- transform: retain sum equality helper source scope
- transform: retain json2 decode generic result type
- transform: retain local generic call arguments
- transform: bulk append recursive sum array results
- v3: promote scoped batch specialization names before freeing the arena (#28915)
- v3: wait for in-flight completion pushes before a pool batch returns (#28928)
- scanner: accept octal and multi-byte escapes in rune literals (fix #28880) (#28882)
- transform: keep escaped `${` literal in interpolated strings (#28942)
- v3: keep same-named types from using str methods of other modules (#28936)
- driver: fix vfmt of the module cache condition (#28953)
- all: fix Linux CI failures across the compiler, runtime and tests
- flat, driver, gen/c: resolve each source path once per build (#28950)
- compiler: treat `foo_test.<arch>.v` as a test file in every stage (fix #28736) (#28737)
- driver, types: judge cached module headers by their original sources (fix scripts and global
  shadowing next to a warm module cache) (#28963)
- v3: keep the module of selectively imported generics in global types (#28946)
- v3: drop outer `err` smartcasts inside nested or/else blocks (fix #28824) (#28961)
- v3: keep one module identity for a directory imported through different paths (fix #28810)
  (#28967)
- cmdexec: include <sys/poll.h> on glibc Linux (fix `-os linux` cross compilation from macOS)
  (#28959)
- workers: record Windows worker thread ids instead of calling GetThreadId (#28964)
- transform, ci: fix the macOS CI (lost in-place annotations from clone workers, self-test timeout,
  mysql test) (#28980)
- v3: accept capture-free lambdas with -no-closures (#28932)
- v3: drop explicit type args when calling a generic fn value (fix #28945) (#28979)
- transform: avoid field-name collisions for bound methods (#28787)
- v3: cache BSD production self-build objects (#28485)
- cmdexec: give capture-only commands EOF on stdin (#28756)
- v3: store large `$embed_file` payloads through the assembler's `.incbin` (port of #27438) (#29007)
- v3: index type aliases by short name and reuse signature parse views (#29081)
- cmd/v: classify compatibility JavaScript test exits correctly (#29013)
- transform: preserve optional types through nested embeds (#29016)
- transform: bind SQL values to array callback elements (#29017)
- transform: preserve generic caller type identity across modules (#29021)
- transform: preserve labels on filtered iterable loops (#29030)
- transform: preserve ordinary enum methods across module homonyms (#29031)
- transform: preserve storage for common sum-type fields (#29035)
- transform: preserve sibling fields in nested embed initializers (#29045)
- transform: preserve fixed array shape through map calls (#29050)
- transform: retain smartcast projections for interface field calls (#29070)
- compiler: preserve escaped interpolation in interpolated strings (#28842)
- driver: preserve native compiler options and their operands (#28743)
- compiler: restore Windows executable icon flags in V3 (#29097)
- transform: retain dependencies of lifted generic callbacks (#29049)
- transform: preserve variadic generic method signatures (#29051)
- transform: qualify inferred generic arguments in the call file (#29064)
- transform: resolve imported callback signatures in their declaring files (#29078)
- transform: resolve generic array element types before membership lowering (#29075)
- compiler: preserve translated pointer alias parameter slots (#29088)
- transform: retain postfix integer values in interpolation (#29089)
- compiler: preserve reference storage for struct updates (#29074)
- transform: preserve fixed-array element temporary scopes (#29090)
- driver: report a failed implicit tcc build before regenerating it (#28972)
- driver, gen/c: resolve the remaining source paths through the table (#28984)
- transform: propagate IError tails from conditional returns (#29072)
- transform: initialize defaults in nested generic fields (#29066)
- transform: compare specialized callback types semantically (#29040)
- v3: insert missing outer keys when mutating through nested map indexes (fix #28951) (#28976)
- transform: infer generic receiver returns after tuple unwrapping (#29048)
- transform: preserve closures stored through pointer fields (#28998)
- transform: use current local storage for struct string conversion (#29023)
- markused: retain methods reached through generic factories (#29053)
- v3: make a command that cannot start a failing result, not a hard abort (#28538)
- v3: discard cache entries the C toolchain rejects, and retry (#28531)
- driver: hide unexported symbols in Linux shared libraries (#28749) (#28789)
- modulecache: implement file metadata on Windows (#28926)
- v3: raise default parallel C compile jobs (#28845)
- driver: resolve 4 more source paths through the table, dedupe seed_initial_modules (#29108)
- Revert "driver: resolve 4 more source paths through the table, dedupe seed_initial_modules
  (#29108)"
- transform: keep writes through fixed array slices in loops and element stores (#29133)
- v3: keep `volatile` on struct fields in the generated C (#29136)
- vls: support in V3: diagnostics server, -line-info answers, unused declarations, `err` scope,
  unhandled Results (#28973)
- v3: add a runtime data race detector (`-race`), like Go's (#29139)
- all: make macOS CI pass, fix compiler bugs found on the way (#29142)
- transform: lower static method fn values to the function itself (#29131)
- v3: stop re-reading released worker args in the monomorphize merges (#28700)
- all: fix the remaining macOS CI failures after #29142 (#29162)
- v3: keep imported enums scalar during default clone (#28907)
- v3: pass dynamic array data pointers without autoref (#28903)
- v3: restore -raw-vsh-tmp-prefix for scripts without the .vsh extension (#28918)
- transform : prefer declaring-module consts over homonymous globals (fix #29026) (#29116)
- v.diagserver: guard prctl so vc/v.c builds on macOS again (#29176)
- transform: keep main types in imported generics reached via comptime fields (#29184)
- driver: never default to TCC for a Windows -prod build (#29185)
- driver: exclude implicit TCC from Windows race build facts (#29205)
- transform: fix `f(mut &local)`: no heap move for scalar results, the right pointer for a heap
  local (#29223)
- transform: preserve smartcast interface values when appending arrays (#29216)
- driver: preserve local receiver types when restoring C functions (#29219)
- cmd/v: reuse the Windows local app data fallback cache (#29215)
- transform: preserve escaping binding storage in generated scopes (#29195)
- v.vmod: accept legacy dependency map syntax (#29249)
- driver: report missing bundled Boehm GC libraries before linking (#29261)
- transform: preserve mutable receivers of embedded interfaces (#29282)
- driver: report checker errors in compiler builds (#29299)
- transform: preserve promoted value sizes in sizeof (#29313)
- transform: bind receiver generic params when a method declares none (#29315)
- driver: let an external test module import the module it tests (#29317)
- driver: preserve native C source language and recognize .C as C++ (#29259)
- driver: link imported libraries after native objects (#29318)
- cmd/v: scope tool cache helpers to tests and Windows (#29323)
- ownership: repair autofree compiler builds and preallocated box cleanup (#29287)
- v3: constraints on type parameters, editor answers in generic code, faster checks for editors
  (#29254)
- transform: fix void option and result unwrapping (#29333)
- compiler: avoid repeated work during self builds (#29330)
- transform: bound comptime monomorphization memory (#29334)
- feature: add build flag `-memory-limit` (#29335)
- transform, cgen: speed up self-host transform, restore its memory, trim serial cgen work (#29358)
- docs: document `v mcp` and `v skills` in `v help` (#29350)
- transform: don't forward Result wrappers when payload types only share a short name (fix #29338)
  (#29351)
- cmd/v: let the V1 fallback find MSYS2's make on Windows (#29369)
- ownership: compile ripgrep with borrowed APIs and stable stream storage (#29336)
- driver: validate memory-limit values and dispatch prefix commands (#29342)
- markused: keep array literal constructors for hello world on glibc Linux (#29407)
- docs: add a `v help vsh` topic (#29401)
- transform: report `$if` conditions in `$for` loops that cannot be evaluated (#29391)
- strconv: use generic constraints for format_thousands (#29396)
- transform: make `method.attrs` free in `$for` loops (#29404)
- transform: do not declare a discarded or void if-guard binding in value form (#29458)
- v3: keep the array form for long `$embed_file` payloads under Windows TCC (#29425)
- driver: avoid scanning compiler sources for cache keys (#29454)
- driver, modulecache: track nested includes with spaces after # and keep static-state headers
  uncached (#29457)
- transform: a qualified struct lookup must not answer with another module's homonym (#29460)
- cmd/v: keep the tool cache working with a umask of 002 (#29437)
- transform: capture another module's field type by its canonical name (#29461)
- scanner, parser: support `#line` directives in V source (fix #29414) (#29471)
- transform: `[]mod.T` is not `T` when resolving an array's builtin field (#29506)
- scanner: ignore a leading UTF-8 byte order mark (#29523)
- transform: preserve canonical module types in comptime reflection (#29525)
- tests: an integer array is not an enum array in a specialization either (#29532)
- transform: size a worker region for the branches of a dense `match` (#29530)
- transform: preserve IError storage for imported pointer casts (#29541)
- transform: print distinct recursive sum payloads fully (#29542)
- driver: show the cause of explicit TinyCC fallback (#29558)
- launcher: reject current compiler binaries as V1 fallbacks (#29560)
- driver: include module sources for test-only subdirectories (#29559)
- transform: fix string conversion of fixed rune arrays (#29557)
- driver: set up INCLUDE and LIB for -cc msvc outside a Developer Command Prompt (#29568)
- driver: select implicit tcc fallback before expensive lowering (#29564)
- transform: keep scalar fixed-array borrows on the stack (#29546)
- transform: print recursive sum values without false cycles (#29547)
- cmd/v: prevent Windows tool cache entry replacement (#29552)
- transform: fold pure scalar string calls with literal operands (#29601)
- driver: detach transient smartcasts before code generation (#29602)
- compiler: fix hello-world array helper and fallback restart arguments (#29727)
- skills: install a skill in one step, so a failure cannot leave half of it (#29687)
- transform: preserve generic reference results in voidptr arguments (#29692)
- transform: preserve references from nested generic calls (#29700)
- v3: use the str of an alias returned from another module (#29609)
- v3: bind the it of array methods to the alias of the elements (#29610)
- v3: sort with the < of an alias (#29611)
- v3: read a heap-moved alias once in string interpolation (#29612)
- driver: report inline asm under -cc msvc as a V error (#29617)
- compiler: fix macOS CI regressions (#29684)
- transform: preserve callable bindings shadowing generic methods (#29659)
- transform: preserve parameterized typeof metadata across modules (#29676)
- transform: reject struct keys in specialized generic maps (#29716)
- transform: preserve caller modules in foreign generic fields (#29717)
- transform: resolve generic callable bindings before module functions (#29661)
- transform: preserve generic pointer str method results (#29663)
- generics: preserve function type placeholders across modules (#29664)
- transform: lift function literals in referenced constants (#29668)
- transform: retain nominal aliases in generic expressions (#29672)
- transform: qualify special strings.Builder method lowering (#29673)
- transform: preserve nested generic module type ownership (#29675)
- driver: fix -show-timings producing no output (#29740)
- transform: avoid whole-AST binding scans during generic specialization (#29762)
- wasm: restore backend through shared SSA pipeline (#29742)
- transform: print voidptr values through str() (#29767)
- compiler: fix macOS CI regressions (#29775)
- transform: retain delete_last helper for late array calls (#29781)
- transform: look for a reassigned local only where its binding is in scope (#29784)
- transform: keep const array storage cache private to monomorph workers (#29785)
- transform: skip shadow analysis for calls without generic candidates (#29794)
- fix: v fmt indent anonymous unions (#29797)
- fastc: support array/map literals and membership in ordinary programs (#29795)
- transform: preserve builtin array header field types (#29844)
- transform: infer captured pointer receiver type arguments (#29867)
- transform: preserve local parameter types when inferring function values (#29906)
- cache: invalidate C objects when forced headers change (#29921)
- modulecache: own constants and emit cached declarations on demand (#29894)
- embed_file, parser: keep the C prelude of `v` whole after its sources change (#30016)
- transform: lower a function body only once (#29971)
- compiler: report a truncated manual stdlib header before generating C (#30033)
- driver: select diagnostic mode for module fixtures (#29845)
- modulecache: preserve const literal storage during runtime rewrites (#29914)
- transform: qualify generic base when locking a colliding main type argument (#30023)
- transform: preserve caller types in generic array alias returns (#30032)
- driver: detect generic calls in cached compiler-build libraries (#30025)
- driver: preserve checker metadata for parallel cached builds (#30031)
- driver: keep expected native compiler selection quiet (#30110)
- transform: reuse reflected loop index across serial generic batches (#30102)
- transform: resolve generic slice loops from container types (#30108)
- transform: preserve alias comparators for literal sorted receivers (#30087)
- driver: honor precise Boehm allocation flag in V3 (#30080)
- transform: avoid heap copies for pointer-field fixed arrays (#30078)
- transform: lower a call to a generic function used in a string interpolation (#30076)
- driver: link the cached dev dylib instead of module objects too (#30073)
- driver, modulecache, cgen: faster warm cached builds: restore unchanged executables, leave
  unreferenced cached functions out, cache the TinyCC prelude (#30011)
- driver: support -e and -http in the new compiler (#30103)
- transform: fix the ... spread being ignored when an array is appended (#30209)
- transform: borrow fixed-array storage handed on through pointer params and generic callers
  (#30204)
- transform: honor explicit spread in interface array appends (#30210)
- v up: deduplicate equivalent module cache refreshes (#30214)
- modulecache: group struct field attributes in cached headers (#30216)
- v up: report cache refresh modes and progress (#30218)
- transform: preserve closure types containing imported sums (#30121)
- driver: reject MSVC for non-Windows targets (#30123)
- driver: keep requested C path when adding Windows exe suffix (#30122)
- transform: a string literal does not name the alias its text spells (#30222)
- driver: stop loading builtin.closure in every program (#30223)
- v up: stop synthetic refresh after caching module objects (#30224)
- v up: reuse unchanged module objects across compiler updates (#30237)
- driver: fingerprint native runtime helpers and restore cache coverage (#30250)
- driver: fix the Windows trace path; keep library bodies only for V_CHECK_LIBRARY_BODIES=all
  (#30257)
- modulecache, transform: reuse declaration indexes during V3 compilation (#30254)
- transform: preserve inferred generic array types in conditionals (#30105)
- compiler: reuse AST storage and contextual type queries (#30271)
- driver: replace an existing -parallel-cc cache object on Windows (#30009)
- markused: finish library convergence without a second reachability pass (#30372)
- fastc: compile loom2v and restore repeated self-builds (#30280)
- transform, checker, errors: skip lookups that cannot match while lowering function bodies (#30417)
- markused: reuse checked types and dependency scans (#30451)
- markused: avoid eager scans of unchecked library bodies (#30457)
- transform: stop repeating settled work while lowering identifiers, mapping node contexts and
  checking interpolations (#30459)
- cmd/v: strip every -v3-internal- flag before the v1-fallback retry (#30429)
- transform: skip monomorph scan work that cannot match (#30452)
- transform: keep the tree in its own arena while specializing, and shorten the whole-tree scans of
  monomorphization (#30468)
- make did in fact not have anything to do with this (#30472)
- fastc: never rename a constant inside a string literal (#30502)
- fastc: pass function values as the pointers they are (#30505)
- doc: -m32/-m64 are not V compiler options in build-c help (#30374)
- fastc: instantiate generics called with mut arguments; report a call that reaches a stub (#30503)
- fastc: fix Linux full-runtime project builds (#30426)
- fastc: pass a mut value to a mut interface parameter by reference (#30504)
- fastc: build programs on glibc Linux (#30500)
- flat: release wide text probe scratch after interning (#30515)
- driver: preserve machine code and stage MSVC object output (#29916)
- driver: share monolithic TCC flags with -dump-c-flags (#29918)
- compiler: show migration guidance for -b native (#30526)
- transform: test used functions and recorded specialization arguments with fewer lookups (#30532)
- fastc: constructs blobly_emb's code generators use (#30524)
- fastc: run _test.v files (#30525)
- fastc: accept nil where V3 does when building with the real vlib (#30522)
- fastc: format floats in interpolations as the C backend does (#30523)
- cmdexec: poll without declaring struct pollfd (#30543)
- fastc: the constructs blobly_emb's unit tests use (#30529)
- fastc: compile native C sources in macOS parallel links (#30557)
- fastc: gettid on older glibc, constants inside interpolated field defaults, generics shadowed by
  parameters (#30544)
- fastc: bootstrap the full V compiler across generations (#30530)
- v3: carry u32 source type IDs through parsing and type queries (#30563)
- v3: carry u32 source type IDs through compiler dataflow (#30636)
- flat: avoid locking existing source type spellings (#30639)
- transform: keep select branch statement preludes in scope (#30602)
- fastc: accept nil in concrete pointer contexts (#30650)
- transform: invalidate scalar folding when a local address escapes (#30601)
- fastc: fix function arrays, fixed array membership and bootstrap defaults (#30652)
- transform: preserve borrow summaries in reflected method calls (#30655)
- fastc: compile freestanding Vinix kernels for ARM64 and AMD64 (#30637)
- v3: complete numeric source type dataflow (#30669)
- modulecache: keep #flag paths with spaces as one argument in cached headers (#30700)
- cmd/v: explain why no tool cache folder can be used (#30713)
- cmd/v: honour VTOOLS_NO_CACHE for the ownership compiler (#30714)
- transform: share prepared type bindings across scoped workers (#30735)
- cmd/v: keep a default tool cache usable when / is writable by others (#30715)
- transform: start monomorphization from transform-stage results and resume its passes (#30664)
- transform: cut more fixed monomorphization costs (ignored set, AST headroom, direct emission, node
  contexts) (#30665)
- transform: more exact monomorphization cuts (refresh callees, decl index, box test memo, index
  operators) (#30736)
- fastc: reject conditions that start with another if expression (#30676)
- driver: reserve the cgen release-thread handles outside cgen_scope (#30752)
- driver: run the bundled tcc for -cg builds on Windows instead of regenerating for gcc (#30751)
- transform: lower interface pointer match values before conversion (#30446) (#30588)
- transform: preserve interface pointer match targets (#30760)
- v.debug: keep debugger type names as strings (#30776)
- modulecache: keep split string literal definitions whole (#30772)
- reflection: compare kinds with .sum_type in get_sum_types (#30778)
- driver: keep the pruned-declaration -Werror out of module object keys (#30782)
- driver: fix the -os windows exit crash, build -os windows with MinGW amd64 by default (#30784)
- driver: reject an MSVC-target clang on Windows with a clear diagnostic (#30687)
- driver: parse skipped backend modules that a program imports indirectly (#30789)
- transform: keep in-place rewrites off source nodes that are reused (#30797)
- vmod: keep the manifest scanner peek inside the string (#30747)
- cmd/v: let vfmt keep the -b native alias it maps onto the C formatter (#30749)
- vmod: keep repo_branch and both quote kinds across an encode round trip (#30748)
- fastc: fix programs that compile to wrong code (#30646)
- driver: compile the dev-run program unit without -D__TINYC__ (#30723)
- fastc: compile a program file named on its own alone, as the C backend does (#30648)
- fastc: reduce full compiler build memory and latency (#30670)
- fastc: preserve successful pointer Result payloads (#30813)
- compiler: fix seven Compiler CI unit tests (parser, markused, driver) (#30816)
- transform: fix unsafe value-match casts, index base order and fixed-array insert; update stale
  compiler tests (#30814)
- transform: avoid allocations for smartcast misses (#30841)
- transform: treat a typeless field as an embed again (#30847)
- transform, types, driver: fix review_transform_regressions_test bugs and stale cases (#30846)
- transform: keep the V callees of prelude helpers called from specialized bodies (#30850)
- transform: avoid copying consumed fresh tree values during array append (#30583)
- transform: read type_name() of a heap-escaped sum type local as a value (#30872)
- cmd/v: reuse tool_cache_home_candidate in tool_cache_default_candidates (#30876)
- transform: preserve generic result types when boxing interfaces (#30570)
- transform: evaluate assert messages only on failure (#30584)
- driver: clean C build directories before cache restarts (#30585)
- driver: forward termination signals to run children (#30586)
- markused, types, driver: fix the last review_transform_regressions_test failures (#30882)
- cmd/v, tests, ci: reuse one V3 in the unit tests and shard them across a CI matrix (#30884)
- fastc: type `ptr[i]` on a `&string` as a string, not a byte (#30885)
- fastc, types: restore the FastC self-build of cmd/v, index mut string bindings as bytes (#30895)
- driver, types, parser: check generic instances without fork, report container type mismatches,
  parse map casts (#30898)
- cmd/v: forward prefix compiler options to v watch (#30281)
- workers: declare the functions of pthread_helper.o with @[c_extern] (#30284)
- driver, parser, checker: read each source once and stop repeating file system queries (#29798)
- compiler: repair warm module-cache builds and reflection metadata (#29891)
- transform: validate generic numeric fields and preserve initializer order (#29884)
- fastc: lower compound assignments on map entries, keep spawn calls in appends, emit `$` for `\$`
  (#30932)
- transform, types: copy fixed array multi-return slots, reject fixed array elements as dynamic ones
  (#30951)
- fastc, transform: detach spawn statements again, specialize generic `**` overloads, fix FastC
  miscompiles found through fastc_test.v (#30954)
- transform, types: convert option payloads, reject mismatched channel and function value layouts
  (#30955)
- fastc: read narrowed scalar members as values, store assignments to narrowed members, type
  explicit generic multi-return locals, compare bitwise mixed-sign operands by value (#30958)
- v3: represent sum types as tagged unions (#29578)
- transform: name `mut a ?T` parameters `?&T` in `typeof`, bind `if mut v := a` to the caller's
  payload under a smartcast and as a value (#30979)
- transform: compare hoisted f32 operands against negated float literals as f32 (#30980)
- fastc: print sum values and values without str(), name main-module functions main__<name>, lower
  ** and **= (#30983)
- transform: retain addressed elements of temporary sum arrays (#30984)
- transform: use type operands for alignment queries (#30974)
- transform: keep the resolved interface type on boxed explicit casts (#30969)
- driver: rebuild from sources when the C compiler rejects an incrementally restored program
  (#30946)
- transform: keep generic templates ignored as used functions grow (#30930)
- transform: a snapshotted receiver keeps its pointer alias (#30964)
- transform: keep local structs ahead of foreign enum stringifiers (#30931)
- transform: preserve lexical ownership scopes in match lowering (#30920)
- transform: preserve mutable map receiver pointer types in getters (#30921)
- transform: avoid false escapes of by-value parameters (#30928)
- driver: preserve cached module identities across import waves (#30929)
- transform: resolve channel try methods in generic specializations (#31024)
- transform: preserve mutable if-guard bindings (#31023)
- transform: restrict join_path lowering to os (#31022)
- transform: infer generic arguments before optional destinations (#31021)
- transform: preserve local types in generic field loops (#31020)
- transform: avoid double boxing parenthesized optional interfaces (#31014)
- transform: fix enum alias field string conversion (#31013)
- v3: cache the compiler modules that the tests of the compiler import (#31069)
- compiler: retain numeric source type IDs through lookup paths (#31043)
- compiler: extend u32 type spelling dataflow through resolution and lowering (#31132)
- driver: support `-dump-modules` and `-dump-defines` (fix vab CI) (#31117)
- transform, types: convert fixed array field inits to interface arrays; reject numbers behind
  pointers stored differently (#31095)
- generics: fix `mut a ?&T` instances, `typeof` smartcasts, guards (#31116)
- fastc: declare vlib native helpers like cgen does (#31123)
- fastc: declare thread handle types at `.wait()` sites too (#31124)
- fastc, v3 tests: fix three Linux V3-shard failures on master (#31135)
- driver, ci: fix Linux Objective-C link failures in the V3 unit shards (#31137)
- vet, types: fix the musl CI jobs (vet `$if` branches, library exports exempting no-main programs)
  (#31096)
- fastc: match cgen for printing, typeof names, numeric promotion, `**` and generic struct operators
  (#31114)
- compiler: reduce repeated work in self-compilation hot paths (#31109)
- driver: release the fallback marker before a child build takes over (#31049)
- driver: read C dependency lists with CRLF line ends (#31050)
- transform: compare a caller's struct fields in imported generic equality (#31073)
- transform: keep the interface variant of a heap smartcast sum value (#31091)
- transform: keep by-value parameters on the stack for pointer receivers (#31092)
- transform: accept integer arguments to float parameters in specializations (#31094)
- v.migrations: add partial indexes support (#31112)
- driver: enable cross_compile for the bundled Linux sysroot (#31140)
- v.help: add help topics for compress, cover, should-compile-all, sqlite and the test-* tools
  (#31149)
- v.help: forward clean, diff, quest, timeout and vlib-docs help topics to tools' --help (#31150)
- driver: reuse diagnostic state when printing type errors (#31156)
- compiler: carry type operands as u32 and cache syntax queries (#31153)
- compiler: speed up large generic builds (#31027) (#31033)
- launcher: keep fallback installation progress out of fixture diagnostics (#31158)
- wasm: fold repeat/index/split and array-of-scalars text for the wasm tour (#31059)
- transform: publish all scoped node payload metadata (#31169)
- transform: preserve lexical ownership scopes during map cleanup (#31177)
- transform: retain borrowed clone decisions in array initializers (#31179)
- transform: avoid repeated full-AST result type refreshes during monomorphization (#31185)
- transform: preserve nested array initializer clone decisions (#31222)
- driver: remove implicit test binaries after execution (#31236)
- transform: avoid folding array text after storage escapes (#31234)
- compiler: keep structural type queries in numeric dataflow (#31237)
- compiler: cut self-compilation instructions by ~7% (#31266)
- fastc: fix production PGO self-build training (#31269)
- transform: invalidate receiver-method misses on checker-only registrations (#31270)
- compiler: use numeric keys for nominal type registries (#31271)
- ci: fix the macOS CI failures on macOS 27 (#31289)
- driver: keep the race runtime in -race builds of literal output programs (#31293)
- transform: fix generic function-value review findings from #31237 (#31264)
- transform: copy a mut param picked by an if expression (#31209)
- v.migrations: add table options to CREATE TABLE (#31242)
- transform: materialize attribute schemas as typed structs in attributes loops (custom attributes,
  rfcs#35) (#31201)
- driver: report missing native libraries before compatibility fallback (#31361)
- driver: bound cold-cache dependency and header preparation costs (#31357)
- fastc: accept a separate `-l <lib>` operand in `#flag` directives (#31341)
- transform: keep the declared result of an anonymous fn that returns a fn (#31359)
- fastc: fix Windows C compile errors for DWORD aliases and header-owned facades (#31342)
- fastc: Windows binary stdio, lib-flag operand, and fastc_test.v no longer aborts (#31343)
- driver: preserve MSVC library and option resolution in native input checks (#31366)
- transform: restore shallow value copying for array append (#31377)
- transform: prune generic specializations in unused imported functions (#31379)
- compiler: reduce redundant work when compiling large programs (#31386)
- ci: fix macOS compiler and backend regressions (#31404)
- markused: resolve generated enum formatters before suffix fallback (#31405)
- c: support TCC builds with cached Objective-C dependencies (#31392)
- fastc: clarify TinyCC-only compiler error
- fastc: compile Vox with Clang and speed up C generation (#31394)
- driver: retain native module caching for ordinary -stats builds (#31431)
- fastc: compile Vox with TinyCC native bindings (#31433)
- ci: fix Linux GC cache publication and compiler metadata races
- driver: retry racing run process group setup
- fastc: fix strict CI compilation
- driver: preserve public Sokol flags in cached TinyCC consumers (#31547)
- transform: preserve interface smartcast pointers in custom str calls (#31508)
- transform: preserve imported embed names after smartcasts (#31562)
- fastc: emit a statement after ordinary labels (#31564)
- tests: refresh obsolete compiler CI fixture references (#31567)
- flat: preserve escaped callback parameter payload types (#31573)
- fastc: preserve narrowed Option mutation under strict aliasing (#31576)
- transform: copy concrete struct payloads after smartcasts (#31579)
- modulecache: keep stored constants in stable header slots (#31580)
- driver: use explicit callback contexts for no-closures self builds (#31582)
- driver: retain float interpolation helpers in cached builds (#31399)
- diagserver: fix Linux FastC compiler bootstrap (#31420)
- fastc: restore TinyCC Vox builds with cached native ownership (#31638)
- cmd/v: keep check-mode fixtures on the current compiler (#31665)
- driver: retain Mach-O fixups without the FastC backend (#31686)
- driver: retain source module roots on cached import fast paths (#31718)
- driver: retain source bodies for cached native bridge bindings (#31732)
- fastc: preserve boxed local copies after terminal guards (#31733)
- transform: retain mutable pointer parameter slots in closures (#31739)
- driver: retain synthesized clone function names in cached declarations (#31741)
- driver: preserve C ABI aliases in native bridge bindings (#31759)
- transform: keep retained mutable interface payloads alive (#31755)
- driver: honor no_backtrace for deterministic TinyCC cache tests (#31762)
- compiler: support C scalar conditions in translated assertions (#31746)
- transform: preserve implicit reference storage before later call arguments (#31781)
- transform: keep synthetic branches out of autofree scope accounting (#31766)
- transform: retain reflected variant inference in conjunction guards (#31764)
- driver: guard FastC native bridge imports with the backend (#31791)
- embed_file: zero-terminate strings copied from embedded data (#31794)
- transform: retain semantic types of deferred zero and new expressions (#31805)
- transform: compare nested structs through by-reference equality helpers (#31811)
- fastc: keep free function C names disjoint from method C names (#31799)
- fastc: infer a selfhost assignment target from all of its tokens (#31797)
- transform: preserve raw-pointer storage in mutable imported calls (#31894)
- transform: preserve promoted voidptr values in pointer casts (#31893)
- arm64: diagnose unresolved C constants before code generation (#31871)
- arm64: reject unsupported native source includes (#31870)
- transform: preserve V return types beside C aliases (#31920)
- fastc: scan only files that use isize or usize for the deprecation warning (#31924)
- arm64: resolve synchronization runtime C constants (#31928)
- ssa: lower wide integer comparisons through scalar limbs (#31869)
- transform: preserve match variants in sum-typed storage (#31877)
- transform: keep borrowed locals on stack across Result calls (#31873)
- driver: invalidate native caches when header-search environment changes (#31872)
- ssa: use target pointer width for native int (#31867)
- arm64: keep executable linking silent by default (#31864)
- flat: retain source type index ownership across growth (#31958)
- embed_file: zero-fill the unused tail of short chunk tables (#31957)
- fastc: accept struct field defaults combined with attributes (#31945)
- transform: expand intermediate multi-return arguments (#31950)
- driver: use MSVC flags for checker header probes (#31965)
- fastc: emit -> for member access through a pointer receiver (#31970)
- driver: keep cached callback adapters with their owning unit (#31989)
- driver: retry transient Windows native object publish sharing locks (#32007)
- fastc: compile current Vox in well under 4 seconds (#31994)
- fastc: reduce Vox rebuild overhead while using all generation cores (#32073)
- fastc: avoid repeated descriptor walks and retained range scans (#32093)
- fastc: avoid embedded payload and receiver token copies (#32100)
- fastc: build current Vox again and take native cache checks off its critical path (#32103)
- arm64: remove unused binary import breaking strict Linux TCC tests (#32105)
- fastc: reduce allocations and stream native program compilation (#32109)
- fastc: fix closure array capture depth and branching generic arguments (#32133)
- transform, cgen: shorten the critical path of both stages in a compiler build (#32138)
- driver: resolve symlinks in VROOT so warm builds find cached objects (#32122)
- fastc: parse the shared C head once for all TinyCC units (Vox build 1.18 s -> 0.87 s) (#32149)
- driver, modulecache: avoid unconditional panic frames with `-no-skip-unused` (#32161)
- driver: expose Linux pipe2 in standalone V3 C object builds (#32175)
- transform, tests: fix VTL, MSan and Windows CI regressions (#32194)
- transform: do not stringify a local struct as an imported enum with the same name (#32200)
- fastc: fix or-block value capture in nested blocks and heap-allocate @[heap] locals (#32219)
- transform: keep plain scalar if-expression values as C conditionals (#32198)
- ci: fix master Windows and musl failures and split timed-out suites (#32225)
- fastc: emit C brace initializers for nested static struct defaults (#32214)
- transform, cgen: skip bounds checks of a[i] in `for i in 0 .. a.len` (#32207)
- gen: rename x64 native backend to amd64 and support Linux ELF output (#32193)
- tests: isolate Windows vvet diagnostic tool builds from shared executable locks (#32206)
- transform: fix `it` passed to a non-array method named like an array method (#32211)
- driver: retain caches and parallel C builds with the poll interface (#32253)
- markused: retain source enum stringifiers with cached callers (#32260)
- transform: lower string .bytes() loops and literal membership (#32172)
- transform: scan string bytes in place for s.bytes().any/all (#32184)
- driver: keep MSVC native object names short and unique (#32300)
- transform: retain borrowed slice values in failed assertions (#32298)
- ci: repin audited native interface manifest after fd_poll SDK probe (#32310)
- transform: check the element type of a generic join after lowering its receiver (#32273)
- ci(fmt): repair six remaining arm64/SSA/type formatting regressions (#32342)
- ci: fix master workflow, ARM64, and musl failures (#32365)
- driver: make ARM64 C probes closure-free for -no-closures builds (#32374)
- driver: discard generated C for test builds (#32372)
- compiler: avoid retaining unused compiler code in tests (#32364)
- fastc: allow local declarations in compile-time if expressions (#32220)
- ci: fix master test failures on Linux, musl and macOS
- compiler: coalesce cold native object builds (#32385)
- transform: evaluate mutating call receivers before arguments
- driver: avoid Clang 14 aggregate lifetime miscompilation
- arm64: link native Linux executables (#32239)
- driver: restore cache manifests for bundled native interfaces
- fastc: fix code generation for Vox (#32500)
- driver: release compiler arenas during module cache population (#32512)
- ssa: skip eprint_backtrace_frame in native builds
- driver: build debug and coverage literal programs with the full runtime
- cache: hash each native cache input once per build
- cache: hash each module header once per build
- cache: reuse the pinned native interface digests
- cache: detach function signatures that Cgen registers in its arena
- driver: remove the C build directory after `-cg run`
- driver: stage cached module C in a directory that does not repeat its name
- markused: keep the full runtime for debug and coverage literal programs
- cache: identify a compiler by its contents
- cache: name module headers relative to the cache in stamps
- fastc: keep native code cached across edits of V code (#32503)
- driver: pass forced C sources and linker-option inputs to MSVC
- driver: do not link-time optimize -race builds
- driver: find files below a directory in Windows linker reports
- driver: recognize compiler-owned headers of a parallel C split in Windows spelling
- transform: keep `it.method` values as the elements of `.map()` results
- transform: keep inner-block addresses that outer variables keep on the heap
- markused: drop the unused safe_alias_done map
- transform: box the smartcast variant of a sum value converted to an interface
- fastc: declare the Boehm helper facades that only Windows startup calls
- fastc: switch Windows stdio to binary mode in programs with the real builtin
- transform: keep a staged nested map append RHS pushed as one element
- fastc: keep at most 16 resolve memos in VTMP
- transform: test node kinds before the per-node expansion estimates
- transform: keep scope destructor slots aligned for scalar if-expressions
- markused: keep the functions cached modules call in source-built imports
- driver: compile several test files of one directory into one test binary
- modulecache: spell out anonymous struct types in module headers
- transform: do not type a bare name as another module's const
- transform: do not specialize a main generic for a module's bare call
- transform: box values for an alias of an option like for the option
- driver: rename colliding test functions of a test batch
- fastc: include the Windows CRT headers that headerless vlib bindings rely on
- fastc: keep memoized token buffers alive
- transform: map a local function value's call to that value's result
- driver: forward again a run stop that the app's SIGCONT discarded
- diagserver: support prepared diagnostics on macOS (#32771)
- transform: resolve a bare type name in module code to the module's type
- cmd/v: wait longer for the shared tool build lock
- driver: print checker warnings once when a build restarts itself
- cmd/v: build the vfmt tool without the caller's -path
- diagserver: import runtime only in the macOS file that uses it
- fastc: accept .def module-definition files as native link inputs
- Arm64ssa (#32750)
- arm64: use a reduced runtime for literal output programs (#32752)
- diagserver: declare the macOS memory reader for every Unix build
- fastc: type generic method calls so their or blocks bind err
- driver: count cached function references without a call per byte
- driver: let a test batch keep one shared testsuite_begin
- driver: keep closure_ensure_initialized for cached programs
- driver: accept _test.c.v files in a test batch
- docs: describe test-fmt and where v fmt -inprocess applies
- driver: keep MSVC debug information in the objects
- errors: report diagnostic paths with the separator of the OS, like Go
- driver: retain utf8.validate_str in cached declarations
- driver: keep shared native object paths stable across test sessions
- fastc: fix Vox channel, option, and enum lowering (#32910)
- fastc: snapshot function names before the parallel reference scan
- compiler: keep target flags out of optional compiler builds (#32962)
- transform: recompute field access for array sort placeholders
- native: improve AMD64 SSA backend (#32812)
- native: fix ARM64 builds of VTK (#32868)
- driver: prune cached prototypes without copying every line
- markused: reuse the declaration scan in the cache pass
- transform: clear the name caches once per declaration index build
- compiler: copy the checker tables without rehashing them, and 9 smaller cuts
- compiler: skip the declaration checks of cached prototypes, and 2 smaller cuts
- modulecache: sign a parsed source by the $pkgconfig conditions it evaluated
- driver: read the module of cached imports from their source signature record
- transform: prescan borrow summaries on helpers only for programs large enough
- driver: take the pinned native interface digests from a cache record
- driver: record the bundled TinyCC's --version answer
- driver: take the native input digests from a cache record
- driver: read a module test's sibling files once, and resolve paths once
- modulecache: read the metadata of an object's C dependencies once per build
- driver, modulecache: populate a cold module cache in 23-30% fewer instructions
- modulecache: scan generated C and sources without copying them, 11 cuts
- driver: keep Boehm GC in macOS to Linux amd64 cross builds
- ssa: keep arrays and other spellings of a sum from replacing its layout
- driver: reuse a generic program cache entry whose instances are all in main
- fastc: write `for k, mut v in m` values to the map's own slot
- errors: report a cached declaration where its source declares it
- transform: do not give a module's calls the program's generic method
- markused: see the generic struct that a struct spread initializes
- transform: keep C structs out of the unboxed interface auto-str fallback
- transform: keep interface type dispatch within C's nesting limit
- driver: link -prod macOS to Linux cross builds without LTO bitcode
- driver: build the native objects of a cold link several at a time
- amd64: align the stack before calls with saved registers
- driver: give each native object of a cold link to one thread
- transform, types: pass none for optional args skipped before named params args (fix #33076)
  (#33111)
- driver: default to emcc for wasm32_emscripten builds (#33078)
- scanner: tell strings from lifetimes next to brackets in literals and before blocks
- compiler: compare floating-point array elements by value
- transform: type slice temporaries in array comparisons
- driver: do not resolve and read the headers of each native object again
- modulecache: programs that share modules stop rebuilding each other's objects
- transform: copy string slices without a temporary allocation (#32871)
- modulecache: validate the stamps of a build's objects without copying them
- driver: wait for a run child that is still creating its process group
- transform: keep guard_exhaustive_match in the ASTs of workers
- driver: build programs that import compiler modules without the module cache at once
- fastc: write the GC thread redirects before the source includes (#33063)
- driver: start over for missing module objects before the C is generated
- driver: compile module objects with their C flags in a canonical order
- driver: ask a C compiler once per build for its version
- driver: share the objects of third-party C files between programs
- driver: replace cached module objects as files, and never keep another one
- transform: skip unnecessary comptime operator scans (#33231)
- arm64: build C runtime helpers for Linux executables (#33233)
- tests: reuse native backend compilers across fixture builds
- compiler: speed up delegated MemorySanitizer builds

#### Standard library

- v3: fix 50 more tracked tests (#27761)
- v3: fix 62 more tests (#27756)
- v3: fix another 50 tracked tests (#27765)
- v3: refresh test status manifests (#27773)
- v3: speed up non-generic compilation (#27772)
- v3: restore self-hosting and speed up transform x2 (#27778)
- v3: support all json2 tests (#27780)
- v3: update test pass/failure lists
- v3: fix 49 tracked tests (#27774)
- v3: cache compiled modules (#27770)
- v3: fix group 6 test failures (control flow) (#27798)
- v3: harden compiler rewrite and complete audit fixes (#27803)
- v3: reduce self-host memory and transform time (#27805)
- v3: reduce self-host memory below 600 MB (#27806)
- v3: fix interfaces and sumtypes test group (#27796)
- v3: add atomic Arc ownership support (#27788)
- v3: fix Arc merge self-host builds
- v3: reduce self-host transform memory (#27808)
- all: fix issues #27799 through #27802 (#27809)
- v3: fix group 7 tests (collections, aliases, casts, arrays, and maps) (#27797)
- json2: handle escaped keys during decoding, fix decoding of `?map` struct fields (fix #27810, fix
  #27811) (#27815)
- v3: fix and reclassify 100 non-ORM tests (#27814)
- v3: scanner: support //*/ and /*/ idioms in nested block comments (#27817)
- v3: fix operator precedence, parser spans, cache coherence, and profiler races (#27826)
- v3: restore self-host transform performance (#27822)
- v3: limit compiler RSS to 10 GiB (#27829)
- v3: infer generic type args through short struct-init and option/result params (#27825)
- v3: complete parser source-span coverage and remove FileSet dangling pointer (#27827)
- v3: compile Volt and parallelize monomorphization (#27824)
- v3: fix and reclassify 100 more non-ORM tests (#27828)
- gg: match native text measurement font (#27847)
- v3: restore Volt native source build (#27850)
- v3: fix Objective-C source routing (#27846)
- v3: restore parallel self-host cgen (#27857)
- v3: ignore inactive source macro inputs (#27860)
- v3: fix eval index or propagation (#27865)
- v3: enforce memory limit throughout compilation (#27866)
- v3: fix 100 additional test compilations (#27872)
- v3: fix 100 more test compilations (#27875)
- v3: accelerate development builds with module caching (#27883)
- v3: fix pass-list compilation regressions (#27886)
- v3: reclassify 35 now-compiling tests from failures to passes
- v3: canonicalize partially-qualified receiver type in method call C names
- v3: fix generic-method decl type and void-optional or-expr so v3 can compile v1 (#27904)
- v3: reset resolution cache after scoped transform (#27906)
- v3: restore fast cached Volt rebuilds (#27898)
- v3: const/map/static-local codegen fixes, or-block precedence, atomics skip (#27905)
- v3: move 39 tests to passing (#27908)
- v3: speed up self-host compilation (#27913)
- v3: speed up the parallel transform stage and cut its peak memory (#27917)
- v3: compile and link all veb examples (#27911)
- builtin: document the rest of int.v and fix some typos in the docs (#27873)
- v3: fix cached pthread externs and parallel self-hosting (#27930)
- v3: fix native declarations in self-hosting (#27931)
- v3: extend self-hosting and backend parity fixes (#27938)
- os: handle dangling file symlinks in Windows lstat (#27937)
- v3: self-host performance optimizations and cmd/v C generation fixes (#27939)
- v3: update passing test lists
- builtin: fix prealloc recycle cache bootstrap race (#27943)
- v3: fix systemic parser/checker/transform/markused/gen issues; +75 passing tests (#27925)
- v3: expand checker fixture compatibility (#27954)
- compiler,time: fix generic, alias, receiver, and timer regressions (#27962)
- v3: index checker parent lookups
- v3: index declaration metadata
- v3: index checker function metadata
- builtin: preserve prealloc recycling on fresh workers (#27972)
- v3: avoid c_name shadowing notice
- v3: avoid repeated checker scans
- v3: fast path repeated type qualification
- v3: speed up generic-free builds
- v3: fix self-host OOM and five checker/cgen regressions blocking -building-v (#27973)
- v3: index local variable reads once
- v3: skip unused C-only cache work
- v3: skip closure scans for non-function returns
- v3: skip discarded unused diagnostics
- v3: prune helpers for literal output programs
- v3: index enclosing generic parameters
- v3: intern resolved dependencies once
- v3: skip generic detection for literal output
- v3: avoid false closure imports for fields
- v3: index implicit field types incrementally
- v3: minimize literal output reachability
- v3: pass all checker fixtures (#27968)
- v3: fast path literal output checks
- v3: check only reachable literal output bodies
- v3: minimize builtin for literal output
- v3: prune unreachable literal output support
- v3: cut the self-host check phase from ~425ms to ~290ms (#27974)
- v3: keep refined C extern redeclarations in the signature tables (#27978)
- v3: keep scoped macOS transforms parallel (#27980)
- arrays: handles arrays.window invalid attributes (#27949)
- v3: scope template if-guard declarations per branch (#27941)
- v3: optimize self-host compiler stages; splut up 58kloc checker.v into 4 files (#27990)
- v3: fix wrapped fn aliases in multiple returns (#27983)
- v3: improve large project compilation performance (#27991)
- v3: optimize JSON comptime field expansion (#27992)
- term.ui: fix CJK/IME input on Windows (fake control key events, lost console mode flags) (#27979)
- v3: support adventofcode on macOS
- io: add BufferedReader.peek (fixes #27915) (#27928)
- builder: use paired libgc.dylib safely with macOS TinyCC (#28010)
- v3: speed up self-host compiler stages (#28016)
- sync.stdatomic: fix tcc builds when tcc has no stdatomic.h (#28027)
- ci: fix remaining compiler and platform regressions
- v3: reduce self-host pipeline latency (#28055)
- v3 cgen: resolve fn interface parameters (#28056)
- v3: reduce cgen RSS after parallel stages (#28059)
- v3: ownership fixes (#28046)
- v3: speed up parallel self-host frontend (644ms => 500ms) (#28101)
- v3: add ORM migrations (#28099)
- v3: optimize monomorphization for large programs (#28105)
- arrays: fixes overlapping slices of arrays used for copy (#28093)
- v3: avoid repeated linear AST and signature scans (#28104)
- v3: reduce parallel self-host frontend from 500 to 400ms (#28102)
- v3: fix cmd/v self-host compilation (#28113)
- v3: fix master CI regressions
- v3: compile ownership-heavy generic programs in under one second (#28117)
- v3: cache native modules in large macOS builds (#28116)
- x.multiwindow: fix AppKit window teardown SIGSEGV in headless Metal CI
- v3: speed up compiling cmd/v (#28139)
- v3: reduce peak memory for large monomorph builds (#28140)
- v3: fuse inlined C header typedef scans into a single pass (#28130)
- v3: support .vv inputs and comma diagnostics (#28155)
- v3: fix remaining master CI regressions
- v3: keep minimal Linux runtime dependencies
- v3: fix remaining batch 6 regressions
- v3: fix batch 7 callback regressions
- v3: fix remaining CI regressions
- v3: fix generic index and smartcast regressions
- v3: allow method values on heap pointers
- v3: fix post-merge CI regressions
- v3: fix native selfhost regressions
- v3: fix CI reachability and arm64 lowering
- v3: fix for-in-by-ref copies and @[heap] struct allocation (#28087)
- v3: raise default memory limit to 4 GiB
- v3: fix remaining default Linux CI regressions
- crypto.ecdsa: match OpenSSL engine pointer ABI
- crypto.ecdsa: preserve OpenSSL const qualifiers
- v3: avoid heap-promoting channel handles
- v3: keep internal heap staging values on stack
- v3: parse keyword-named interface parameters (#28170)
- v3: snapshot native fallback inputs during traversal (#28171)
- v3: fix fastc full self-hosting
- v3: preserve map guards in return match lowering (#28175)
- v3: fix alias regressions after default switch
- v3: skip cache-unit native input scans in -nocache checker preparation (#28177)
- v3: make the FastC selfhost build 5x faster and fix its generation chain (#28178)
- v3: fix remaining platform CI regressions
- v3: repair headerless runtime declarations
- v3: FastC selfhost — 363 MB to 223 MB RSS, 326 ms to 216 ms (#28179)
- v3: split gen/fastc/fastc.v into topic files (#28189)
- v3: fix remaining incremental and codegen tests
- v3: preserve floating-point division semantics
- v3: reduce memory use for large builds (#28195)
- v3: support s390x headerless C runtime (#28194)
- v3: fix FastC notices, parallelize FastC generation, and implement spawn in FastC (#28190)
- v3: fix remaining architecture and FastC CI regressions (#28197)
- v3: fix FastC spawn review edge cases (#28199)
- v3: reduce memory for large generic builds (#28200)
- v3: fix global and primitive method collisions (#28201)
- v3 migrations: reject PostgreSQL inspection transactions (#28204)
- v3: speed up FastC self-host ~31% and cut its peak RSS ~20% (#28207)
- v3: make native module caching robust for Volt (#28211)
- v3: stop early on conflicting C declarations (#28215)
- v3 migrations: verify callback lock ownership (#28205)
- v3: fix VGuard compilation with prealloc (#28217)
- v3 migrations: distinguish PostgreSQL session locks (#28218)
- tests: cover multiple generic struct fields on v3 (#28220)
- v3: fix -autofree codegen (#28159)
- v3: fix Peony compilation regressions (#28223)
- v3: support self in standalone FastC (#28231)
- v3: fix `or { panic(...) }` tail codegen in const initializers (#28235)
- v3: fix `arr.first()/last().field` borrow codegen for owned elements (#28239)
- v3: bound native-input scan RSS so cold builds don't hit the memory ceiling (#28237)
- json2: reduce generated struct field code (#28250)
- v3: support compiling gitly with FastC (#28254)
- v3: address FastC review feedback (#28255)
- v3: speed up FastC self-host generation (#28256)
- v3: further speed up FastC self-host generation (#28264)
- json2: share cached field metadata parsing (#28260)
- v3: reduce FastC self-host generation to 50 ms (#28267)
- v3: speed up FastC self-host generation (#28271)
- v3: preserve shared keyword locals (#28257)
- v3: fix pointer autostr and indexed string borrows (#28243)
- v3: keep FastC ownership-safe and restore self-hosting (#28272)
- v3: fix cache, generic, and ownership regressions (#28275)
- v3: further speed up FastC self-hosting (#28276)
- v3: select the FastC self-host driver automatically (#28278)
- v3: speed up fastc declaration generation (#28279)
- v3: speed up FastC self-host generation (#28280)
- v3: speed up FastC self-host generation by 12% (#28283)
- crypto.aes: return an error from new_cipher instead of panicking (#28284)
- v3: restore mutable pointer parameter rebinding (#28273)
- v3: fix cross-platform CI regressions (#28232)
- v3: emit ARM64 directly from FastC parser (#28277)
- v3: speed up FastC self-host generation with work-stealing (#28289)
- v3: fix vfmt collapsing block bodies nested in initializers (#28290)
- v3: emit noreturn or-body calls as statements (#28229)
- v3: lower value-context match/if block operands with `!`/`?` propagation (fix #28000) (#28011)
- v3: fix undefined `arr1` in stabilize_original_lvalue_receiver
- v3: fix pointer return and alias typeof regressions (#28241)
- v3: keep ownership when a borrowed accessor field escapes (#28245)
- v3: fix borrowed array map and pointer sorting (#28242)
- v3: speed up FastC self-host generation ~1.8x (TCC) and ~1.3x (-prod) (#28291)
- v3: fix self-host segfault in transform call-operand re-dispatch (#28295)
- v3: speed up FastC self-host generation to ~3.5M loc/s (-prod) (#28294)
- v3: speed up FastC self-host generation to ~4M loc/s (#28296)
- v3: fix vfmt reformatting valid code (#28292) (#28297)
- v3: speed up FastC self-host generation to ~5M loc/s (#28299)
- v3: fix the FastC self-host chain and the -d arm64 build (#28301)
- v3: fix the bootstrap build broken by the `int` 64-bit change (#28307)
- v3: never spill a namespace base into an ordering-guard temp (#28304)
- v3: pass the AST pointer, not its address, to the native-inputs thread args (#28313)
- v3: fix ORM types and closure slot reuse (#28240)
- v3: harden ORM migrations and align Rails history (#28118)
- v3: keep header-backed C typedefs header-owned (#28252)
- v3: header-free FastC self-host C, reachability prune, concurrent TinyCC units, in-process signing
  (#28308)
- v3: make borrowed ownership-bearing reads explicit value copies (#28244)
- v3: scope C function call metadata by module (#28318)
- v3: reduce FastC expression lowering overhead (#28320)
- v3: fix shared field stringification lookup (#28322)
- v3: avoid duplicating same-directory test imports (#28323)
- v3: compile cmd/v with the FastC self-host (#28326)
- v3: apply FastC link options before output setup (#28325)
- v3: make FastC slice clones explicit (#28334)
- v3: speed up large program compilation (#28331)
- v3: avoid rescanning fastc function bodies (#28336)
- v3: speed up large generic builds (#28337)
- v3: speed up FastC self-host compilation (#28338)
- crypto.ecdsa: add mbedTLS backend as default, revert -d http3 gating (#28303)
- v3: stop repeated lvalue stabilization (#28345)
- v3: speed up large application builds (#28344)
- v3: raise compiler memory ceiling to 10 GiB
- v3: stop scanning included C headers (#28348)
- v3: reduce monomorph metadata rescans (#28349)
- v3: exceed 2M lines per second with uncached FastC (#28351)
- v3: dedupe monomorph signature type logging (#28353)
- v3: preserve raw C header semantics (#28350)
- v3: speed up uncached self-host transforms #astra (#28354)
- db.pg: select Windows import libraries by compiler (#28356)
- os: define v_os_fd_write_all on all nix platforms, fixing Linux link error
- v3: reduce uncached self-host frontend work (#28367)
- v3: vfmt monomorphize_test.v and transform_parallel_notd_v3_no_parallel.v
- v3: parse type only method receivers in fastc
- v3: accept monomorphized calls as statements in fastc
- v3: allow unit tests to be temporarily disabled, and skip fastc_test.v
- v3: vfmt markused.v, parser_parallel and fn_test.v
- v3: speed up FastC self-host compilation (#28379)
- v3: support FastC builds of the V1 compiler (#28383)
- v3: preserve parallel worker metadata (#28387)
- v3: include virtual module sources for direct tests (#28393)
- v3: bring fast arm64 self-hosting to FastC parity (#28394)
- v3: implement memory-bounded parallel C builds (#28389)
- v3: reduce self-host time and peak memory (#28395)
- v3: keep disposable-arena memo entries out of the shared cgen caches (#28399)
- v3: accept `-ldflags` and append it to the link command (#28396)
- v3: let C headers own their declarations, like the V1 backend (#28397)
- v3: use narrower integer types in the AST and node-indexed tables (#28401)
- v3: restore `.vsh` script mode (#28400)
- v3: make the self-host 20% faster (compiler phases 3.6x) (#28407)
- v3: fix `make` bootstrap, and `[]int` stores into `[]i32` AST fields (#28408)
- v3: give the self-host transform one lane per core (9% off `v self`) (#28410)
- v3: fix the `c_name` shadow and unused stub params reported by `make` (#28411)
- v3: keep test binaries in one translation unit under `-parallel-cc` (#28413)
- v3: stop `-parallel-cc` paying for module-cache symbol rewriting (#28414)
- v3: fix calling fn values stored in array and map containers (#28415)
- v3: stop expanding an `it` interpolation encoded in a string literal (#28416)
- v3: keep the value of a trailing `if` in a map index `or` block
- all: vfmt the files that arrived unformatted today
- v3: finish 500 ms self-host optimizations (#28428)
- v3: keep parallel support in serial self-host builds (#28429)
- v3: preserve C callback prototypes (#28425)
- i18n: read translations from .json files as well (fix #27766) (#28371)
- v3: match template directives at a word boundary (fix #28433) (#28434)
- math: handle 64-bit ldexp exponents
- encoding.punycode: add RFC 3492 punycode encoding (#28268)
- math.big: interleave montgomery multiplication with its reduction (#28266)
- math.big, crypto.rand: add primality testing and prime generation (#28265)
- v3: fix large-project C generation regressions (#28439)
- v3: compile QML templates to UI2 element builders (#28440)
- v3: resolve collapsed struct fields from target parameter (#28135)
- v3: fix static call ownership metadata and diagnostics (#28444)
- term.ui: fix non-ASCII output on Windows consoles (#28072)
- sync.stdatomic: add GCC 15/16 libatomic paths for TCC on Linux (#28044)
- v3: rename QML templates to VML (#28448)
- v3: fix remaining large-project call lowering (#28446)
- v3: validate x86 lock prefix instructions (#28445)
- arrays: add merge_desc for descending sorted arrays (#28109)
- v3: find parent v.mod for relative inputs (#28461)
- v3: fix option reference interpolation (#28463)
- builtin: simplify linking with libgc (#26695)
- v3: preserve indexed optional fixed array wrappers (#28459)
- v3: fix libbacktrace callback ABI (#28465)
- time: add IANA zoneinfo support (#27832)
- time: fix vc bootstrap after zoneinfo addition (#28474)
- v3: qualify cached shared global storage (#28476)
- v3: support asm goto C lowering (#28460)
- v3: restore BSD production self-build performance (#28478)
- v3: support single-quoted VML strings (#28481)
- json2: avoid panic on malformed JSON ending with newline (#28486)
- v3: reduce self-build stage time and memory use (#28499)
- crypto.ecdsa: implement new_key_from_seed on the default mbedTLS backend (fix #28505) (#28507)
- builtin: reduce map header to pointer size (#28466)
- v3: report an incompatible array element type in a generic specialization (#28515)
- builtin: reduce map header to pointer size
- v3: preserve smartcasts across scoped transforms
- v3: fix mut generic callback params losing a pointer level (#28482)
- v3: reduce self-build memory and compilation overhead (#28504)
- os: do the allocating part of a spawn before fork(), so the forked child only makes async signal
  safe calls (fix #28509) (#28519)
- v3: call veb route handlers that omit their context parameter (#28525)
- v3: reduce self-host peak memory by another 11% (#28526)
- json2: fix decoding structs with skipped shared fields (#28528)
- ci: fix formatting and pin compatible Wasmer
- v3: key the cached tcc atomic.S object by compiler and target (#28529)
- v3: keep explicit generic type arguments on calls inside generic functions (#28527)
- v3: create TinyCC thread-local slot keys lazily (fix the Linux startup crash) (#28533)
- v3: reduce self-host peak memory another ~8%, performance-neutral (#28534)
- v3: give array-literal compound literals their length, so TinyCC accepts them (#28535)
- v3: keep `&` on a function value when the context asks for a pointer (#28541)
- v3: restore the V1 bootstrap build of the transform worker scopes (#28545)
- v3: reduce self-host peak memory by another ~10%, performance-neutral (#28553)
- json2: fix leaked indentation after an empty array or map (#28554)
- v3: five codegen and reachability fixes found compiling a freestanding kernel (#28591)
- compiler, sync: fix the portable `-os cross` snapshot on macOS and Windows TCC (#28595)
- sync, time: fix the macOS bootstrap of the portable `-os cross` snapshot (#28601)
- regex: allow replace on constant expressions (#28627)
- crypto.rand: keep cross bootstrap portable on macOS (#28637)
- v3, zstd: fix embedded veb context builds (#28651)
- gg: add thick lines and rectangle gradients (#28657)
- os: show executable on Windows CreateProcess failure (#28660)
- math.big: avoid unknown mask_bits receiver in mont_even (#28664)
- toml: explicitly box json2.Any container returns (#28666)
- v3: keep cross-module sum container variants distinct (#28668)
- os: look up bare command names in PATH when spawning a process on Windows (fix #28516) (#28654)
- ci: restore V3 master portability (#28675)
- v3: restore garbage collector modes (#28674)
- toml: avoid quadratic string accumulation (#28544)
- os: check the extension before touching the file system in is_executable on Windows (#28669)
- math: fix pow exponent bounds for platform-width int (#28752)
- os: avoid nested unsafe in get_raw_line (#28803)
- compiler: restore source-aware debug panics
- transform: validate sum type as casts
- strconv: type f64 max exponent as u64 (#28822)
- strings: pass usize length to memset (#28823)
- stbi: match stbir_resize_uint8_linear return type to its C declaration (#28818)
- stbi: add info_from_memory, to read an image header without decoding it (#28817)
- multiwindow: match AppKit buffer capacity ABI
- os: fix wrong types in consts (#28857)
- compiler: optimize V3 self-hosting paths (#28866)
- v3: make `-cc msvc` work again (#28922)
- v3: faster self-host check/transform/cgen, ~100 MB lower peak, deterministic output (#28927)
- i18n: load translations embedded with `$embed_file` (#28934)
- builtin: fix Boehm interior pointers and modal GC aborts on Windows (fix #28896) (#28914)
- time: keep the UTC offset of parsed RFC 3339 / ISO 8601 times (fix #28820) (#28957)
- simd: add four-lane f32 arithmetic (#28990)
- builtin: fix -gc boehm_leak freeing live arrays with the Windows tcc libgc, and print GC aborts to
  stderr on Windows (#28917)
- builtin: bridge Boehm warn callback getter type (fix #28960) (#29001)
- sokol: fix Wayland pipe descriptor ABI (#28751)
- json2: omit false boolean fields marked omitempty (#29052)
- compiler: reuse transform and cgen scratch arenas, avoid composite lookup keys (#29101)
- flag: accept `--name value` for long flags in `to_struct`, like GNU and Go (#29123)
- builtin: let copy() take any array, fixed array or string, like Go's copy (#29127)
- transform: write through mut slices of fixed arrays (#29130)
- v3: add recover(), to stop panics from defer blocks like in Go (#29134)
- time: remove clean() deprecation
- add show_cursor_on_exit() to vlib/term/control.v (#29121)
- strconv: add configurable thousands formatting (#28797)
- os: fix glob() patterns starting with ./ or ../ matching nothing (#28815)
- vlib: miscellaneous fixes/cleanups related to v3 (#28865)
- v3: remove error storage from options (#29151)
- v3: fix the compiler bugs that stopped the Vinix kernel from compiling (#29161)
- gg: fix font initialization with err-less options
- transform: guard Result conversions and empty IError formatting (#29179)
- toml: decode and encode embedded structs (#29148) (#29175)
- toml: support narrow integer types in encode/decode (#29177)
- os: fix read_file panic on directories with 64-bit int (v3) (#29191)
- builtin: build the bundled libgc with LARGE_CONFIG on macOS (#29189)
- json2: decode map keys with their declared integer type (#29208)
- yaml: combine JSON surrogate pairs in quoted strings (#29199)
- time: preserve 64-bit Windows uptime in ticks (#29202)
- compiler: fix Linux TCC duplicate symbols and CSRF template rendering (#29196)
- transform: preserve fixed-array references and owned borrowed storage (#29197)
- ownership: fix retained storage, clone calls, and growth bounds (#29252)
- cbor: accept flattened embedded fields while preserving nested encoding (#29235)
- toml: preserve typed map keys during decoding (#29236)
- builtin: avoid duplicate Windows DWORD bootstrap alias (#29240)
- mbedtls: preserve entropy callback return types (#29257)
- pool: release shared connection pool locks correctly on Windows (#29300)
- time: return an error from parse functions for a day past the end of the month (#29228)
- os: use typed invalid handle value on Windows (#29276)
- os: fix latent C type errors that block fmt and tests on Windows (#29256)
- toml: apply the same struct decoding logic to `Any.reflect[T]()` as in `decode[T]()` (#29224)
- toml: decode enums, maps and arrays as collection elements (#29198)
- toml: decode and encode Option fields (#29229)
- x.json5: add a JSON5 parser, decoder and encoder (#29294)
- mcp: preserve subscription request ID types (#29321)
- crypto.pbkdf2: make key() allocation-free per iteration (fixes #29324) (#29327)
- crypto.scram: compute Hi() with crypto.pbkdf2, without per-iteration allocations (#29329)
- crypto.hkdf: key HMAC once per extract()/expand() call (#29332)
- crypto.hmac: add Hmac, a pre-keyed HMAC; use it in pbkdf2 and hkdf (#29348)
- transform, json2: fix default compiler homm-v builds (#29362)
- json2: generate much less code per encoded/decoded struct (fix #29354) (#29364)
- compiler, json2: fix fixed array expressions and flag enum map keys (#29368)
- json2: keep the decoder's value index in a flat array instead of a linked list (#29389)
- sokol/sapp: let callers inspect a Screenshot without exposing its buffer (#29390)
- x.jsonc: add a JSONC parser, validator and decoder (#29379)
- os: read GetLastError before building the error message on Windows (#29443)
- vlib/semver: fix the range expansion divergences from the corpus (#29428)
- os: add portable error codes and predicates for filesystem failures (#29430)
- os: add walk_dir, a directory walk that can prune (#29442)
- os: add path_rel, a relative path from a base to a target (#29435)
- strconv: add quote, unquote, is_print, is_graphic and can_backquote (#29464)
- mcp: expose per-request HTTP handler for mounting (#29473)
- compress.zstd: disable prefetch hints for tcc (#29357) (#29475)
- semver: order prereleases, and stop admitting them by accident (#29478)
- simd: add generic-width SIMD vector types with masks and select (fix #29420) (#29477)
- driver, builtin.closure, time, sync: restore module cache hits; keep `time` off `os` and `sync`
  (#29486)
- utf8: bring the Unicode predicates up to Unicode 15.0.0 (#29499)
- json2: scan unescaped string spans in eight-byte chunks (#29498)
- json2: safely publish struct field caches on concurrent first use (#29491)
- builtin, arena: add a scoped per-thread arena allocator for -gc none (fix #29415) (#29480)
- builtin: print a stack overflow message instead of a silent SIGSEGV (fix #29411) (#29479)
- builtin, cgen: hash the string keys of a map 16 bytes per multiplication (#29515)
- builtin: keep `array.push` small enough to be inlined (#29517)
- closure: remove padding from GC-scanned live metadata (#29522)
- regex: accept literal hyphens at character class boundaries (#29520)
- semver: correct zero-minor tilde and wildcard comparator ranges (#29521)
- os: normalize joined separators and preserve initial path roots (#29528)
- os: sign-extend Windows child exit codes (#29531)
- os: preserve literal Windows Process arguments (#29555)
- v3: reduce compiler overhead for ordinary programs (#29566)
- compiler: enforce noalloc allocation contracts (#29567)
- semver: decide range expansion per operand, not per comparator set (#29569)
- os: clarify Windows rooted-path semantics of is_abs_path (#29591)
- strconv: format min_i64 correctly in every radix (#29586)
- strconv: validate float syntax and accept special values (#29592)
- strconv: infer octal from a leading zero with base zero (#29588)
- rand: put Unix milliseconds in the timestamp of UUIDSession.next (#29613)
- crypto.rand: read from the libc getrandom on Linux (#29614)
- uuid: new module for generating and parsing UUIDs (#29615)
- json2: reject nested values that consume the parent delimiter (#29618)
- json2: bound error context to the current line (#29619)
- json2: append encoded values to caller-owned byte buffers (#29620)
- json2: reuse decoder token storage between calls (#29621)
- json2: skip unused key tracking for structs without embeds (#29656)
- compiler: fix slow parallel production self builds (#29694)
- json2: retain string escape metadata during validation (#29686)
- json2: cache compact ASCII struct keys (#29701)
- v3: reduce work in ordinary C compilation (#29715)
- time: accept terminal month and weekday names in parse_format (#29729)
- os: preserve Win32 error codes for link and name APIs (#29734)
- os: leave simple Windows process arguments unquoted (#29728)
- builtin: preserve zero-sized map value storage during resizing (#29691)
- strconv: round parsed floats once using guard and sticky bits (#29683)
- os: reap processes killed before wait (#29682)
- vlib/term: add printable_len() helper (#29746)
- time: reject trailing text in parse_format (#29730)
- time: accept day 31 with an omitted month in parse_format (#29731)
- time: zero-pad years in custom_format (#29732)
- time: parse AM/PM markers in custom layouts (#29733)
- os: delete read-only files on Windows, and report the first rmdir_all error (#29809)
- driver, modulecache: reuse cached modules when the program changes; `-usecache` for TinyCC
  (#29799)
- encoding.csv: reject bare quotes in unquoted fields (#29869)
- encoding.html: preserve unterminated unknown entities (#29895)
- picohttpparser: correct the header token character table (#29896)
- encoding.html: decode each entity once (#29897)
- encoding.html: validate numeric character references (#29898)
- json2: sort map keys before encoding (#29904)
- encoding.hex: retain prefixes for empty input (#29909)
- os: support directory timestamps on Windows (#29911)
- encoding.csv: read single records without line endings (#29877)
- time: add parse_duration for Go style duration strings (fix #29938) (#29956)
- strconv: make bit size 0 follow the width of int in parse_int and parse_uint (#29951)
- strconv: fix f32_to_str_pad/f64_to_str_pad for precision 0, rounding carry and zero (#29952)
- encoding.binary: check slice bounds in endian decode and put functions (#29973)
- strconv: return an error from atof64 for a number outside the f64 range (#29961)
- strconv: reject underscores in parse_int and parse_uint for an explicit base (#29962)
- dl: track interface export tables by address (#30024)
- os: drop 83 unused constants from const_windows.c.v (#30040)
- builtin: spell enable_virtual_terminal_processing correctly (#30041)
- encoding.csv: report unterminated quoted fields as parse errors (#30099)
- crypto.pbkdf2: reject non-positive derived key lengths (#30088)
- encoding.base32: reject incomplete unpadded final groups (#30090)
- pool: clamp maintenance capacity after configuration shrink (#30091)
- os: strip all trailing separators in base (#30092)
- encoding.xml: reject duplicate attribute names (#30093)
- compress.gzip: decode concatenated gzip members (#30094)
- strconv: expand exact f64 digits for fixed notation (#30096)
- encoding.csv: preserve embedded carriage returns and normalize CRLF once (#30098)
- gg: reuse the frame pass descriptor to avoid per-frame allocation (#30079)
- encoding.xml: parse SYSTEM and PUBLIC DOCTYPE identifiers (#30100)
- strconv: round exact f64 scientific precision (#30097)
- json2: integrate JSON5 support and remove x.json5 (#30186)
- encoding.xml: decode entities while parsing text and attributes (#30095)
- image: add PNG and JPEG codecs with resizing (#30104)
- stdlib: fix confirmed defects from coverage tracker (#30106)
- x.atomics: add missing memory clobbers to amd64 load_u32 and i386 and/or (#30191)
- x/crypto: quote the Windows OpenSSL flag paths in mldsa and slhdsa (#30179)
- regex: treat '-' after a completed range in a char class as a literal (#30135)
- driver: cache bundled native inputs in veb applications (#30133)
- encoding.csv: reject invalid text after closing quotes directly (#30117)
- encoding.binary: complete offset float endian conversions (#30112)
- time: render maximum duration with its numeric value (#30114)
- math: correct signed zero in abs and expm1 (#30111)
- time: format minimum duration without signed overflow (#30113)
- builtin: enable bundled Boehm heap unmapping on macOS and Linux (#30120)
- time: parse two-digit unpadded clock tokens (#30116)
- regex: fix chained token alternatives and repeated groups (#30119)
- json2: share encoder and decoder work across DTO specializations (#30124)
- os: declare sys/stat.h where the Windows stat fields are used (#30252)
- x.crypto.ascon: make XOF reads continue the output stream (#30247)
- os: resolve .exe for extension-less absolute paths on Windows (#30256)
- hash.crc32: document CRC-32/AIXM parameters and protect reference codewords (#30245)
- base58: decode_int errors on overflow instead of wrapping (#30242)
- bitfield: clamp a negative start in slice() to 0 (#30232)
- toml: peek(0) returns the byte at the current position (#30230)
- x/crypto: make Poly1305.clone copy its buffer instead of aliasing it (#30228)
- gg: decode the CSS hex shorthand in color_from_string (#30226)
- arrays: name the value in the not-found errors of the search family (#30236)
- os: use Windows SDK types for API output pointers (#30255)
- base58: report a non-ASCII digit as an error, not a panic (#30240)
- arrays: chunk() returns an empty result for a non positive size (#30229)
- vlib/build: copy TaskParams.repeatable in task(), and cover it with tests (#30259)
- x.markdown: expand only leading tabs, preserving interior tabs verbatim (#30267)
- x.encoding.asn1: reject trailing data in decode and in GeneralizedTime (#30262)
- vlib/os: match the last '*' segment in glob, not the second one (#30261)
- x.markdown: match the list marker after the item's own indentation (#30266)
- builtin, strings, json2: encode an invalid rune as U+FFFD, decode UTF-16 surrogate pairs (#30070)
- os: document that ls, walk, walk_ext and walk_with_context do not sort their entries (fix #30047)
  (#30060)
- os: drop the trailing line break from Windows error messages in get_error_msg (#30052)
- os: fix dir, base, file_name and split_path for a path that mixes / and \ on Windows (#30061)
- encoding.xml: fix valueless attributes, text order around comments and CDATA, and empty error
  messages (fix #30021) (#30064)
- math: keep sincos, tan and cot accurate for large arguments (#30066)
- strings: clamp out of range arguments of Builder.go_back, cut_last, cut_to, go_back_to and spart
  (#30067)
- compress.deflate: reject a dynamic block without an end-of-block code, and codes that decode
  without consuming bits (#30065)
- time: floor negative timestamps with a sub-second part in unix_milli, unix_micro and unix_nano
  (#30062)
- encoding: make base32 decode ignore newlines as documented, and fix the leb128 byte count (#30026)
- time: fix the date of the first two days of each 400-year cycle before year 0 (#30014)
- transform, builtin: keep sort() stable for floats and order NaNs last (#30008)
- os: drop the dead _utimbuf and sys/utime.h declarations (#29984)
- compress.deflate: fix inflate rejecting a stored block after a Huffman block, test checksum-only
  corruption (#29999)
- time: fix day_of_week, week_of_year and days_from_unix_epoch for years <= 0 (#29982)
- strconv: print the sign of -0.0 in v_sprintf, and 0 for %g of zero (#29998)
- strconv: add %o, %b, %t, %q and the # flag to v_sprintf, write an unknown verb back (#30000)
- strconv: fix v_sprintf's space flag, %c with a rune, %.3s and a trailing % (#30005)
- strconv: read promoted integer storage for character formatting (#30293)
- strconv: distinguish formatting sign helper from C macro (#30295)
- intern: add string interning pool (#30415)
- io: add ByteBuffer with flip/compact (#30397)
- trace: add span tracer with aggregates and Chrome export (#30416)
- crypto.sha3: leave the Digest reusable after checksum() (#30404)
- builtin: skip empty needles in string.replace_each (#30402)
- sync: add Phaser and StampedLock (#30410)
- encoding.elf: add ELF64 reader with sections and symbols (#30413)
- i18n: add locale number/currency/percent/date formatting and collation (#30395)
- config: add layered env+file+cli binder (#30414)
- crypto.x509: add certificate parsing with SAN and hostname check (#30407)
- builtin: return an empty string from limit() for a non-positive max (#30405)
- builtin: keep the tail in strip_margin when it has no delimiter (#30406)
- os: resolve a relative path against the working directory by name in real_path (#30422)
- builtin: strip the leading delimiter on the first line in strip_margin (#30434)
- vlib/toml: escape strings on encode so they round-trip (#30443)
- vlib/os: build executable() path from the readlink length, not a NUL scan (#30441)
- vlib/sync: store FreeBSD mutexes by value instead of by reference (#30440)
- vlib/os: walk the Windows environment block in UTF-16 units, not UTF-8 bytes (#30439)
- vlib/readline: fix Ctrl+W panic on one-character lines and ÿ ending the line (#30438)
- vlib/os: check the ReadFile result before appending child output (#30435)
- vlib/sync: run lazy_init() in RwMutex.try_rlock/try_wlock like lock/rlock do (#30432)
- vlib/os: pass a character count, not a byte size, to GetLongPathNameW (#30431)
- vlib/os: close the file when write_file_array fails instead of leaking it (#30427)
- x/crypto/curve25519: name the unused derive parameter `_opt` (#30498)
- arrays: add bisect_left/right and insort_left/right (#30496)
- datatypes: add heapq-compatible heap API (#30508)
- vlib/os: report read errors from cp instead of passing -1 to write (#30425)
- math.big: reject a sign-only or empty string in integer_from_string (#30474)
- strings/arrays: add split_after, equal_fold, last_index_any, contains_rune, is_sorted (#30501)
- cell: add RefCell runtime borrow-checked container (#30361)
- build: detect indirect task cycles instead of overflowing the stack (#30385)
- encoding.leb128: report truncation and overflow instead of wrapping (#30382)
- encoding.ini: add INI file parser (#30366)
- io: add reader combinators (read_byte/read_full, limited/tee/multi/section_reader) (#30509)
- sync: add Latch one-shot barrier (#30354)
- datatypes: add Graph with topological sort (#30369)
- encoding.utf8: make get_rune return U+FFFD out of range, add pub decode_rune_at (#29976)
- ratelimit: add token-bucket rate limiter (#30377)
- cache: add LRU and TTL caches (#30371)
- math: add Wrapping[T] and Saturating[T] arithmetic (#30359)
- datatypes: add double-ended Deque (#30384)
- crypto.scrypt: compute the buffer lengths in u64 and bound n (#30294)
- time: stop heap-allocating the day_of_week lookup table (#30349)
- metrics: add counters, gauges and histograms with Prometheus exposition (#30387)
- log: add structured JSON log records with fields (#30378)
- sync: add sharded ConcurrentMap (#30389)
- sync: add Parker with park/unpark (#30353)
- os.cmdline: add split() shell-like lexer (#30364)
- encoding.utf8: replace invalid bytes when reversing one-rune strings (#29975)
- arrays: add permutations/combinations/product (#30370)
- math: make min/max propagate NaN (#30292)
- strconv: return an error from parse_int for an empty string (#29950)
- io: add read_exact, LineIterator and Seeker (#30358)
- os: add Fifo named pipes (#30375)
- sync: add OnceLock[T] and LazyLock[T] (#30351)
- sync: add Barrier primitive (#30350)
- os: add memory-mapped files (#30373)
- hash: add Hasher interface and streaming Fnv1a64 (#30360)
- strings: add indent text helper (#30363)
- math: add lgamma, remainder, fma, classify, next_power_of_two and friends (#30499)
- math.stats: add correlation, linear_regression, quantiles, multimode and NormalDist (#30506)
- math: genericize gcd/lcm over integer widths, add gcd_many/lcm_many (#30365)
- maps: add Counter and DefaultMap (#30367)
- datatypes: add generic BTree map/set with range queries (#30362)
- os: report pre-1970 timestamps on Windows instead of -1 (#29932)
- builtin: restore BSD sysctl headers for bootstrap compilers (#30521)
- archive/tar: join directory prefix with separator (#30539)
- math: fix log1p(+Inf) returning NaN (#30537)
- archive/tar: verify header checksum for link and device types (#30536)
- compress: reject CINFO above 7, accept 2-byte zlib header (#30542)
- strings: add get_close_matches fuzzy lookup (#30535)
- rand: add Zipf distribution (#30527)
- string: fix rsplit missing a delimiter that ends the string (#30538)
- builtin: fix split_any/rsplit_any tearing multi-byte UTF-8 (#30540)
- math: return infinity on factorial overflow (#29907)
- json2: use Go-compatible float notation (#29900)
- os: add same_file, is_absolute, is_path_separator, copy_file, user_*_dir, volume_name (#30516)
- string: split an empty delimiter on runes, not bytes (#29886)
- json2: preserve int width when encoding numbers (#29880)
- builtin: accept an upper-case prefix in is_bin/is_hex/is_oct (#30519)
- json2: reject floating-point values outside the target range (#29881)
- builtin: is_lower no longer rejects on a leading digit (#30520)
- vlib/os: include winerror.h for ERROR_INSUFFICIENT_BUFFER (#30558)
- builtin: find empty needles at string boundaries (#29879)
- encoding.csv: report unterminated quoted fields (#29876)
- encoding.csv: preserve carriage returns inside quoted fields (#29875)
- builtin.closure: do not clobber callee-saved xmm15 on Windows x64 (fix #29822) (#29831)
- encoding.csv: reject text after closing quotes (#29874)
- encoding.csv: quote fields beginning with whitespace (#29873)
- builtin.js: preserve empty and complete delimiters in string.after (#30562)
- builtin: prepend replacement for an empty replace_once needle (#29878)
- wasm: lower structs, options, results and arrays; select the wasm file family (#29868)
- v/transform: stop creating a closure per node in scoped monomorphize (#30599)
- json2: share encoder metadata cache initialization across DTO types (#30662)
- crypto.pem: reject a colon in a header value in Block.encode (#30702)
- crypto.pem: parse the last header line (#30705)
- flag: report invalid flag values instead of using 0 or a saturated value (#30710)
- flag: accept an explicitly empty value, like `--s=` (#30711)
- crypto.pem: parse headers that are not followed by a blank line (#30706)
- crypto.pem: decode blocks with an empty body (#30707)
- flag: let the last value win when a flag is repeated (#30712)
- crypto.pem: require the END line to name the BEGIN type (#30708)
- crypto.pem: reject a body that is not valid base64 (#30709)
- i18n: add Option lookups with inline translation defaults (#30565)
- math: return exact log2 values for powers of two (#30571)
- math.big: read negative bits as two\x27s complement (#30574)
- json2: initialize decoded pointers with typed defaults (#30591)
- strconv: round the exact value of a subnormal in f32/f64_to_str(_pad) (#30683)
- crypto.pem: decode folded headers with CRLF separators (#30761)
- math.big: normalize modular operands while preserving power-of-two reduction (#30758)
- builtin: let the kernel consume one-shot signal handlers under tcc (#30779)
- vlib: fix library bodies that no longer type-check (#30783)
- dlmalloc: fix mmap flags on macOS and the BSDs, and the broken bin paths (#30790)
- builtin: define USE_MMAP together with USE_MUNMAP for the bundled libgc (#30792)
- crypto.rc4: reset zeroes the s box by position, not by value (#30767)
- x.graphql: add initial GraphQL lexer and parser implementation (#30730)
- flag: add stop_on_first_non_flag to stop parsing flags at the first positional (#30699) (#30768)
- datatypes.crdt: Implement CRDTs (Revival of #18046) (#30681)
- os: mark unsafe frees inside deferred cleanup explicitly (#30721)
- x/scheduler: add an in-process job scheduler with interval and daily jobs (#30675)
- compiler: reduce self-host allocations and repeated queries (#30824)
- arm64 native backend: NEON four-lane simd, f32 without widening, and located errors for the gaps
  (#30618)
- transform: infer generic variadic array calls in interpolation (#30593)
- yaml: a `#` inside a plain scalar is not a comment (#30828)
- x.graphql: make SDL AST fields public, add tests and docs (#30832)
- x.progress: add "mm:ss.xx" and "hh:mm:ss.xx" formatting, unprivate fmt_time (#30869)
- regex: keep matches within the subject byte length (#30564)
- regex: preserve empty matches and absent capture bounds (#30566)
- x.crypto.jwt: add JWT signing, verification, and decoding module (#30837)
- builtin, cgen: compile the runtime without warnings on 32-bit targets (#30860)
- fastc, cgen, sync, types: fix the native 32-bit ARM bootstrap (#30887)
- strconv.parse_bool, time.weekday/add_date/clock (#30518)
- builtin: report Windows stack overflow before unwinding (#29796)
- time: update bundled zoneinfo.zip to tzdata 2026e (#30901)
- builtin: keep Android logging out of -cross output, fixing the Termux vc bootstrap (#30961)
- os: set File.fd in open_append (#30945)
- builtin.closure: add @[has_globals] to closure_windows and closure_nix (#30957)
- gg: fix: reset ticks safely in frame thread (#30971)
- mcp: let a stdio server ask the client as soon as it needs to (#30940)
- compress: pure V brotli module, comparable to vlib/brotli (#30904)
- brotli: reject missing streams and reserved window markers (#30988)
- brotli: fix dictionary transforms and validate metadata padding (#30989)
- builtin: clear deleted map values for garbage collection (#30917)
- ownership: fix pointer-map cleanup and string-key lifetime (#30925)
- brotli: remove unused const and AI corruption of comment
- compiler: restore compact types and reduce self-build work (#31036)
- json2: fix concurrent decoder metadata initialization (#31046)
- math.bits: use _BitScanReverse for msvc leading_zeros (fix Cross CI MinGW build) (#31136)
- toml: fix stack overflow on deeply nested inline tables, reject dotted keys extending arrays of
  tables (#31122)
- builtin,v.workers: declare linked Linux helpers with @[c_extern] for FastC (#31138)
- Port portable appkit helpers to V (#31078)
- math,os,time,builtin,driver: silence variable-shadows-function and constant-condition notices
  (#31080)
- math: add floor_div for f64 and document floored div/mod (#31083)
- Port hash/wyhash to pure V (#31084)
- Port image PNG encoding to pure V (codec_pure.v) (#31085)
- math,builtin,strings,strconv: drop redundant JS backend stubs, port repeat to pure V (#31088)
- mcp: let a stdio tool handler ask the client and get its answer (#31089)
- clipboard: fix windows class registration and use eprintln for errors (#31099)
- math.decimal: add rounding modes, round and div (#31105)
- math.decimal: add minor-unit conversions, rem, sign, min and max (#31106)
- gg: migrate multiwindow (-d gg_multiwindow) to pure-V renderer (#31128)
- cli: render groups, inherited flags, examples and learn-more in manpage (#31147)
- Added four stupid simple string methods for convenience purposes. rpad, lpad, rfill, lfill. These
  methods extend string methods. Tests supplied (#31148)
- x.markdown: reach full CommonMark compliance (652/652 spec examples) (#31144)
- Delete dead/deprecated C code and port iconv + clipboard (macOS) to V (#31076)
- Port compress/szip from C (miniz) to pure V (#31079)
- gg, multiwindow: repair macOS native drawing and string bridges (#31170)
- x.executor: inline JobFn as fn () ! to avoid alias collision with x.async (#31191)
- compress.deflate: make const init dependencies explicit to fix crash (#31039) (#31184)
- math.decimal: support exponent notation in from_string (#31104) (#31190)
- toml: avoid replacement local that triggers autofree undeclared cleanup (#30804) (#31188)
- os: use underscore-prefixed stat macros on Windows for portability (#31060) (#31189)
- compiler: avoid repeated self-compilation lookups and copies (#31197)
- gg: draw text with a font shader and triangle batches (#31208)
- math.decimal: add floored and Euclidean division (#31214)
- gg, macos: fix default Metal shaders and Intel NSRect returns (#31217)
- gg.render: add rewind, num_vertices and num_commands (#31218)
- toml: parse repeated hexadecimal digits without stripping prefixes (#31225)
- gg: restore the selected pipeline after drawing text (#31220)
- math.decimal: preserve internal scale with Go-style formatting (#31245)
- x.markdown: fix numeric reference and URI autolink boundaries (#31246)
- compress.szip: preserve UTF-8 filename encoding (#31243)
- compiler: compile vox2 with ~14% fewer instructions (2) (#31288)
- compiler: compile vox2 with ~10% fewer instructions (3) (#31294)
- crypto.rand: support Android using the getrandom syscall (#31275)
- builtin: add -d gc_parallel_mark for the source-built Boehm GC (#31268)
- builtin: compile the bundled Boehm GC with HANDLE_FORK (#31278)
- sokol: fix sg_init_image desc type, pixelformat layout, mouse button and touch id (#31317)
- gg: fix Color math ops and document hex/rgba8 fallbacks (#31319)
- net.http: add shared SSEEvent encoder used by veb.sse, livereload and mcp (#31302)
- gg: fix draw.c.v scale handling and logic errors (#31318)
- goroutines: convert OS threads to fibers on Windows before context switching (#31261)
- gg: fix image mipmap counting, leaks and cache guards (#31320)
- transform, types, builtin: typed .attributes view for fields and enum values (custom attributes,
  rfcs#35) (#31200)
- transform: prune settled generic calls and share library setup code (#31230)
- vlibc: experimental pure-V libc layer for Unix platforms (#31240)
- vlibc: wire hosted os module to pure-V syscalls (-d vlibc) (#31292)
- native: add experimental x64 backend for Linux AMD64 (#31161)
- math.decimal: implement the json2 custom encoder and decoders (#31283)
- goroutines: fix P leak on M wakeup, add Windows stress tests (#31338)
- sokol: stop compiling sokol_gl.h for non-sgl builds (#31344)
- json2: add standard decoding without per-type JSON5 specialization (#31372)
- strconv: avoid temporary allocations in fixed float interpolation (#31378)
- gg: fix darwin leaks
- ci: fix Linux LTO caches and parallel checker races
- gg: submit managed render commands and isolate cross-target probes
- x.progress: fix multibar ticking (#31415)
- multiwindow: use C-width integers for Win32 touch buffers (#31509)
- os: align native execute mutex storage (#31556)
- gg: normalize CPU triangle interpolation weights (#31563)
- ci: fix Linux ARM64 compatibility and native runtime regressions (#31595)
- strings: add cut helpers with edge-case coverage (#31601)
- math: add dim with IEEE special-value coverage (#31602)
- time: add until with clock-bounded tests (#31603)
- io: add Discard with Writer integration coverage (#31604)
- io: add write_string with short-write and error coverage (#31605)
- hash.fnv: add FNV variants with known-answer coverage (#31606)
- os: add expand_env with correct variable syntax (#31607)
- os: add clearenv across native and JavaScript environments (#31610)
- crypto.ecdsa: link the Windows entropy provider with Advapi32 (#31615)
- sync: preserve native pthread TLS key types (#31619)
- time: resolve Windows timezone APIs through native wrappers (#31625)
- os: preserve Windows shell output and explicit redirection (#31637)
- encoding: add utf16 module (#31639)
- encoding: add utf32 module (#31640)
- encoding: add ascii85 module (#31641)
- strings: add pad_left, pad_right, center and zfill (#31642)
- strings: add TabWriter for aligned columns (#31643)
- arrays: add stable_sort (#31644)
- cmp: add comparison helpers module (#31645)
- io: add copy, copy_n and copy_buffer (#31646)
- openssl: quote Windows include and library search paths (#31661)
- gg: match render pipelines to managed target formats (#31659)
- ci: build bundled Boehm for Ubuntu musl tests (#31662)
- builtin: compile bundled Boehm with Windows TinyCC atomics (#31664)
- json2: improve perf, fix tests (#31592)
- hash.maphash: add seeded hashing with isolated random seeds (#31671)
- sync: add a typed concurrent Map with initialized locking (#31672)
- path: add slash path helpers and validated glob matching (#31673)
- debug.pe: add a bounded portable PE metadata reader (#31674)
- debug.macho: add endian-aware bounded 64-bit metadata parsing (#31675)
- time: add an interruptible Ticker with safe shutdown (#31676)
- mime.multipart: preserve ordered parts and exact body bytes (#31677)
- bytes: add byte-slice helpers with complete edge handling (#31678)
- io: add a synchronous pipe with reliable close semantics (#31679)
- time: add a Timer with synchronized reset and stop (#31680)
- os: let rm remove directory symlinks and junctions on Windows (#31652)
- os: match Darwin mkfifo mode width (#31689)
- os: include the Windows CRT environment declaration (#31688)
- gg: keep the main dispatch queue typed under ARC (#31712)
- goroutines: link Windows TinyCC native helpers (#31716)
- os: support trailing directory separators with the Windows CRT (#31717)
- builtin: preserve MSVC atomics for source-built GC (#31720)
- os: free Windows vfopen conversion buffers (#31721)
- os: keep Windows CRT headers out of headerless compiler snapshots (#31742)
- math: check factorial range before converting to an integer (#31754)
- szip: read ZIP64 local sizes with ordinary central entries (#31753)
- goroutines: use YieldProcessor when compiling with MSVC (#31748)
- goroutines: use Windows TLS APIs with TinyCC (#31745)
- os: follow Windows symlinks when reading stat timestamps (#31744)
- ci: fix macOS decoding, shared channel storage, and stale checks (#31769)
- math: import fma from the Universal CRT for Windows TinyCC (#31782)
- perf: cut self-host compile instructions by 3.8% (arena pool, map hash, per-stage lookups)
  (#31790)
- math: return NaN before cot argument reduction (#31803)
- simd: clear floating-point sign bits in scalar abs (#31801)
- picohttpparser: bound and align pipeline delimiter reads (#31802)
- builtin: avoid recursive allocation during prealloc bootstrap (#31807)
- driver: preserve recoverable exceptions in Win64 TinyCC programs (#31806)
- perf: cut self-host compile instructions by 3.4% (profile-driven: flat tables, checker and
  transform memos) (#31795)
- picohttpparser: bound pipeline token scans to the input (#31830)
- encoding.binary: fix decoding of empty values and crafted overflow le… (#31843)
- cli: align help descriptions after collecting all abbreviations (#31853)
- os: close Windows capture pipes after command execution (#31925)
- sync: keep queued Windows worker arguments rooted in Boehm (#31933)
- builtin: print the Windows exception code instead of its address (#31932)
- toml: preserve wide integers and special floating-point values (#31899)
- builtin: preserve NUL bytes safely in replace_each (#31859)
- os: read raw stdin until EOF (#31858)
- json2: reject deeply nested input with an error instead of a stack-ov… (#31908)
- x.imp: add implicit build system and fix post-hook cycle ordering (#31963)
- cache: retain Unix web modules with explicit native interface contracts (#31884)
- SSA freestanding inline-asm and syscalls (#31948)
- gg.canvas: use declared float trig functions on Windows (#31978)
- gg.canvas: support Linux rendering with OpenGL and FreeType (#31967)
- os: restore the final hosted executable path fallback (#31985)
- os: restrict POSIX capture helper flags to Unix targets (#31987)
- math.bits: use x64 division assembly for Windows Clang (#31988)
- os: match hosted file permissions in syscall writers (#31991)
- builtin: reclaim cached prealloc blocks on allocation pressure (#32000)
- ssa, gen, os: macOS arm64 syscalls, regression fixes (#32009)
- builtin: add freestanding FreeBSD exports (#32015)
- ci: fix macOS Brotli module-cache link and vfmt failures
- fastc: remove deprecated platform integer aliases (#31943)
- gg: align thin rectangles and scissor bounds at fractional DPI scales (#32096)
- fastc: fix manual-memory crashes and CI validation failures (#32102)
- encoding.xml: avoid redundant parser allocations (#32104)
- readline: restore the terminal when reading a character fails (#32110)
- compiler: fix macOS CI runtime, cache and flag handling (#32125)
- ci: fix GCC CI coverage and closure runtime initialization leaks (#32120)
- fastc: fix `v -b fastc self` (missing thread typedef, prestart hang) (#32132)
- ci: avoid Mesa unload leaks and libpq MSan HOME lookup (#32136)
- os: prevent Linux Process pipe inheritance from blocking EOF (#32144)
- os: keep Linux cross-bootstrap pipe2 self-contained (#32148)
- os: declare pipe2 in standalone cross-bootstrap C (#32152)
- canvas: expose glibc dl_phdr_info before ASan EGL headers (#32166)
- os: expose pipe2 in strict-C Linux translated builds (#32171)
- os: allow Linux pipe helper in multiple V3 object files (#32186)
- math, math.bits: branch-free is_finite and builtin bit lengths (#32195)
- builtin, tests: fix Linux CI self-test failures (-W unused import, arm64 bare runtime) (#32218)
- os, cgen: keep <poll.h> out of headerless vc snapshots
- bootstrap: avoid Darwin select header collisions in cross-generated V (#32234)
- builtin: skip zeroing storage that string.bytes and noscan literals overwrite (#32189)
- transform: compare trim_space/to_lower_ascii with a literal in place (#32185)
- Safe string slicing borrows (#32178)
- transform: iterate s.split('lit') lazily in for-in loops (#32188)
- gg: round fractional scissor edges outward (#31485)
- strings: avoid copy shadowing in borrowed builder writes (#32263)
- os: probe features.h before including it in cross-target poll helper (#32250)
- os: preserve recursive copy failure when cleanup also fails (#32320)
- Revamp the arm64 backend: C interop, self-hosting, GC, build caches and register allocation
  (#32082)
- compiler: fix macOS CI regressions (#32348)
- builtin: request glibc's default declarations in the Boehm helper object
- strings: avoid repeated scans in last_index_any (#32361)
- goroutines: avoid TinyCC atomic macro shadowing
- csv: keep read-window pointer offset in unsafe context (#32424)
- tests: use platform compiler and executable conventions
- builtin: keep trim scans within string bounds
- os: hand off the OpenBSD terminal before executing the run child
- builtin,cgen: show the .v line of panics and a Go-like stack trace (#32542)
- picohttpparser: include winsock2.h on Windows for `send`
- builtin: trim macOS backtrace frame fields with an ASCII cutset
- os: pass the vectored exception handler to Windows as void*
- crypto.sha256: rotate with shifts in the block function
- crypto: rotate with shifts in the sha1, sha512 and argon2 rounds
- os: keep the waitpid status a C int in Process (#32595)
- os: open files and process pipes close-on-exec (#32598)
- picohttpparser: link ws2_32 on Windows for `send`
- compiler: self-host stages outside tcc 19% faster, peak memory 20% lower (#32679)
- os: add only existing executable suffixes to absolute names on Windows
- builtin: release prealloc block headers after prealloc_keep_freed_memory
- x.multiwindow: pass the AppKit window options as one flag mask
- builtin: let abort() end TCC-built Linux programs
- wasm: fix runtime formatting bootstrap gate (#32820)
- x.progress: preserve POSIX signal handlers without reinstalling sanitizer interceptors (#32841)
- x.imp: follow links for input and output mtimes on every OS
- os, fastc: match the POSIX capture C int ABI
- sync.arc: add reference-counted atomic values (#32883)
- utf8: add borrowed views for ownership mode (#32869)
- sync.arc: add weak references (#32865)
- os: walk Windows directories through one handle, reusing what the listing says (#32768)
- os: resolve Windows directory query with pinned TCC import library (#32941)
- os: tolerate concurrent directory creation in mkdir_all
- os: refresh Windows directory timestamps through a metadata handle (#32974)
- slhdsa: include the Linux OpenSSL installation root (#33013)
- builtin: skip to a rare needle byte when searching for long needles
- builtin: instantiate the error drop helpers only where an error is dropped
- gg.canvas: add the document canvas used by the Vox browser
- x.dataframe: keep finite medians at numeric limits (#33032)
- os: find the executable among the loaded images on macOS
- gg.canvas: move the Metal-only alpha mask draw to a darwin file
- goroutines: release completed Unix contexts after switching to the scheduler (#33033)
- crypto.scrypt: work on 32-bit words instead of bytes
- builtin: declare C.pthread_t as a typedef in the Boehm GC bindings (#33059)
- os: take what an entry is from the directory listing in walk on Linux (#32926)
- goroutines: speed up native detached go calls (#33141)

#### Web and networking

- fasthttp: keep Windows IOCP operations reachable (#27757)
- fasthttp: refactor toward the vanilla architecture (framing, pooling, per-worker state, append
  handler) (#27771)
- net.http: add H1StreamConn plumbing for pooled Windows h1 connections (#27892)
- net.http: pool HTTP/1.1 keep-alive connections over the Windows SChannel backend (#27893)
- net.urllib: reject backslashes in URL authorities (#27947)
- HTTP/3 (QUIC) foundation: Phase 0 (build risk) + Phase 1 (primitives) + Phase 2 (TLS 1.3
  handshake) (#27680)
- net.quic: reject duplicate ALPN protocol names in ClientHello (#28001)
- net.quic: Phase 3 — packet protection and header protection (#27877)
- HTTP/3 (QUIC) foundation: Phase 4 (Initial packet exchange) (#27880)
- HTTP/3 (QUIC) foundation: Phase 5 (Full handshake completion) (#27881)
- v1: fix recent compiler and runtime regressions (#28058)
- ci: fix macos periodic failures
- net.http: add server-side HTTP/2 response trailers (#28066)
- HTTP/3 (QUIC) foundation: Phase 6 (Stream layer and flow control) (#27882)
- HTTP/3 (QUIC) foundation: Phase 7 (Loss detection and NewReno congestion control) (#27884)
- HTTP/3 (QUIC) foundation: Phase 8 (Connection lifecycle) (#27885)
- HTTP/3 (QUIC) foundation: Phase 9 (QuicConn top-level struct and event loop) (#28083)
- HTTP/3 (QUIC) foundation: Phase 10 (HTTP/3 framing, RFC 9114) (#28094)
- veb, fasthttp: bind to the configured host instead of the wildcard address (#28120)
- HTTP/3 (QUIC) foundation: Phase 11 (QPACK field compression, RFC 9204) (#28103)
- ci: fix remaining master failures
- HTTP/3 (QUIC) foundation: Phase 12 (HTTP/3 client wiring) (#28129)
- net.websocket: batch payload read (#28174)
- net.quic: use crypto.rand instead of rand for connection IDs and TLS random (#28165)
- net.websocket: avoid nil dereference when closing unconnected client (#28219)
- net.http: make HTTP/3 opt-in behind `-d http3` to avoid requiring OpenSSL (#28286)
- net.websocket: close the socket when the TLS connect in dial_socket fails (#28263)
- net.http: h2_server.v CONNECT pseudo-header validation (RFC 9113 §8.5) (#28227)
- builder,http: fix macOS reproducibility and H3 cleanup (#28233)
- net.http: accept HTTP status line without a reason phrase (fix #28182) (#28329)
- ci: fix current master failures (#28340)
- v3: speed up and stabilize large cached builds (#28352)
- fasthttp: harden framing and connection state (#28359)
- fasthttp: cast the chunked token to `&u8`
- fasthttp, v3: fix the two `-cstrict` build errors (#28376)
- net.imap: add an IMAP4rev1 client (#28269)
- net.smtp: correct From/To/Cc/Bcc headers and address normalization (#28262)
- ci: fix formatting and multiwindow failures
- picoev: survive peer RST without changing SIGPIPE disposition (#27697)
- net: preserve the connect error code in the aggregate dial error (fix #28510) (#28521)
- net.http: add Request.remote_addr (Go's RemoteAddr equivalent) (#28558)
- net.mbedtls: fix standalone X.509 C shim visibility (#28670)
- net.http: pin the h2spec target server's worker_num so the CI gate does not starve at 4 cores (fix
  #28517) (#28518)
- net.openssl: honor read_timeout by making the client socket non-blocking (fix #28506) (#28508)
- picoev: mark callback pointer conversion unsafe
- veb: prompt to release occupied ports
- veb: validate routes before checking the port
- net.http: drop TE from HTTP/2 server response headers and trailers (#28770)
- net: fix Windows socket option pointers (#28855)
- fasthttp: avoid Windows timeout underflow (#28853)
- feat(net, veb): add OpenSSL-based HTTPS server support (#27480)
- net.http: default HTTPS clients to HTTP/1.1 (#28996)
- all: fix clang and gcc only Linux CI failures
- fasthttp: mark the server live before spawning workers
- net.http: reject malformed HTTP/3 response fields and trailers (#28875)
- net.http: reject TE in received HTTP/2 responses and trailers (#29104)
- net.http: use origin-form with a proxy tunnel (#28494)
- http: fix SChannel response buffer pointers (#28858)
- net.http: cap copied response bodies without dropping headers (#29209)
- net.http: retry invalid Schannel handshake with net.ssl (#29246)
- net.grpc: merge response metadata across header capitalization (#29346)
- net.websocket: read frame header fields in blocks (#29474)
- net.websocket: buffer socket reads across frame fields (#29494)
- net.websocket: transfer received payload ownership and avoid server mask allocations (#29493)
- net.websocket: add explicit message batches and serialize socket writes (#29495)
- net.websocket: add bounded incremental server frame decoder (#29518)
- net: enforce blocking TCP read timeouts in recv (#29527)
- net.websocket: add bounded Linux reactor transport (#29536)
- net.websocket: unmask incremental frames in native words (#29538)
- net.websocket: fast-path ASCII text validation (#29579)
- net.urllib: escape backslashes in serialized URL paths (#29589)
- net.websocket: copy only received bytes into the reactor input (#29655)
- veb: select route call arity at compile time (#29679)
- net.http: return standard status reason phrases (#29705)
- net.urllib: preserve explicitly empty passwords (#29737)
- net.websocket: reuse reactor mailbox payload storage (#29722)
- net.websocket: borrow reactor input while decoding frames (#29719)
- net.http: parse cookie expires and allow ipv4 cookie domains (#29828)
- net.http: return sanitized value from sanitize_cookie_value (#29829)
- x.sessions: create sessions when explicitly saving data (#29902)
- net.http, veb: answer 431 instead of panicking on more than 50 header fields (fix #29947) (#29963)
- http: bind the configured address when stdin is a socket (#30101)
- veb, tools: live reload over server-sent events, keeping page state (#30208)
- veb: render_request, so an app can render a route without a listener (#30187)
- veb: share route matching across controller handlers (#30130)
- net.html: an empty class name list matches no tag (#30234)
- net.conv: reject 2^62 in u64tovarint (#30231)
- net.http: return a 3xx response that has no Location header (#30233)
- net.urllib: keep the query when the URL ends with '?' (#30227)
- net.html: return a newline from text() only for br, not any br-prefixed name (#30269)
- net.urllib: reject invalid percent-escapes in zone identifiers instead of accepting them (#30260)
- net.ftp: guard continuation lines and PASV fields against short input (#30265)
- net.smtp: strip CR and LF from attachment filenames and content ids (#30264)
- net.websocket: reject colon-less header lines in handshakes instead of panicking (#30263)
- net.websocket: reject control frame payloads over the 125-byte RFC 6455 limit (#30270)
- veb: add max_request_body_size to RunParams (#30071)
- net.http: read Max-Age and skip the name=value pair when parsing Set-Cookie attributes (#30012)
- net.http: sanitize request cookies written to the Cookie header (#30013)
- net.http: keep CR, LF and NUL out of header field values (#30017)
- net.http: refuse an HTTP/2 message with an undeliverable field instead of dropping the field
  (#30063)
- net.http: write cookie attributes as Path, Domain and Expires (fix #29966) (#29978)
- net.http: quote cookie values that contain a space or comma (fix #29967) (#29977)
- net.http: document and test the canonical spelling of header names, fix the Sec-WebSocket-Key
  table key (fix #29969) (#29980)
- net.http: make Cookie.str() reject names that are not RFC 9110 tokens (fix #29965) (#29981)
- net.http: add canonical_header_key, which returns an invalid header name unchanged (fix #29970)
  (#29979)
- net.html: match attributes by presence, not by non-empty value (#30411)
- net: add CIDR/subnet containment (#30412)
- net.html: make the document root visible to DOM lookups (#30409)
- net.html: keep script and style bodies instead of discarding them (#30396)
- net.html: keep trailing text and unclosed element text instead of dropping it (#30428)
- net.http: reject malformed chunk sizes instead of treating them as the terminator (#30445)
- net.html: treat a newline inside a tag as an attribute separator (#30430)
- net.html: parse unquoted attribute values and stop emitting empty-key attributes (#30424)
- net: add public DNS lookup API (#30383)
- net.http: do not write a bare SameSite attribute for the default mode (#29974)
- net.html: retain text after comments (#29908)
- net.http: discard closed idle TCP connections before requests (#29913)
- net.pop: add POP3 client (#30386)
- net.mail: add MIME email message build/parse (#30390)
- net.websocket: reject a 64-bit frame length that cannot be allocated (#30314)
- net.socks: report an IPv6 SOCKS5 destination as unsupported (#30300)
- tests: expand library and tool coverage and fix exposed HTTP and ASN.1 defects (#29945)
- vlib/net: declare C.ioctlsocket with a voidptr argument (#30549)
- x.sessions: rotate the session id when resaving (#29901)
- veb.auth: use versioned PBKDF2 password verifiers (#29899)
- strconv, net: pass every special value through l_parse, and reject an empty host (#29847)
- net.html: grow DOM index tables without cloning accumulated nodes (#30654)
- veb: validate only advertised CORS request header names (#30604)
- veb: share route metadata construction across controllers (#30651)
- net: return owned errors from socket failure paths (#30600)
- fasthttp: bound per-worker epoll event batches (#30658)
- veb: add a throttle middleware capping concurrent handlers with a bounded queue (#30703)
- veb: add an access_log middleware writing one JSON line per response (#30716)
- veb: add a body_limit middleware refusing oversized bodies with 413 (#30719)
- veb: add a secure_headers middleware with safe defaults (#30641)
- net.http: make Header.set replace case-insensitive duplicates like set_custom (#30659)
- veb: add url_for building URLs from handler names instead of hand-written paths (#30725)
- veb: add openapi_json rendering the route table as an OpenAPI document (#30726)
- veb: add ctx.bind[T] decoding the request into a validated struct (#30728)
- veb: add a token-bucket rate_limit middleware keyed by client IP (#30688)
- net.http: do not write the whitespace around a header field value (#30682)
- veb: let a handler answer with !veb.Result and map its error to a JSON envelope (#30630)
- veb: answer 400 when a request value cannot fill its handler parameter (#30627)
- veb: answer 405 with an Allow header instead of 404 on a method mismatch (#30623)
- veb: parse a JSON request body into the form map instead of dropping it (#30624)
- veb: answer the socket peer from Context.ip() unless the peer is trusted (#30625)
- veb: recover from a panicking route handler instead of exiting the server (#30620)
- net: an empty UDP datagram reads as 0 bytes, not as an error (#30829)
- net: a deadline that was set wins over the connection's timeout (#30831)
- net.http: add ReverseProxy handler (#30888) (#30889)
- net/unix: make StreamListener.accept honour accept timeout and deadline (#30944)
- net.http: stop re-decoding chunked framing on the headers-only parse (#30941)
- fasthttp: bound idle connection memory and correct timeout sweeps (#30918)
- net.http: reap idle pooled connections without new requests (#30924)
- veb: add typed controller-aware OpenAPI documents (#31025)
- veb: align OpenAPI schemas with conventional inputs and JSON values (#31032)
- net.http: preserve progress callback cancellation errors (#31047)
- net.websocket: add owned dialing and client disposal (#31048)
- net.mbedtls: use the system CA bundle when validate is set without verify (fix #31098) (#31186)
- net.mbedtls: avoid empty client credentials with system trust (#31202)
- net.openssl: honor TLS server upgrade verification and ALPN config (#31238)
- veb: share panic recovery response across controllers (#31290)
- net.http: add safe_filename helper for uploaded file names (#31305)
- veb: add buffer-reusing json_buf encoding path (#31313)
- veb, net.http: sniff content type when the extension is unknown (#31315)
- veb: add signed-cookie session support (#31316)
- veb: add handle_raw, feed raw request bytes through the wire parser and dispatcher (#31310)
- veb: allow builds to omit controller route metadata with -d veb_skip_route_metadata (#31299)
- veb: skip dynamic compression when it cannot pay for itself (#31304)
- veb: honor q-values in static precompressed content negotiation (#31309)
- fasthttp: survive client abort during file download on Linux (#31263)
- veb: add deferred after(ms, cb, arg) responses (#31312)
- veb: support conditional and range requests for static files (#31307)
- veb: share route dispatch through handler tables (#31390)
- net.http: add CookieJar with validated domain scope (#31600)
- net.http: add response helpers and correct prefix routing (#31608)
- net.urllib: add join_host_port with empty-port handling (#31609)
- net: add textproto module (#31647)
- net/http: add httputil dump_request and dump_response (#31648)
- net: retry interrupted receives in TcpConn.read_line (#31757)
- net.http: retire replaced HTTP/2 readers before releasing pool ownership (#31841)
- veb: support typed OpenAPI metadata beside route handlers (#31866)
- net.ssl: document serialization and connection lifetime requirements (#31854)
- veb: support explicit OpenAPI tag hierarchies (#31860)
- websocket: initialize TLS only for secure clients (#31931)
- mbedtls: isolate accepted connection read timeouts (#31939)
- veb: include handler descriptions in generated OpenAPI operations (#31865)
- net.urllib: make unescape strict and linear (#32176)
- mbedtls: restore native read timeout after deadline-bound reads (#32245)
- veb: track request activity and reuse response writer snapshots (#32158)
- tests: exercise mbedTLS negative select guard on Windows (#32276)
- net.unix: check negative select handles on Windows with active regression (#32264)
- picoev: fix the kqueue loop and the socket options with a 64-bit int (#32357)
- net.http: prevent idle TLS readers from starving writes and close
- net.http.mime: use static perfect-hash lookups (#32415)
- net, vpm: keep an idle mock server from reading the environment

#### ORM

- orm: strip the module prefix from query table names, matching `create table` (fixes #28106,
  #28107) (#28123)
- orm, cgen: escape ORM insert object variables named after reserved words (#28133)
- orm: emit backtick delimited `default:` values as quoted SQL literals (fix #27987)
- orm: deprecate orm_fn (Function Call API), removal deadline 2027-08-17 (#28112)
- orm: decode enum fields returned as text labels (fix #28513) (#28520)
- orm: support chained calls in `set`/`where` values like `time.now().format_ss()` (#29160)
- orm: resolve alias methods in SQL value chains (#29174)
- orm: preserve indexed member access tokens in dynamic queries (#29310)
- orm: load Function Call relationships explicitly (#29593)
- orm: share row metadata lookup and primitive conversions (#30126)
- orm: share field metadata work across model specializations (#30649)
- orm: add a migration runner with a journal, ordered up/down and status (#30732)
- transform, orm: compile vsql correctly with V3 and add a vsql ORM dialect (#30825)
- orm: allow UNIQUE, REFERENCES and DEFAULT for the vsql dialect (#31145)
- orm: share query setup across model specializations (#31380)
- orm: enforce insert-only SQL field updates (#31376)
- orm: skip relationship specialization for scalar fields (#31876)
- orm: use the table names of the source in the joins of a test batch

#### Database drivers

- v3: lower ORM SQL in transformer (#27813)
- v3: make test_all pass (#27912)
- db.pg: expose PostgreSQL result field metadata (#28081)
- all: fix 3 recent issues: Darwin mutexes, pg escaping, comptime or blocks (#28095)
- db.pg: fix garbled connect error message by deep-copying libpq error before PQfinish (#28225)
  (#28230)
- db.pg: bind `u8`/`i8` as smallint instead of `"char"` (fix #27986)
- db.mysql: add a `local_infile` Config option (fix #27525) (#28372)
- db.mysql: preserve field metadata and add streamed results (#28082)
- db.redis: expand string, key, and hash command support (#29326)
- db.redis: add data structures, advanced APIs, and connection controls (#29337)
- db.redis: add remaining key, string, and hash commands and JSON values (#29353)
- db: add a driver-independent connection pool (#29587)
- db: add shared pooled transactions (#29606)
- db: invalidate copied pooled connection handles on release (#29792)
- vlib/db/sqlite: pin the SQLite amalgamation to 3.53.4 (#30671)
- db.sqlite: include the system header on macOS (#30576)
- mysql: recognize temporal ORM values by their sum type (#31611)
- db.mssql: preserve native SQLLEN output storage (#31622)
- db.sqlite: report step errors from exec, exec_map and the ORM select (fix #31726) (#31749)
- redis: validate Windows socket handles and exercise select bounds test (#32262)

#### C backend

- cgen, checker: print references the same way Go does (scalar refs as addresses) (#27734)
- cgen: fix `&Alias{}` of fixed array aliases, do not zero-init unset fields of C structs (fix
  #27793, fix #27794) (#27816)
- cgen, markused: fix stale embed/option info in generic fns with multiple instantiations (fix
  #27786) (#27819)
- cgen: fix Option alias sum type handling (#27831)
- cgen: stop recursive sum type default expansion (#27853)
- cgen: avoid interface conversion cache race
- cgen: fix fixed array spawn, vlines, and inline fn casts (#27940)
- cgen: fix five invalid C edge cases (#27942)
- cgen: complete Windows CRT stream declarations (#27948)
- cgen: fix nested result propagation and generic interface defaults (#27985)
- ci: fix latest master failures
- cgen: fix undeclared result temp for `or {}` block containing a comptime `$if/$else` (#28031)
- cgen: support tcc prealloc self-builds on macOS (#28053)
- compiler: fix V3 captured callbacks and V1 #insert fallback (#28073)
- cgen: define L_tmpnam on glibc instead of including <stdio.h> (follow-up to #28121) (#28122)
- live: forward -enable-globals to live recompilation (#28146)
- fix CI regressions across V1 and V3
- cgen: fix fixed array assignment with temporary expressions (#28172)
- compiler: fix post-merge CI regressions (#28213)
- v3,cgen: fix parallel expansion and stats tests (#28238)
- cgen: pop cur_indexexpr after assigning a function literal to a map/array index (#28228)
- v3: fix self-host convergence; cgen: fix `?T == ?T` option equality (#27640)
- cgen: fix remaining master CI regressions (#28319)
- cgen: resolve Windows FLS APIs for TinyCC (#28342)
- cgen: always terminate `#line` directives with a newline (fix #28163)
- cgen, v3: fix fixed array sumtype variants on both backends (fix #28127)
- cgen: keep asm operand order stable across generic instantiations
- cgen, net.mbedtls, vpm: fix the build with glibc 2.42 and gcc 15 (#28392)
- cgen: keep Boehm array scope pins constant-time (#28426)
- cgen: avoid generating keepalive helpers for pointer-free C types (#28421)
- cgen: preserve declarations used through aliases (#28368)
- cgen: fix pointer reference in for-in fixed-array iteration with & (#28166)
- fix: assert interface smartcast emits (T*)(x._object) instead of &x (#28144)
- cgen: skip _v_type_idx_ emission for invalid-C-identifier cnames (#27891)
- cgen: compare reference parameters by address (#28452)
- cgen, v3: reduce interface headers to two words (#28451)
- cgen: fix "initializer element is not constant" for const fixed arrays with struct const elements
  (#27852)
- cgen: fix x86 segment-override memory operands in basic inline asm (#27782)
- cgen: fix option reference string interpolation (#27760)
- cgen: preserve map len interface support
- cgen: materialize map lookup method receivers
- cgen: preserve old map bootstrap compatibility
- cgen: look up map-of-map values through a helper, not a statement expression (#28536)
- compiler: fix bootstrap const map ownership
- v3: read a parenthesized type as itself, and keep a volatile global's name and qualifier (#28559)
- v3: take the map branch for `.len` on a map alias (#28552)
- compiler: keep a local from hiding the runtime's array type (#28602)
- cgen: fix VPM callback and enum pointer ABI (#28609)
- v3: do not re-expand canonical type annotations through import aliases (#28548)
- tests: fix isolated V3 CI suite (#28617)
- cgen: pass a pointer argument to a `voidptr` C parameter through `void*` (#28588)
- cgen, v, context: split same-named types across modules, repair the V1 fallback (#28596)
- cgen: cache active macro header directives (#28628)
- cgen: release header scan scratch memory (#28646)
- cgen: stop scanning C headers for voidptr calls (#28647)
- cgen: restore Vinix kernel builds with V3 (#28634)
- v3: fix Office compilation regressions (#28643)
- cgen: preserve Vinix freestanding output
- cgen: avoid padding in sum type header (#28687)
- cgen: preserve escaped C struct and union field names (#28714)
- cgen: read the TinyCC Windows thread-local ready flag with a plain load (#28697)
- cgen: unwrap shared map fields before map runtime calls (#28722)
- v3 cgen: use pointer access for promoted methods on `mut` generic parameters (#28698)
- cgen: keep shared wrapper payloads visible to GC (#28727)
- transform, cgen: honor map key widths and aliases in callbacks (#28748)
- cgen, fastc: preserve explicit pkg-config flag filters (#28754)
- cgen: fix function field calls on generic pointer receivers
- compiler: preserve flattened generic map ABI
- cgen: return maps from specialized optional functions
- cgen: disambiguate methods from operator overloads
- cgen: preintern JSON sum discriminator strings
- cgen: discover unresolved JSON encode helpers
- cgen: remap scoped batch string literals
- cgen: encode mutable receivers as values
- cgen: decode nested time values from JSON
- cgen: share optional int ABI in generic functions
- cgen: adapt capturing C callbacks to platform int ABI
- cgen: prefer local constants in struct defaults
- cgen: initialize collectors before runtime globals
- cgen: preserve stdatomic compatibility probe header
- compiler: support expressions in sizeof
- cgen: skip unused generic sum templates
- cgen: expand default defines in include paths
- debugger: preserve smartcast values and types
- cgen: require trace hooks before instrumenting calls
- cgen: avoid double referencing sizeof nodes
- cgen: preserve absolute include path spelling
- cgen: lower fixed int arrays to C ABI
- cgen: restore fixed array bounds checks
- cgen: initialize absent option errors
- cgen: preserve negative zero in float formatting
- cgen: panic on uninitialized thread wait
- cgen: lower option aliases in function parameters
- autofree: fix labeled loop cleanup order
- cgen: avoid collisions with declared C functions
- cgen: rename locals shadowing called C functions
- cgen: forward declare header-backed C aliases
- cgen: apply nested C struct field defaults
- cgen: preserve shared spawn receiver storage
- cgen: lower shared map length selectors
- cgen: preserve addresses of function value fields
- cgen: preserve value ABI for shared results
- cgen: initialize runtime reflection types
- compiler: pack variadic generic callback args
- cgen: ignore stale arrow on resolved value selectors
- cgen: preserve optional callback call results
- transform: box voidptr interface pointer casts
- cgen: adapt embedded interface method arguments
- compiler: preserve referenced for-in bindings
- cgen: resolve selectively imported static methods
- cgen: rebind mutable value parameter pointers
- cgen: preserve labeled multi-init loop flow
- cgen: mangle raise libc collisions
- cgen: preserve optional function references
- cgen: wrap zero option payloads
- compiler: preserve optional sum variants
- compiler: bridge mutable optional struct storage
- compiler: preserve optional pointer field initializers
- cgen: mangle connect libc collisions
- cgen: unwrap embedded pointer aliases
- cgen: scope headers with C function definitions
- cgen: keep mixed cached modules file scoped
- cgen: emit reflected struct metadata
- reflection: register V3 runtime type metadata
- cgen: keep synthesized helpers program scoped
- cgen: keep reflection metadata bootstrap compatible
- cgen: initialize Boehm shared libraries
- compiler: decode reflected attribute strings once
- compiler: decode formatted string pointer literals
- cgen: restore zero-sized struct ABI
- cgen: preserve recursive sum default variants
- compiler: specialize generic sum match variants
- compiler: box nil as a pointer sum variant
- cgen: avoid Objective-C id function collisions
- cgen: restore -trace-calls in the new compiler
- cgen: avoid double dereference of C byte literals
- compiler: respect platform int width in unsigned shifts
- cgen: resolve promoted generic context fields
- compiler: preserve qualified generic result types
- cgen: preserve dynamic array struct defaults
- cgen: preserve addresses for typed struct values
- cgen: keep cached clone helpers with modules
- cgen: preserve imported result payloads (#28849)
- cgen: preserve C alias result payloads (#28843)
- v3: pass address for mut reference params in method calls (#28891)
- v3: keep one-letter concrete types in generic method specializations (#28894)
- v3: use json.decode's type argument for ! propagation (#28895)
- compiler: retain json decode result types
- cgen: retain generated json pointer helpers
- cgen: preserve include directory header spellings
- cgen: let params and locals shadow consts in fixed array literals (#28913)
- cgen: drop the `!` of nested fixed array literals in const initializers (#28911)
- cgen: resolve module globals passed bare to `sizeof` (#28929)
- v3: resolve bare and alias-qualified type names in the file that wrote them (#28699)
- v3: keep pointer-bearing generic args from parsing as fixed-array lengths (fix #28884) (#28938)
- gen/c: resolve each file at most once in the native-input cache scan (#28940)
- v3: keep nested fn types as one parameter in fn-pointer typedefs (fix #28935) (#28966)
- cgen: preserve heap struct alias return values (#28986)
- v3: print the operand values of failed asserts again (#28920)
- cgen: preserve source spelling in test assertion failures (#28991)
- v3: do not bind or copy option `err` under -no-builtin (#28930)
- cgen: restore -trace-calls in the new compiler (#28788)
- v3: pass pointer consts as is to pointer params of methods and generic fns (fix #28949) (#28977)
- v3: emit unsafe fixed-array values as compound literals when copied (fix #28948) (#28978)
- cgen: guard Windows atomic helpers for later TinyCC compilation (#28994)
- v3: keep if-guard unwrap statements in const and global initializers (fix #28944) (#28974)
- cgen: retain coverage metadata in serial generation (#29012)
- cgen: avoid mktemp and truncate symbol collisions (#29042)
- cgen: initialize fixed array constants returned by functions (#29054)
- cgen: isolate tuple result context from method receivers (#29057)
- cgen: address borrowed map iteration values directly (#29067)
- cgen: use function pointer storage in channel initialization (#29073)
- cgen: preserve expression operands in sizeof call arguments (#29077)
- cgen: memoize qualified annotation parses per parse context (#29087)
- transform: lower array methods on unwrapped script calls (#29029)
- cgen: resolve constants qualified by their declaring module (#29038)
- cgen: keep void returns when main is disabled (#29091)
- cgen: avoid collisions with main argument names (#29093)
- compiler: resolve named and numeric casts in translated C (#29085)
- cgen: declare the POSIX environment with system headers (#29092)
- cgen: skip json.decode detection in the optional-type prescan without the json module (#29109)
- cgen: fix function-field calls on pointer-backed mutable receivers (#28758)
- cgen: request POSIX declarations for strict -std C flags on Linux (#29115)
- cgen: preserve value and reference types in imported map iteration (#29062)
- compiler: preserve fixed-array pointer semantics in translated code (#29080)
- v3: don't pad omitted C-style variadic args with an empty array (#28939)
- cgen: preserve Cocoa NSFont class declarations (#29027)
- transform: preserve container pointer aliases during iteration (#29119)
- cgen: initialize global pointers to fixed-array literals (#29094)
- cgen: detach threads of discarded spawns (#28898)
- cgen: stop dropping `arr.flags.set()`/`clear()` calls outside builtin (#29126)
- cgen: emit `__attribute__((naked))` for `@[_naked]` fns (fix #28869) (#28873)
- v3: harden asm goto lowering (case-insensitive mnemonics, lock-scope diagnostic) (#28477)
- fix(cgen): pass a mut parameter read by value to C functions (#28567)
- cgen: let the C preprocessor pick <intrin.h>/<dbghelp.h> in Windows snapshots (makev.bat cannot
  bootstrap with the bundled tcc) (#29147)
- cgen: recognize a file's own module in a qualified name (#28572)
- cgen: restore Windows Unicode APIs (#29145)
- v3: qualify imported enum defaults in fixed arrays (#28908)
- v3: use emitted fixed-array names in function pointers (#28902)
- cgen: guard Unicode APIs in portable C (#29166)
- cgen: preserve defaults on specialized generic structs (#28571)
- compiler: stop @[noreturn] from leaking through bare function names (#28905)
- cgen: fix MSVC winsock redefinition errors in programs that import os (#29190)
- v3: fix the bugs that stopped C translated by c2v (SQLite, libpq) from compiling and running
  (#29167)
- cgen: preserve parenthesized callback slot addresses (#29201)
- cgen: resolve Windows statistics and coverage clock dynamically (#29212)
- cgen: preserve websocket callback result and context ABIs (#29210)
- cgen: restore V debug line mappings and retain C debug sources (#29220)
- cgen: preserve C output-pointer storage on Windows (#29244)
- cgen: clear interface-bearing union storage before initialization (#29263)
- cgen: use brace initializers for static struct constants (#29284)
- cgen: distribute small programs across function generation workers (#29281)
- cgen: resolve fn pointer types when comparing optional return payloads (#29316)
- cgen: preserve untyped nil pointer arguments and mutable slots (#29314)
- cgen: preserve C23 boolean keywords (#29328)
- cgen: fix raylib header conflicts on Windows (#29340)
- cgen: keep main module enum types in the `main__` namespace (#29392)
- cgen: support `#flag -lfoo@START_LIBS` again (#29406)
- cgen: initialize map/array/chan fields of a struct global without an initializer (#29403)
- cgen: dereference a returned `mut` interface parameter (#29456)
- cgen: extend -check-overflow to negation, shifts and min / -1; add -check-casts (fix #29417)
  (#29470)
- transform, cgen: honour the zero-pad flag for floats in interpolation (#29504)
- cgen, transform: `${x:.N}` prints N decimals again, trimmed (#29489)
- cgen: keep a #line directive on its own line in the msvc lowering (fix #29463) (#29511)
- cgen: honor @[direct_array_access] for array element stores (#29512)
- transform: preserve sign, width, and precision in plus interpolation formats (#29524)
- cgen: keep interface box fields with a local struct homonym (#29526)
- compiler: fix `call().last()` running twice and three rejections of valid code (#29529)
- cgen: fix mutable pointer calls from mut value parameters (#29549)
- compiler: support unbound instance method values (#29551)
- v3: resolve runtime dependencies and reduce constant-table overhead (#29585)
- cgen: use typed fast paths for scalar array stores and appends (#29736)
- cgen: mix upper map key bits into hash buckets (#29685)
- cgen: preserve function parameters over foreign constants (#29689)
- cgen: preserve C function calls before field selection (#29690)
- cgen: emit prototypes for headerless path libraries (#29693)
- cgen: preserve dereferences of pointer alias parameters (#29658)
- cgen: retain current-module global storage types (#29665)
- cgen: keep canonical import paths stable (#29666)
- cgen: check string indexes before byte access (#29713)
- cgen: call specialized methods through selected declaration symbols (#29718)
- cgen: recognize array aliases in variadic spreads (#29667)
- cgen: retain function value storage addresses in voidptr casts (#29669)
- cgen: allocate persistent storage for map literal references (#29671)
- v3: reduce repeated compiler preparation and helper lookups (#29766)
- cgen: initialize global map literal references (#29768)
- cgen: declare Windows CRT environment startup function (#29912)
- cgen: preserve prototypes for resolved native source flags (#29915)
- cgen: declare generic pointees used by Result and Option wrappers (#30034)
- cgen: preserve global storage alongside callable names (#29922)
- transform: preserve materialized anonymous array storage (#30004)
- transform: compare recursive structs by value (#29923)
- cgen: retain header symbols for translated typed-only constants (#30029)
- cgen: emit fixed-array callback parameters with C pointer decay (#30077)
- cgen: share no-main initializer across cached module units (#30107)
- cgen: borrow temporary string keys during map equality (#30081)
- cgen: preserve stored pointers in mutable iteration calls (#30197)
- cgen: preserve declared names of C aggregate members (#30125)
- cgen: escape identifiers colliding with complex.h macro (#30109)
- cgen: remove includes from hello world and macOS self builds (#30215)
- cgen: preserve runtime, portable outputs, and backend compatibility (#30246)
- cgen: align header preflight and tolerate native cache creation races (#30249)
- cgen: emit minimal C without GC for literal output (#30238)
- cgen: retain portable snapshot runtime for literal output (#30273)
- cgen: place constructor and destructor attributes before declarators (#30225)
- cgen: preserve headerless hello output within hosted programs (#30272)
- cgen: add WINAPI to V-written C prototypes only for Windows targets (#30068)
- transform, cgen: promote i32, u32, rune and enum arguments of ...voidptr parameters to int
  (#30069)
- cgen: preserve main type arguments in generic interface dispatch (#30030)
- cgen, transform: make first()/last() of an empty array panic in array.first/array.last (#30010)
- cgen: flush stdout and stderr around the reports of failed asserts and tests (#30007)
- cgen: fix macOS CI with default module caching (#30388)
- cgen, bench: give the embedded peak RSS helper the type of its prototype (#30450)
- cgen: take the typed append path for scalar appends outside the main module (#30458)
- cgen: keep negated literals above INT_MAX signed on MSVC (#30448)
- cgen: reduce string literal declaration size with a macro (#30453)
- cgen: restore sysctl headers for BSD builds (#30464)
- fix flag-enum const initializers retaining result propagation (#30507)
- cgen: preserve implicit defaults for caller structs in generic constructors (#30465)
- cgen: normalize CRT-padded float exponents (#29917)
- cgen: make headerless core builds portable across OS targets (#30279)
- cgen: preserve import dependency order during cached startup and cleanup (#30467)
- cgen: fix native header ownership and module-cache fixtures (#29920)
- cgen: fix POSIX sync collisions and syncfs declarations (#30533)
- cgen: resolve enum shorthands in const fixed arrays against the element type (#30380)
- cgen: make portable compiler bootstraps headerless (#30546)
- cgen: preserve caller-owned shared and fixed-array defaults in generics (#30528)
- cgen: box a ?&S payload when assigning to a ?I field (#30471) (#30561)
- cgen: use the declared type for a type-only option/result global (#30473) (#30560)
- cgen: cache body import types and constant helper dependencies (#30597)
- transform: preserve guards in multi-value if expressions (#30568)
- v3: carry source type IDs through sum selection and recursive queries (#30643)
- cgen: keep Linux race tests running after assertion failures (#30653)
- cgen: restore live code reloading (#30656)
- cgen: embed SDK-backed Windows compiler bootstrap helpers (#30606)
- compiler, fasthttp: finish nil context, live entry and timeout test fixes (#30666)
- cgen, fastc: emit wmain on Windows to match the -municode link flag (#30672)
- cgen: use the system preamble for Windows TCC units that include the WinAPI atomic header (#30678)
- cgen: 13% faster self-host C generation, 18% lower peak memory (#30737)
- cgen: leave the errno accessor to a target that supplies its libc headers (#30552)
- cgen: split long string table literals for MSVC (#30569)
- cgen: let target headers declare errno accessors (#30589)
- cgen: initialize interface casts in consts at runtime (#30684)
- cgen: scope the _SL literal helper macro to the literal table (#30762)
- cgen, os: make the headerless vc snapshot compile on macOS, Android and the BSDs (#30775)
- cgen: declare the program's own C bindings in headerless C (#30781)
- cgen: link the x86_64 macOS SDK symbols of stat, readdir and friends (#30785)
- cgen: resolve fixed-storage const refs in their own source file (#30788)
- cgen, transform: make the generated C independent of the job count (#30795)
- fastc, transform: fix the FastC self-build of the full compiler (#30798)
- cgen: fix MSVC static local initializers (#30754)
- compiler: define ERROR_INSUFFICIENT_BUFFER in the headerless Windows prelude (#30769)
- cgen: fix macOS TCC atomic thread fence linkage (#30802)
- compiler: retain u32 type IDs through hot queries (#30685)
- fastc: constructs vlib's modules and tests use (#30647)
- cgen: emit the Windows core runtime helpers into the portable snapshot (#30635)
- cgen, transform: fill enum arrays, keep serial C fn-value prototypes, resolve imported free
  (#30843)
- cgen: C ABI export wrappers, .mm prototypes, inactive ObjC includes; update stale tests (#30845)
- cgen: link headerless Linux C on musl without -d musl (#30862)
- cgen, transform: default enum fixed arrays, struct arrays and missing map keys to the first member
  (#30864)
- cgen: keep negated u32 literals unsigned in translated files (#30865)
- cgen: store backed enums in shared wrappers with their backing type (#30866)
- cgen: pass the pointee to methods a pointer alias inherits via an interface (#30868)
- cgen: keep arithmetic const expansions parenthesized (#30803) (#30851)
- transform, cgen: infer `T` from `chan T` arguments of implicit generic calls (#30857)
- cgen, transform, types: fix shared fixed arrays, mut option payloads (#30871)
- transform, cgen, types: wrap plain mut values for `mut ?T`, unlock on failed test asserts, default
  C-valued enums (#30878)
- transform, types, cgen: check interface `as` casts, tag enums and fixed arrays in interfaces
  (#30879)
- transform, types, cgen: bind `if mut v := a` to `mut ?T` payloads, `mut ?T` params of fn values,
  casts of `mut` params (#30893)
- cgen: keep the address in unsafe integer casts of mut parameters (#30896)
- transform, types, cgen: block-scoped generic shadows, fixed literal elements, narrowed interface
  match, stale compiler tests (#30900)
- cgen: fix gcc error for fixed array receive in select (#29827)
- cgen: leave the declaration of syscall to <unistd.h> with the system headers (#30290)
- cgen, transform, types, tests: keep the C helpers apart from the program's functions, let a local
  that shadows a const win for &, unhang driver_cli_test (#30936)
- transform, cgen, fastc: overloaded operators in compound assignments on map entries and array
  elements, maps behind type aliases in FastC (#30949)
- cgen, transform, fastc: give operator overloads C names that no method can have (#30960)
- cgen: lower generic index operator calls once, fixing `b[i] = v` on generic structs (#30963)
- cgen, transform: treat parenthesized and folded float constants as f32 next to an f32 (#30982)
- cgen: preserve each module's C function return type (#30934)
- cgen: C.GC_stack_base stays complete beside a system header (#30972)
- cgen, transform: preserve mutable pointer argument slots (#30919)
- cgen: pass shared map payload to imported mut receivers (#30923)
- cgen: keep option, result and sum payload pointers visible to the GC (#30996)
- cgen: share sum cleanup and specialize ownership acquisition (#31026)
- cgen: use runtime storage for aggregate sum constants (#31019)
- cgen: omit unreachable cleanup after exiting if branches (#31018)
- cgen: avoid defining unused C structs (#31017)
- cgen: fix Windows TinyCC macro names and aligned stack allocation (#31065)
- cgen: fix OpenBSD struct stat and addrinfo layouts in the headerless prelude (#31119)
- operators: reject unsupported overloads, fix enum alias operators (#31101)
- cgen: cast string literals to u8* in static string initializers (C++ compatibility) (#31126)
- cgen: escape V identifiers named `min` and `max` from the Windows header macros (#31155)
- cgen: avoid Windows macro collisions in main functions (#31054)
- cgen: define __v_int/__v_uint and keep isize/usize in native C output (#31152)
- cgen: preserve deferred constant dependency context (#31055)
- cgen: deduplicate owned closure drop helpers by symbol (#31213)
- cgen: avoid double-dropping runtime-owned map keys (#31223)
- cgen: judge a cached module header's C includes by all of the module's sources (#31227)
- cgen: use v_free for boxed ownership cleanup (#31265)
- compiler: stop interning type spellings in cgen and transform name probes (#31279)
- cgen: keep the grouping of an infix inside an unsafe block operand (fix #31281) (#31337)
- cgen: evaluate arithmetic on untyped integer literals in 64 bits (#31358)
- cgen: retain explicit callback function pointer conversions (#31554)
- cgen: restore GNU C++ self compilation and temporary lifetimes (#31553)
- cgen: avoid invalid C casts for portable 128-bit integers (#31507)
- cgen: preserve native header packing with TCC on glibc (#31511)
- cgen: exclude float map formatting helpers from nofloat builds (#31535)
- cgen: preserve process arguments when initializing exported scripts (#31542)
- cgen: retain native C struct provenance in cached module headers (#31543)
- cgen: initialize interface metadata portably in older GNU C++ (#31555)
- cgen: use native libc declarations for hosted Vinix builds (#31560)
- cgen: preserve external linkage for exported object globals (#31561)
- cgen: emit x86 character operands as AT&T immediates (#31566)
- compiler: preserve declaration scope across embedded receiver traversal (#31583)
- cgen: declare alloca for TinyCC aligned local storage (#31545)
- cgen: escape non-ASCII bytes in C string literals (#31649)
- cgen: keep generated C separate from Objective-C++ source wrappers (#31668)
- cgen: restore RISC-V inline assembly lowering (#31663)
- cgen: include windows.h before shellapi.h (#31682)
- cgen: fix OpenBSD TinyCC preamble declarations (#31691)
- cgen: resolve debugger symbols through the loaded runtime module (#31735)
- cgen: exclude C callees from V constant dependency lookup (#31752)
- cgen: restore custom tracing with canonical hooks and V-only builtin lookup (#31758)
- cgen: use array initializers for fixed-array sum defaults (#31750)
- cgen: keep object linkage attributes off function-local statics (#31784)
- cgen: initialize object exports even when a V main is present (#31785)
- cgen: preserve native clock linkage in profiled macOS objects (#31796)
- cgen: preserve field and indexed for-post assignments (#31788)
- cgen: preserve captured diagnostics from Windows tests (#31808)
- cgen: declare TinyCC fences on FreeBSD and preserve BSD header aliases (#31839)
- cgen: protect BSD stdio declarations from function-like macros (#31838)
- cgen: use the current FreeBSD uname ABI in headerless output (#31837)
- cgen: preserve external ownership of fixed arrays (#31835)
- cgen: use FreeBSD system semaphore declarations (#31846)
- cgen: keep top-level assembly in its owning cache unit (#31847)
- cgen: use OpenBSD system semaphore declarations (#31850)
- cgen: preserve heap copies for self-freeing value receivers (#31874)
- cgen: initialize const fixed arrays of dynamic arrays at runtime (#31862)
- cgen: preserve unsigned byte pointers in string initializers (#31916)
- cgen: preserve string header reads in race builds (#31921)
- cgen: preserve free-function shadowing in incremental builds (#31934)
- cgen: keep cached export initialization consistent across main forms (#31942)
- cgen: retain the qsort callback typedef with target libc headers (#31992)
- cgen: avoid unsupported int128 runtime calls with Windows Clang (#31996)
- cgen, transform: fix data races between parallel helpers and the master thread (#32123)
- cgen: protect cross-bootstrap pipe macro from C prototype expansion (#32151)
- cgen: retain pipe2 prototype in translated C builds (#32159)
- cgen: avoid GNU libc basename collision in coreutils (#32177)
- cgen: omit phantom generic Result typedefs from unused callbacks (#32196)
- cgen, ci: fix master CI failures from ca5835f476 (v-analyzer, coreutils, prettier) (#32201)
- cgen, tests: fix Linux race detection and MSan CI failures (#32208)
- cgen: record array slice header reads in race builds (#32228)
- cgen: keep C++ atomic storage and pthread helper linkage compatible (#32247)
- cgen: keep bootstrap signal sets independent of SDK typedefs (#32257)
- cgen: fuse temporary bytes conversion chains (#32183)
- gen/c: honor native pollfd ownership when SDK headers are included (#32289)
- cgen: avoid null memcmp calls for empty array strings (#32299)
- cgen: preserve standalone poll and native-cache helpers (#32297)
- cgen: avoid copies in builder interpolation parts (#32179)
- cgen: preserve struct field lifetimes and portable option constants
- cgen: use portable nested aggregate constant initializers
- cgen: adapt capturing void closures passed as `fn (...) !` callbacks
- cgen: leave vlib/builtin modules out of native source include contexts
- cgen: recognize vlib files reached through links (#32004)
- cgen: record blank reads of struct values in -race -prod builds
- cgen: emit long else-if chains without nesting (fix MSVC C1026)
- cgen: keep nested fixed-array literal storage alive until it is copied
- Revert "cgen: record blank reads of struct values in -race -prod builds"
- cgen: copy a prep task's return type when its lists live in the scratch arena
- cgen: free the function items of an object file after its export wrappers
- cgen: copy only a string literal's bytes into a fixed char array field
- cgen: read a backed enum interface box in its backing type in method dispatch
- cgen: keep the runtime array helpers' calls when a module declares the same name
- cgen: do not print interface implementers of an interface value
- transform, cgen: keep a module's generic instance off the program's bare name
- transform, cgen: let the program's own type win over a module sum type's short name
- cgen: do not print C struct implementers in an interface's printer
- cgen: keep the guard of a shift by a local named like a module constant
- cgen: fix two interface dispatch cases that produced invalid C
- cgen: write heap sum literals with the sum's own type
- cgen: call a local generic closure value given explicit type arguments
- cgen: keep the type of a local fn value named like a function
- cgen: define an address-taken scalar const once in split programs
- cgen: print nested interface values only for their boxed types
- cgen: keep the diagnostics server headers out of the self-built compiler again
- cgen: initialize fixed-array sum fields in generic heap literals (#32774)
- cgen: give multi-level pointer struct inits their pointer C type
- cgen: copy only the renamed spans when naming cached string literals
- cgen: scan generated C for identifiers without a call per byte
- cgen: index generated C directly in the cache scanners
- cgen, markused: initialize the closure runtime state for lifetime-only programs
- cgen: offset translated voidptr values through u8*
- cgen: write a struct value cast to its own C type as the value
- cgen: keep 64 bit plain enum values for MSVC
- cgen: give a plain V fn named div a C name of its own
- cgen: export TinyCC Windows DLL functions with __declspec(dllexport)
- cgen: keep the ESC rune and $d string consts valid for MSVC
- cgen: drop casts of one-line struct typedefs from MSVC static initializers
- cgen: keep the value of a local named like a module global of another module
- cgen: escape the names small and hyper, which Windows headers define
- cgen: test the signature type before the cache demand of each function
- cgen: record cache declaration refs without a map per source
- cgen: scan the C directives once for all extern declarations
- cgen: scan the C directives once while preseeding C function pointer types
- cgen: keep OpenBSD thread-locals external under -flto
- cgen: Call a main-module error's msg() by its autofree C name (#33089)
- cgen: keep a none argument's own type before the enclosing context (#33083)
- cgen: exclude emscripten from the sys/ptrace.h preamble include (#33074)
- cgen: Free fresh print arguments under -autofree (#33100)
- cgen, transform: the C of a module does not depend on the rest of the program
- cgen: register the data of v.reflection in several functions
- transform, cgen: keep the asserts of test files with -prod
- cgen: declare closure context callback typedefs before the struct (#33177)

#### JavaScript backend

- js: avoid invoking native prototype accessors (#28357)

#### Comptime

- comptime: fold literal match expression branches
- comptime: reflect static method attributes
- comptime: classify main module aliases and interfaces
- comptime: refine reflected local declaration types
- comptime: preserve enum values during interpolation
- comptime: evaluate enum initializer function calls
- comptime: type reflected metadata variables
- comptime: borrow AST nodes while collecting reflected methods (#29311)
- comptime: preserve integer widths in enum helpers (#29604)
- comptime: fold static string bindings and unroll string sources (#29723)
- comptime: position generic reflection errors and consume error sentinels (#30127)
- comptime: preserve builtin-named fields in json2 encoding (#30592)

#### vfmt

- fmt: migrate deprecated `json` module usage to `json2` (#27804)
- fmt: keep call arguments expanded when written with a trailing comma (#27910)
- vfmt: use the v3 formatter backend (#28176)
- vfmt: preserve mut guards and or-block comments (#28246)
- vfmt: format assign.v with the v3 formatter (#28270)
- vfmt: fix non-idempotent blank line after a commented const (fix #28305) (#28306)
- vfmt: stop rewriting a NUL escape into an octal escape (#28309)
- vfmt: keep the space in `fn (` types and before a `$if` flag marker (#28310)
- vfmt: stop writing files that no longer parse, and make the formatter a fixed point (#28311)
- vfmt: preserve gated slice markers (#28316)
- vfmt: keep embed state out of field attributes (#28314)
- fmt: fix ECDSA and QUIC files (#28346)
- vfmt: preserve valid source during full-tree formatting (#28487)
- vfmt: preserve original string literal spelling (#28491)
- vfmt: normalize string literal quotes again, keeping escape spelling (fix #28511) (#28523)
- vfmt: fmt 2 more files
- vfmt: preserve sizeof expression operands
- vfmt, checker, v3: keep one-line bodies compact, fix issues found porting LangArena (#28969)
- fmt: fix repository formatting checks (#28981)
- fmt: preserve comments on compact match branches (#28989)
- vfmt: separate formatting from semantic validation (#29014)
- vfmt: preserve standalone sql query-data assignments (#29262)
- vfmt: preserve literals of lowercase types regardless of declaration order (#29562)
- vfmt: ignore dotted keywords when indexing type declarations (#29571)
- vfmt: align struct field attributes after default values (#30462)
- vfmt: preserve first-field attributes across formatter directives (#30517)
- vfmt, vgc: one space before an embed default, build vgc with tcc on arm64 and gcc 15 on musl
  (#30880)
- vfmt: split enum value alignment at standalone comments (#31384)
- fmt: preserve selectors in translated projects without inferred imports (#31552)
- fmt: expand the FastC type_idx pointer branch (#32029)
- fmt: expand long json2.encode calls written by the json migration (#32111)
- fmt: format pollfd SDK ownership checks
- vfmt: keep comma-less arrays free of a trailing comma (#33069)

#### Tools

- tools: retry transient test execution failures (#27764)
- json2: move module out of x and migrate vlib (#27759)
- tools: preserve Windows PATH in v symlink (#27783)
- v3: ownership followups; @[soa]; remove old v2 entirely (#27775)
- json: deprecate legacy module (#27769)
- tools: store the reporting V version in C error bug reports (#27795)
- ci: fix formatting, docs, and v-analyzer checks
- net.http: pool HTTP/2 connections over the Windows SChannel backend (#27712)
- net.mbedtls: track Content-Length/chunked framing in vschannel's one-shot HTTP/1.1 client (#27714)
- vgc: improve, big step forward (#27855)
- ci: add self-hosted macOS CI via local gitly_ci with live log streaming
- ci(gitly): run full macOS ci/macos_ci.vsh set; trigger on master+PR commits
- Add shared tccbin conformance test suite (#27924)
- fix(tccbin_tests): surface compile errors instead of swallowing them (#27935)
- ci: harden update_tccbin rebuild matrix (#27951)
- compiler, crypto, tools: fix five recent issues (#27964)
- ci: preserve tccbin workflows during rebuilds (#27971)
- ci: fix master portability failures
- cmd/tools/fast: rewrite fast.vlang.io as a veb + sqlite (ORM) web app (#27961)
- cmd/tools/fast: tighten benchmark table layout
- ci: fix macOS V3 rollout failures
- cmd/tools/fast: show v3 phase RSS
- cmd/tools/fast: note benchmark hardware
- compiler, runtime, ci: fix cross-platform regressions (#27975)
- ci: pair macOS-amd64 tcc.exe rebuilds with a freshly-rebuilt, dynamically-linked libgc (#27982)
- ci: harden macOS-amd64 tccbin publication controls (#28003)
- ci: skip net.quic header/packet protection tests on ubuntu-musl
- ci: fix master build failures
- ci: fix current cross-platform failures
- all: veb host controller (#28019), v new/init hang (#28061), v up libgc dependency (#27148)
  (#28089)
- make: accept usable TCC without local include path (#28092)
- tools: refresh bundled TCC during v up (#28096)
- vdoc, missdoc, cgen, doc: fix packaging/tooling issues (#28115, #28114, #28108) (#28121)
- thirdparty: add fail-closed tccbin automation control plane (#28137)
- ci: fix tccbin contract bootstrap (#28150)
- thirdparty: add managed tccbin baseline activation (#28154)
- fix remaining master CI regressions
- v3: make V3 the default compiler on Linux, report fallback bugs, and enforce it in CI (#28131)
- multiwindow/gg: add cross-platform multiwindow services and lifecycle safety (#28134)
- vself: support -b fastc (#28202)
- v3: bound Linux memory for large user builds (#28206)
- tools: stream v self output during v up (#28203)
- vrepeat: implement verbose command output (#28221)
- tools: cap automatic v test parallelism (#28247)
- builder: upload the full failing file in automatic C-error bug reports (#28234)
- v3: fix strict self-host compatibility and memory use (#28236)
- v3: speed up self-host compilation (#28258)
- vvet: count module-qualified function calls (#28222)
- ci: stabilize V3 formatting checks and GCC codegen (#28259)
- cmd/vvet: format analyze.v and vet_test.v (#28312)
- vself: restore TCC builds on Apple Silicon (#28328)
- vself: preserve the full CLI for V3 self-builds (#28333)
- asm: add raw templates and Intel syntax (#28358)
- vself: make macOS and Linux self-builds V3-only (#28378)
- vself: speed up Linux production builds (#28380)
- v3: restore V1 fallback without relinking V1 into v (#28417)
- ci: fix remaining v3 routing regressions (#28430)
- ci: fix remaining bootstrap targets (#28431)
- make: fix VC bootstrap without an existing V1 fallback (#28432)
- vup: report tool recompilation failures (#28436)
- GNUmakefile: bootstrap Windows from vc/v_win.c, not vc/v.c (#28441)
- vpm: warn when a module name is normalized into a different import path (#28152)
- tools: make git_argv.sh argv validation locale independent (#28028)
- tools: avoid repeated rebuilds in v up (#28472)
- v3: enable by default on BSD (#28475)
- v3: enable by default on Windows (#28479)
- v3: enable by default on every native host (#28488)
- v3: speed up BSD cold self-builds (#28493)
- tools: fix `output_normal.v` map-value-with-pointers warning (fix #28501) (#28503)
- ci: restore bootstrap and fix master failures
- make: install 0.5.2 release as V1 fallback (#28542)
- make: build V1 fallback on demand (#28549)
- make: prepare legacy support for lazy V1 (#28551)
- compiler: remove V1 entirely; make V3 the default compiler in vlib/v F (#28556)
- ci: restore coverage for promoted compiler (#28557)
- v3: fix option codegen bugs, restore V3 coverage in CI, cache tool binaries (#28568)
- self: handle name shadowing
- compiler, tools: fix `v retry` and `v build-tools`, and two bugs they uncovered (#28600)
- v3: remove the virtual `modules/` directory (#28575)
- compiler: fix Windows bootstrap after V3 promotion (#28606)
- compiler: expose crypto.subtle to V1 fallback (#28613)
- compiler: fix Windows V3 bootstrap regressions (#28619)
- tools: fix VLS source fallback (#28644)
- compiler: fix Windows BCrypt bootstrap (#28648)
- tools: compile all external tools with V3 (#28649)
- compiler: repair V3-only CI regressions (#28655)
- ci: temporarily skip multiwindow tests on GitHub Actions (#28684)
- modulecache,vself: prevent stale compiler state after updates (#28691)
- self: add missing }
- self: format after adding }
- make: fix Windows bootstrap compiler selection and failure handling (#28695)
- ci: refresh Win32 W3 pins and preserve Windows bootstrap failures (#28711)
- vtest: honor explicit CI tests and discover suffixed tests in dotted paths (#28712)
- tools: check-md: use only the first fence info-string token as the language (#28539)
- vet: keep diagnostic state reachable across files (#28720)
- ci: repair the Win32 W4 integrity chain (#28724)
- net.http: silence vschannel debug logs and use SCHANNEL_NAME on Windows (#28677)
- ci: preserve failures in BSD Tools CI shell steps (#28726)
- ci: stop macOS CI at the first failing test (#28761)
- testing: skip JS tests in ordinary sessions and explicit JS dispatch (#28782)
- ci: resume macOS CI at individual passing test files (#28783)
- ci: skip ownership tests on macOS
- tools: skip full JS examples under default V3
- testing: format resume filter
- tools: fix vsymlink build on Windows (explicit u32 casts for C API args) (#28846)
- testing: isolate test runner smoke checks from resume state
- ci: linux ci vsh fixes
- all: lots of mac/linux ci fixes
- v3: fix remaining macOS CI failures
- Merge commit from fork
- ci: shard macOS self tests across runners (#29039)
- testing: keep reporter state reachable during GC (#29000)
- testing: preserve exclusions through symlinked test paths (#29011)
- v3: stop module lookups at project boundaries, accept `@keyword` module names (port of #27281)
  (#29006)
- tests: port BSD Tools CI shell regressions to V (#28729)
- thirdparty/libgc: build gc.c against a lean windows.h (#29118)
- tools: install vdoc's markdown module before compiling it on demand (fix #28943) (#28965)
- makev.bat: fix -msvc bootstrap order and a noisy benign cleanup failure (#29100)
- json: remove the cJSON based json module; json2 replaces it (#29112)
- driver: remove the `-skip-unused` flag, since it is the default (#29124)
- addition: add (u/i)128 primitive types (#28877)
- all: remove the deprecated `byte` type, keep only `u8` (fix #29138) (#29141)
- vschannel: fix socket address pointers (#28861)
- vschannel: fix proxy CONNECT hostname encoding (#28862)
- vpm: fix compilation after err-less options (#29151) (#29178)
- vdoc: document the files of v.mod subdirs as part of their module (#28909)
- vtest-self: discover tests for the host architecture (#29213)
- all: fix the macOS CI failures on master (#29225)
- build: fix macOS bootstrap using the single vc snapshot (#29204)
- build: link Windows compiler stages outside the vc bootstrap (#29255)
- tools: add `v env` to report the compiler environment variables (#29280)
- tools: add `v tool` to run a tool module by name (#29292)
- tools: add v mod why to report module import chains (#29291)
- tools: add v clean to remove build executables (#29288)
- mcp: add `v mcp`, a Model Context Protocol server for the V compiler, and `v skills` (#29295)
- makev: retry MSVC bootstrap after stage build failures (#29339)
- compiler: fix macOS CI self-hosting and library regressions (#29319)
- compiler: fix macOS CI reflection and nested interface regressions (#29356)
- vpm: avoid stalled partial clones during module installation (#29363)
- os: deprecate command string APIs and migrate callers to argument arrays (#29365)
- tools: add `v skills update` to refresh skills that fell behind (#29359)
- makev: accept quoted targets so `v up` can update TCC (#29395)
- docs: describe `v skills update` where the command is documented (#29387)
- vpm: add `v why`, a read-only explanation of the dependency graph (#29405)
- tools: report the agent skills a `v up` left behind (#29382)
- ci, compiler: fix macOS CI failures (#29423)
- tools: give `v up` a `-h` that answers instead of updating (#29446)
- cmd/tools/vmcp: add `v mcp install` and `v mcp uninstall` (#29436)
- compiler: add -json-errors for machine-readable diagnostics (fix #29416) (#29453)
- protobuf: add a pure V proto3 runtime and the v pbgen generator (#29438)
- vpm: add v.mod.lock with pinned revisions, pseudo-versions, and --locked mode (#29439)
- v self: compile a production build as a single C unit (#29487)
- cmd/tools: link bcrypt when v self bootstraps vc/v_win.c on Windows (#29483)
- v up: recompile compiler only when needed (#29462)
- testing: report per-test folder creation failures (#29534)
- oldv: execute command strings with native shell quoting (#29535)
- testing: parse modern OpenSSL version from command output (#29533)
- fastc: build fastc into default V executables and support Windows hosts (fix #29421) (#29469)
- feat(vdoc): implement syntax highlighting for string interpolation (#29563)
- pbgen: emit files that are already v fmt clean (#29570)
- skills: report what `v skills update` will do, not just that something differs (#29573)
- vmod: return the shortest import chain in mod why (#29553)
- vpm: select Git tags from explicit semantic version ranges (#29600)
- vmcp: name the real reason `v mcp install` refused a file, and where the entry points (#29657)
- vmcp: make `--print` print something a reader can paste, and record where each path came from
  (#29678)
- vmcp: try the recorded compiler path when VEXE names one that is not there (#29699)
- vmcp: print the member to paste when a commented config is refused (#29703)
- vmcp: edit a commented config instead of refusing it (#29707)
- vpm: resolve shared dependencies across release graphs (RFC phase 1) (#29721)
- vpm: dev_dependencies, min_v, and root-only dependency_overrides (#29680)
- vinit: read module name from existing v.mod (#29755)
- vdoc: share one highlighter between the terminal and HTML output (#29750)
- arm64: support compiler self-hosting on macOS (#29758)
- vcreate: reuse the v.mod name when `v init` finds one already there (#29754)
- vcreate: write AGENTS.md on v new and v init (#29752)
- vet: preserve diagnostics across directory callbacks (#29765)
- vpm: honor retracted release ranges (#29769)
- driver, tools: do not pick TCC implicitly on macOS 27 (#29745)
- vmcp: shrink tools/list and lock it with a token budget test (#29773)
- thirdparty: build the macOS arm64 tcc with the older Mach-O fixup format (#29783)
- vdoc: highlight enum values, attributes, map types, comptime and format specs (#29782)
- doctor: report missing Windows tools as unavailable (#29790)
- vpm: resolve development dependencies of the root project (#29791)
- tccbin: rename the stat snapshot field index to file_index (#29826)
- vmcp: page v_stdlib_doc listings and clamp v_files limit (#29802)
- vpm: update every alias of a targeted repository (#29804)
- vmcp: page check/run diagnostics with max_diagnostics (#29805)
- vpm: bound the resolver temp path components so a clone fits MAX_PATH (#29820)
- vpm: clone installs one commit deep, and update a shallow clone correctly (#29823)
- doctor: report the vlib that the compiler uses, and flag a mismatch (#29960)
- tools: remove unused arg_needs_no_quoting from vretry (#30037)
- tools/vmcp: build the Windows argv helper only on Windows (#30038)
- vretry: keep the first argument of a direct run (#30039)
- vpm: move unused resolver helpers out of the tool build (#30042)
- tools: let the launcher own the command name for timeout, download, diff, repeat, time (#30086)
- tools: fix build-tools -N -W -check errors outside Windows (#30028)
- compiler: enable module caching by default (#30189)
- vup: refresh cached vlib modules after updating (#30188)
- vpm: registry protocol, client, server and install consultation, one linear branch (#30185)
- vup: preserve live refresh source selection and cache identity (#30213)
- tools: let the launcher own the command name for cover and gret (#30217)
- v up: refresh only TinyCC cache configurations (#30244)
- vpm: add the registry client and server (#30015)
- v ls: let --check reach the installation report (#30408)
- vpm: handle Windows Git paths and local clone arguments (#30419)
- compiler: reject production TinyCC builds and preserve tool/cache behavior (#30418)
- vdoc: tell modules from variables, highlight escapes and C strings (#29854)
- bootstrap: fix Linux peak RSS type conflict in stale vc snapshots (#30460)
- tccbin: bump the bootstrap V snapshot to c3063f8ca5 (#30466)
- v doctor: run the V_REPO fetch with split argv and a separator (#30315)
- v test: do not duplicate VFLAGS into each test compilation (#30347)
- v up: keep unchanged module cache refreshes quiet (#30534)
- vpm: restore the dependency count in verbose install output (#30547)
- testing: keep the previous resume record when a Windows replace fails (#30548)
- v3: store source type spellings as u32 indexes (#30531)
- makev: self-hosted fallback and Boehm thread registration on Windows (#30278)
- x.crypto: remove unused ML-DSA OpenSSL dependency (#30603)
- makev: link Windows helper sources into the snapshot bootstrap (#30673)
- makev: link native Windows helpers into vc bootstraps (#30668)
- build: link the installed Windows TCC bundle's OpenLibm in direct links (#30757)
- builtin, driver, cgen: make -freestanding build and run on Linux (#30794)
- tccbin: fix durable Git deadline overflow and pipe width (#30741)
- vtest: mark ownership tests with a `// vtest ownership` directive (#30801)
- cmd: wire sessions, login and request identity into the veb starter template (#30733)
- vpm: report a broken project v.mod from v install instead of panicking (#30750)
- cmd: add a v generate tool writing model structs and controller stubs (#30731)
- tccbin: build the macOS Phase A validator against the pinned TCC bundle (#30780)
- tccbin: link -lbcrypt in the Windows bootstrap of the vc snapshot (#30805)
- cmd/v, tools: add ~/.v/tools fallback, toolcache diagnostics, and ext... (#30686)
- vdoc: only highlight V code blocks as V (#30695)
- v3: compile Vox, the V browser (#30793)
- thirdparty: add TinyCC build scripts for the Linux arm64, musl arm64 and arm bundles (#30817)
- vgc: support tcc. (#30619)
- vpm: refuse world-readable signing keys, never assert SBOM license conclusions (#30626)
- tccbin: build cmd/v in two steps on Windows, as makev.bat does (#30809)
- tccbin: run durable Git commands through os.exec argv (#30810)
- vsymlink: install a POSIX shell shim next to v.bat, document and suggest the fmt hook (#30634)
- tccbin: pass the selected cc to the Windows cmd/v build and update contract checks (#30836)
- tccbin: resolve Windows git as cmd.exe does and refuse cmd.exe syntax in batch wrappers (#30839)
- tccbin: bound schema integers to int32 and cache schema references (#30840)
- vdoc: show attributes in text output, fix deprecated and attribute badges (#30858)
- tccbin: keep the schema reference cache in the validator context (#30875)
- v cover: report and generate the tests a run never entered (#30554)
- build: preserve installed Clang Windows target and SDK (#30573)
- build: repair Windows stage runtime linkage and native declarations (#30567)
- vgc: fix allocation from several threads with tcc on Linux (#30897)
- builtin, types, cgen, driver, make: bootstrap 32-bit hosts from the one vc/v.c (#30907)
- cmd/tools, ci: fix four failing master jobs (#30894)
- tools: keep the V3 module cache shared across `v test` sessions (#30902)
- vgc: keep memory bounded: gc_collect(), string trigger, span reuse, all spans swept, packed
  metadata (#30933)
- thirdparty: keep the compat gc.h GC_noop1_ptr fallback weak under TinyCC with glibc (#30943)
- vgc: Windows threads, stacks and span reuse; Boehm meanings for gc_heap_usage(); heap past 4 GB
  (#30953)
- tools: profile Clang production self-builds (#30962)
- vgc: own globals and frames are no roots, per-thread counters, cross builds, TinyCC Windows
  declarations, top-down heap on Windows (#30981)
- tccbin: render vc.lock and add a no-write vc-lock-dry-run (vc.lock sync, phase 1) (#30939)
- tools, ci: vcgen.vlang.io service for vlang/vc, and split gen_vc_ci.yml (vc.lock sync, phase 2)
  (#30942)
- vdoc: document the generated enum methods, highlight generic calls and keyword enum fields
  (#30973)
- build: fix Termux bootstrap and failure log collection (#30903)
- compiler: reduce type and escape-analysis work, preserve PGO (#30991)
- translate: build c2v without obsolete experimental flag (#31008)
- vup: preserve unchanged compatible Linux TCC bundles (#31038)
- thirdparty/libgc: scan thread stacks at every byte offset (fix #30995 for structs) (#31000)
- vdoc: support `v doc -os cross`, documenting the symbols of all platforms (#31002)
- tccbin: derive the Windows patch count, fix gcc>=14 provenance types, keep the vc c3063f8
  bootstrap working (#31062)
- compiler: deprecate isize and usize in favor of int and uint (#31113)
- vvet: keep `$if` branches for other platforms (fix Linux CI) (#31118)
- vdoc: remove the unused without_line_comment (fix `-W` build-tools) (#31111)
- tools: do not pad the numeric worker args of v test-parser (#31125)
- vgc, driver, sync: static MinGW runtime, TinyCC TryAcquireSRWLock*, high arenas, STW backoff
  (#31108)
- tcc: count only file-backed pages in chained-fixups page_count (#29744) (#31146)
- ui2 induced sokol gg improvements (#31051)
- vdoc: replace external markdown dependency with vlib/x/markdown (#31058)
- thirdparty/libgc: reinit the child locks by copying static initializers (#31071)
- tools: vclean refuses to remove the V compiler itself (#31075)
- make: build post-bootstrap V programs with -gc none on Alpine (#31143)
- gg, test-all: repair macOS drawing bridges and portable C checks (#31157)
- fastc: speed up full compiler builds (#31045)
- vdoc: make documenting large modules linear, and the html output faster (#31068)
- ci: port Python helpers to V while preserving remaining coverage (#31074)
- tools: use current serial compiler self-check in test-all (#31165)
- tccbin: refresh the immutable validator bootstrap (#31163)
- tools: keep the git pre-commit hook runnable by V releases (#31216)
- ci: fix macOS bootstrap and example builds (#31205)
- cleanup: remove remaining deprecated size aliases (#31203)
- cache: reuse bootstrap builtin objects in test builds (#31219)
- fontstash: isolate implementation from external stb_truetype (#31193)
- compiler: compile vox2 with ~14% fewer instructions; add -show-instructions (#31274)
- Improve Solaris/NetBSD/DragonFlyBSD support (#31262)
- compiler: build C-only self-hosts and load optional backends on demand (#31367)
- vself: explicitly prune unused SSA in bootstrap builds (#31369)
- driver: preserve Windows debug information when adding resources (#31373)
- ci: keep GPU probes awake and build the emulator as a project (#31409)
- ci: fix Windows multiwindow and bootstrap contract failures
- ci: restore Windows tool caching and graphics checks
- ci: keep Windows tool cache paths within MSVC limits
- ci: refresh Win32 W5 integrity pins and validate source drift
- ci: align Windows checks with the V3 compiler and renderer
- ci: fix Windows fallback installation and renderer failure probes
- ci: fix Windows cache paths and renderer resource cleanup
- tools: remove retired minify annotations from CI tools
- vgc: use Windows processor yield intrinsic with MSVC
- compiler: restore opaque native headers and bound Volt build memory (#31491)
- bootstrap: relocate native include paths on Windows (#31494)
- vtest: remove an obsolete musl self-test skip (#31525)
- vgit: resolve the parent before a worktree directory exists (#31526)
- vmcp: preserve exact JSON integer arguments (#31536)
- tccbin: add the macos-arm64 toolchain profile and an observation producer (#31426)
- tools: wipe caches after v up instead of replaying configurations (#31594)
- bootstrap: preserve the native memory-file const qualifier (#31626)
- pbgen: restart enum alignment after comments (#31658)
- bootstrap: omit unused trailing C language reset (#31687)
- machosign: keep portable bootstrap snapshots independent of Darwin helpers (#31722)
- builtin: preserve VGC roots under address and memory sanitizers (#31761)
- vdoc: do not use the comments of undocumented symbols as the module description (#31472)
- vdoc: drop the stale `markdown` dependency (#31653)
- vup: leave TCC alone when its upstream branch has not moved (#31809)
- ci: fix Debian Linux self-test regressions (#31768)
- vmod: stop direct why queries before traversing dependencies (#31814)
- vmod: avoid macOS GC retry aborts during import discovery (#31816)
- vdoc: render GitHub Flavored Markdown in the html output (#31798)
- help: remove obsolete -check-return flag (#31855)
- ci: warm and reuse module caches for macOS app checks (#31919)
- tools: preserve BSD special permission bits in fallback installation (#31911)
- ci: expose nested musl smoke progress on current PR sources (#31926)
- launcher: build the test runner for the host C backend (#31868)
- release: add native Windows ARM64 artifacts (#31861)
- oldv: use GNU make to provision TinyCC on BSD (#31962)
- gg.canvas: exact Skia Graphite rendering with gg/sokol (WIP) (#31826)
- tcc: parse Linux arm64 signal headers that use __u128 (#31983)
- compress.zstd: include stdint before MSan declarations (#31998)
- ci: split VSL and VTL workloads across consistent revisions (#32003)
- tools: avoid shared PRNG race in concurrent test resume saves (#32028)
- ci: run master Linux pipelines through Gitly CI on play
- ci: register Gitly problem matchers from the runner checkout
- ci: unzip V1 fallback release with bootstrap V when system tools are absent (#32032)
- ci: retain warmed caches and use an optimized Gitly test compiler
- ci: keep compatibility compiler caches off the bounded home tmpfs
- ci: show per-file progress in the Gitly Linux test suite
- fastc: preserve production optimization and native cache reuse (#32062)
- ci: run Brotli module-cache tests with TinyCC on Gitly's 2 GiB runner (#32068)
- ci: format Gitly Linux configuration for workflow lint (#32075)
- vdoc: prevent bare runtime docs from overwriting builtin.html (#32089)
- vup: preserve caches when nothing is updated (#32092)
- ci: label OOM failures and continue remaining Linux tests
- ci: stop Gitly Linux tests at the first failure
- ci: fix macOS runners and preserve shared temporary files (#32106)
- ci: allow three hours for the serial Gitly Linux pipeline
- ci: use the resolved VSL revision in VTL test shards (#32130)
- ci: isolate Windows TCC vet and format sessions to release GC memory (#32131)
- ci: allow five hours for the serial Gitly Linux pipeline
- ci: allow slow musl smoke and use HTTPS for MySQL apt (#32140)
- ci: gate all master checks behind bootstrap and formatting (#32137)
- ci: fix remaining ThreadSanitizer tools failures (#32146)
- vdoc: keep the text around examples, and fix doc comments that render wrongly (#32126)
- ci: normalize musl smoke and C-only Windows test formatting (#32155)
- ci: run tests with shared optimized V compilers (#32147)
- tests: budget slow Windows TCC openlibm fixture startup (#32190)
- compiler: select the host backend for native aliases (#32221)
- compiler: honor -arch when selecting the native backend (#32227)
- ci: expect the gcc self-test shards' Windows build step
- bootstrap: prevent libc pollfd clashes in vc snapshots across Unix targets (#32229)
- bootstrap: keep poll bindings independent of native libc headers (#32236)
- build: bootstrap Termux v1 with Bionic system headers (#32233)
- amd64: rename x64 backend and reject SSA errors before ELF generation (#32199)
- tools: budget 2 GiB per automatic v test worker (#32168)
- tools: preserve FreeBSD time types in headerless vc bootstrap (#32240)
- thirdparty: fix the tccbin preservation test for the macOS arm64 patch step (#32021)
- bootstrap: preserve legacy x64 backend skip defines
- ci: align Windows bootstrap contracts with platform gates (#32251)
- tools: isolate vc compatibility FIFO reader from filter signals (#32296)
- vpm: tolerate concurrent module store creation (#32295)
- testing: always remove test binaries after execution (#32347)
- ci: check formatting in every bootstrap producer
- vpm: install checksum-pinned native binary assets (#32363)
- ci: accept wrapped Windows bootstrap dependencies
- test-self: skip gg.canvas tests on the Ubuntu musl image
- test-self: skip the OpenSSL proxy origin-form test under MSan
- testing: share compiler workers across concurrent tests (#32390)
- testing: detect MSan audio instrumentation and guard musl graphics
- tools: wait for the watch prompt and respect musl graphics dependencies
- tests: reuse the retry suite as its argument probe
- tests: let the fast stage parser test build without the whole tool
- tools: probe for node, databases and libraries only when a test needs them
- tests: drop the musl skip entry for the moved fast bench test
- tests: skip vlib/sokol/sapp in the musl self-tests
- tests: exclude vlib/v/compiler_tests from test-self on Windows too
- tests: skip cached_interface_dispatch_test in the musl self-tests
- gen_vc: make bootstrap snapshot includes relocatable (#32740)
- compiler: remove the V 0.5.2 fallback (#32745)
- tools: share cached native objects between test sessions
- tools: let `v test` build the V3 compiler once for compiler tests
- tools: let `v test` share an ownership compiler between ownership tests
- tools: remove failed test sessions that hold only compiler caches
- tools: run the internal tests of a module as one binary in `v test`
- tools: batch `main` tests too, and bound the memory of a batch in `v test`
- tools: keep test files apart whose constants another file uses as a word
- ci: let prepare_v.sh generate and install the optimized compiler separately
- tools: ignore string literals when grouping tests into batches
- tools: batch test files whose build constraint holds
- tools: let batched test files share test function names
- tests: drop the fallback switch from tests that the removed fallback made dead
- tools: stop setting the removed V_MACOS_V3_NO_FALLBACK switch
- vpm: reuse the clone that read a release's retractions as its candidate
- tools: do not run the FastC tests on Windows in test-self
- tools: run each test file once when v test arguments overlap
- tools: batch tests whose names only end like an excluded call
- Wasm runtime (#32817)
- tools: batch test files that only unset environment variables in testsuite_begin
- tools: batch test files with the same vtest vflags
- tools: batch test files marked // vtest ownership
- tools: batch test files that restore the environment variables they set
- tools: batch test files whose path enables globals
- tools: batch _test.c.v files with the other tests of their directory
- tools: batch test files marked vtest retry with each other
- tools: batch test files that restore the working directory they change
- tools: let v test write the list of failed files to VTEST_FAILED_LIST
- tools: run the builds of v build-vbinaries side by side within a memory budget
- tools: run v vet and v fmt -verify over up to 64 files per command in test sessions
- tools: let v fmt -inprocess -l format the files in its own process
- tools: run test-fmt with v fmt -inprocess -l over up to 64 files per command
- ci: give Linux and portability independent master queues
- tests: exclude skipped files from shared compiler preparation
- tests: honor build constraints when preparing shared compilers
- tests: bound the shared compiler candidate scan
- tests: skip shared compiler preparation for resumed successes
- ci: restore musl cached-interface coverage and native regression gates (#32734)
- thirdparty: sign the macOS TinyCC outputs in process instead of running codesign
- Revert "thirdparty: sign the macOS TinyCC outputs in process instead of running codesign"
- thirdparty: copy small structures inline in the macOS arm64 TinyCC
- tools: shard `v test-self` by chunks of the tests of one module in one folder
- tools: build up to 32 internal tests of a module into one test binary
- tools: batch tests whose testsuite_begin only resets VFLAGS for MSVC
- tools: batch `main` tests with globals, keep `before_each` files apart
- tools, cgen: run the suite hooks of each batched test file around its tests
- tools, driver, cgen: batch test files that declare types of one name
- tools, driver, cgen: batch test files that declare functions of one name
- tools: batch test files whose testsuite_begin sets the same variables
- tools: start the test units that run other programs first
- tools: let `v test-self` leave out the compiler's unit tests
- tools, driver: batch test files that declare constants of one name
- db.pg: pad base64 in the Linux cross build's libpq stubs
- vtest: keep the `x_test.c.v` tests of vlib/v in `v test-self`
- tools: start the test files that are built with `-prod` first
- Revert "tools, ci: leave the compiler's unit tests out of Linux test-self"
- ci: stop the emulated bootstraps after the compiler that the snapshot builds
- all: format the nine files whose arrays #33069 leaves without a trailing comma
- tools: batch tests by the large modules they import, over whole folders
- tools: put at most one test file that takes minutes into a batch
- ci: do not build compilers that the jobs replace
- testing: do not batch files with different include directories
- testing: do not batch files that read the name of their executable
- ci: run the shards of VTL's tests at the same time in one job
- vpm: start git less often
- testing: limit how long a test program may run with VTEST_RUN_TIMEOUT
- ci: isolate concurrent VTL shard workspaces (#33158)
- ci: skip the throwaway compiler's module cache warmup
- tools: reduce source scans when scheduling self tests
- v ls: identify the vlang/vls project
- tests: balance MemorySanitizer shards by estimated test cost
- tools: fetch only the selected Linux TCC branch initially
- tools: skip the preflight request on fresh Linux TCC clones
- build: register Linux CI problem matchers without compiling a tool
- ci: skip the redundant TCC report for the MemorySanitizer bootstrap
- tools: fetch Linux TCC history on demand in CI
- tools: speed up the VC compatibility scan
- tools: allow PGO with parallel production self-builds (#33232)
- tools: restore TCC history fallback with older Git
- vmod: add require_vprod project option (#33254)

#### Operating system support

- macos: fix native release and Linux cross compile
- macos: add typed Objective-C message senders
- macos: keep Objective-C declarations compact
- macos: fix V3 module caching for UI builds (#28386)
- macos, ios: compile both modules for `-os ios`, not only macOS (#28402)
- macos: let the bundled tcc build programs using objc headers and frameworks (#29187)
- windows: preserve SDK DWORD output pointer types (#30605)
- windows: long paths in the build pipeline; fix the GetTempPathW hang on long TMP (#30777)
- macos: fix failures in the default-cache CI run (#31031)
- windows: preserve external executable manifests (#31012)
- windows: create boehm pool workers with GC_CreateThread in native helper (#31356)
- macos: restore TCC defaults and fix V1 release installation (#31382)
- macos: preinclude the Objective-C bridge before runtime headers (#31760)
- termux: fix TCC linking and native C cache publication (#32235)
- windows: find checkout-owned headers in TCC bootstrap paths (#32744)

#### Examples

- x.multiwindow/gg: complete native rendering integration part3 (#27823)
- crypto.rand: make read fill an existing buffer (#27920)
- examples: match wkhtmltopdf integer ABI
- ci: fix V3 Linux rebuild regressions
- ci: fix remaining V3 default compiler failures
- v3: make `int` 64-bit on 64-bit targets (i64), 32-bit on 32-bit (i32) (#28293)
- ci: repair master regressions and formatting (#28317)
- crypto.scram: add SCRAM (RFC 5802 / RFC 7677) client and server (#28142)
- cleanup: replace C.NULL with unsafe { nil } (#28916)
- examples, docs: use 64-bit registers in the amd64 inline assembly example
- encoding.cose: add COSE (RFC 9052) and CWT (RFC 8392) modules (#27111)
- net.http.signature: add HTTP Message Signatures (RFC 9421) module (#27113)
- all: fix the macOS CI failures after #29162 (#29180)
- net.grpc: add an experimental gRPC client and server (#29285)
- mcp: add support for protocol revision 2026-07-28 (stateless core) (#29308)
- examples/grpc: generate the kv codec with v pbgen instead of hand-writing it (#29481)
- examples: restore pendulum verbose progress helper (#29561)
- new module: x.progress (#29759)
- examples: add Emscripten V WebAssembly playground (#29741)
- examples: fix `v should-compile-all examples/sokol` errors and notices (#30195)
- Image decoder (#30206)
- doc: point hot code reloading at v watch, not v -live (#30376)
- Remove two unreferenced byte-identical duplicates (#30663)
- examples: add Collatz Conjecture and Pell numbers benchmark example (#30899)
- sokol: fix sokol.audio on Windows TCC and fix simple_bytebeat example (#30892)
- Fix macOS CI with default caching and integer migration (#31154)
- gg: pure-V sgl renderer (gg/render) with CPU rasterizer backend (#31067)
- Port remaining Objective-C code (clipboard, tray, gg, ios bridge) to V (#31077)
- examples: added a complete ARM64-inspired toy software emulator & bytecode interpreter (#31306)
- Native backends: hot code reloading by modifying running binary (#31231)
- ci: fix macOS formatting and reverse iterator expectations (#31389)
- tests: fix macOS graphics and race suite compilation
- sokol: use int byte counts in the multi-shader example (#31660)
- szip: bug fix in szip, new viewer's features. (#31598)
- examples: use the gg renderer for TTF drawing (#31713)
- examples: complete the Mandelbrot color palette (#31736)
- wasm: expose shared allocator and document host embedding (#32814)

## V 0.5.2

*12 Jul 2026*

#### Improvements in the language
- Implement @[soa] struct attribute for Structure of Arrays transformation (#26738)
- Initial version of ownership via -ownership. All logic is behind comptime, so it won't have
  any speed/size impact on normal V (#26852)
- VGC, a concurrent tri-color mark-and-sweep GC translated from Go (#26739)
- ios and macos modules that allow writing code without Objective C
- Optional error parameter for closing channel (fixes #19203)
- Allow negative indexing of array like `arr#[-1]` (fixes #24066)
- Add power operator `**` (fixes #24067)
- BusyBox shebang #!/usr/bin/env -S v run (fixes #26820)
- Add ability to view code coverage output in editor (fixes #24416)
- Add new standard module: mcp (Model Context Protocol integration) (fixes #25694)
- Add operator overloading for `[]` (fixes #23177)
- vweb removed entirely (it was deprecated and replaced with veb a while ago)
- Comptime $if bsd (#26983)

#### V interpreter
- v2 eval backend (#27528)

#### Breaking changes

#### Checker improvements/fixes
- Allows you to pass a numeric value to JS.Number without a cast (fixes #24677)
- Add self-comparison and always true/false branch warnings (fixes #23404)
- Fix byte/u8 array param type checking and var-fn name clash (fixes #26492)
- Skip ref field init check when default expr exists (fixes #25213)
- Add error test for Result type in struct init fields (fixes #18210)
- Support smartcasting on index expressions (fixes #26550)
- Fix embedded struct member visibility (fixes #13607)
- Fix enum variant equality test is not commutative (fixes #10331)
- Fix implementing a generic interface using a concrete type does not compile (fixes #24060)
- Fix local variable with module before should give a compiler error (fixes #10658)
- Fix compiler omits to define struct method used in generic function (fixes #26419)
- Fix cannot sort 2d array (fixes #23892)
- Fix i64 transfer to f64 should be explicit (fixes #14934)
- Fix "Builder Error" when defining field `gg gg.Context = unsafe {nil}` not as a pointer (fixes
  #15201)
- Fix aliased pointers not recognized (fixes #24621)
- Change array initialization syntax (fixes #7061)
- Fix confusing error message when test file gets an invalid name (fixes #15642)
- Fix arrays.sum([]) or {panic(err)} produces misleading error message (fixes #22859)
- Added support for hover function declaration (#26789)
- Fix orm compiler crash (fixes #18269)
- Fix multiple bugs related to alias + reference (fixes #24010)
- Fix [params] struct visibility error location (fixes #16389)
- Fix immutability of variable may be broken (fixes #17135)
- Fix arithmetic operator overloading result type (fixes #23194)
- Fix type-casting issue with generic function as argument (fixes #21132)
- Fix cannot use &int as &&int in argument (fixes #23019)
- Fix implicit cast inconsistency (fixes #26759)
- Fix using sum type or interface for os.file.write_struct (fixes #19117)
- Match on mutable sumtype doesn't compile (fixes #16506)
- Custom error without `IError()` crashes V (fixes #16921)
- Cannot return a function from a generic function (fixes #22011)
- Unexpected sizeof() result on union (fixes #23141)
- Array returned by function bypasses illegal sumtype conversion checker error (fixes #23271)
- Duplicate case value (fixes #25240)
- SIGSEGV termination with os write_struct() and read_struct() when in separate v files (fixes
  #11285)
- Generics not passed to arguments when argument has a struct with generic (fixes #24318)
- Generics compile failure (fixes #24471)
- Immutable instance of a struct can be modified via interface (fixes #23509)
- Should report `unused parameter` in function parameters (fixes #26213)
- Passing a function to a function as a parameter does not work (fixes #22008)
- Error behavior in array of sumtype has array subtype (fixes #26363)
- Builder error "This should never happen" (fixes #12434)
- Match []u8 gives &[]u8 (fixes #24054)
- Unresolved variable in `defer` (fixes #17309)
- C compilation error with shared struct (fixes #25160)
- Error casting aliases to generic types (fixes #13863)
- Map key type `time.Time` not supported (datatypes.Set[time.Time]) (fixes #25013)
- Field does not exist with embedded structure and sumtype variants (fixes #11290)
- Specific array initialisation fails (fixes #14261)
- Some bug with comptime (fixes #26234)
- Creating array as value of map must be explicit when using `<<` (fixes #18160)
- V compiler bug: error when casting a generic function intricated in a generic type used in a
  generic sum type (fixes #25930)
- Cannot convert 'struct _option_string' to 'unsigned char *' (fixes #26347)
- Shared work on primitive types (fixes #25611)
- V sometimes thinks 1 == &1 (hidden dereferencing that shouldn't be there?) (fixes #11543)
- Wrong type is inferred in generic (fixes #19036)
- Invalid memory access with array of empty interface return type (fixes #24864)
- Fix generic type mismatch with generic functions from multiple sources (fixes #25217)
- Fix veb c compilation error when context not mutable (fixes #25361)
- Fix inline array index assignment with literals (fixes #9691)
- Fix c binding compiling to wrong c intermediary (fixes #19046)
- Fix cannot use $if/$else to set value of enum (fixes #23336)
- Fix return error() in match (fixes #16387)
- Fix cannot implement empty interface with different interface (fixes #24193)
- Fix select chan timeout (fixes #15269)
- Fix null pointer constructed and dereferenced in safe code (fixes #20497)
- Fix compiler bug when running tests (fixes #18121)
- Fix cannot match generic type in generic function (fixes #24648)
- Fix implicitly-added str method not available to interfaces (fixes #24791)
- Fix passing function as argument to vec.mul_scalar (fixes #25829)
- Support flag_var bitwise_operator= .enum_flag (fixes #20940)
- Fix duplicate case value for match with u8 and int (fixes #26627)
- Fix sumtype else branch of if !is should consider smartcast (fixes #13587)
- Fix referenced operator overloading not working (fixes #15551)
- Fix clang build generic issue (fixes #15285)
- Fix incorrect memory access with generics passing array (fixes #26587)
- Fix c compile error with ui.window.on_resize (fixes #13339)
- Fix passing normal array to array of interface type (fixes #18920)
- Fix enum values set with constants from $if/$else (fixes #23348)
- Fix array of variant not accepted for array of sumtype (fixes #24140)
- Fix arbitrary pointers in safe code (fixes #25247)
- Fix builder error when using function types from a module (fixes #18853)
- Fix broken operator overloading for aliased arrays (fixes #23213)
- Fix veb closure middleware generic inference error (fixes #23868)
- Fix guards being ignored (fixes #24401)
- Fix c error printing reference of a non-integer variable (fixes #23461)
- Fix cannot return struct implementing interface with return match (fixes #24148)
- Fix dereference of T after $if T is $pointer (fixes #25619)
- Fix error compiling a type alias with match (fixes #13860)
- Fix clang build error with if expr in or block (fixes #15214)
- Fix error message for missing import or block path (fixes #21533)
- Fix c structs pub inconsistency (fixes #22293)
- Fix pub field of private struct accessible outside module (fixes #26625)
- Fix generics relying on symbol declaration order (fixes #24678)
- Fix undeclared c constant not being checked (fixes #15893)
- Fix implementing generic function for generic function type (fixes #18037)
- Add declaration errors for unused functions and constants (fixes #19079)
- Fix int <-> u8 promotions (fixes #25936)
- Fix optional value in maps not allowed (fixes #26235)
- Fix type-casting issue when providing generic function as argument (fixes #21132)
- Fix consecutive asserts ignoring previous (fixes #24194)
- Unknown type for json.decode with nested generics (fixes #22220)
- Mutating immutable variable (fixes #21080)
- Error handling, compile error (fixes #20980)
- V error not allowing locking of element in array of shared structs (fixes #23449)
- Cgen, checker: pointer in generic function (fixes #22791)
- Support smart casting receiver var (fixes #24670)
- Test vlib/v/tests/aliases/modules/value/value_test.v failed in a single file (fixes #26103)
- Misleading or wrong error message in UTF-8 byte sequence verification (fixes #25874)
- Compiler accepts &int as a key for map[int]int (fixes #23069)
- Incorrect error message when importing modules indirectly (fixes #16271)
- Asm bad operand with opcode error (fixes #10708)
- Mutability breaks encapsulation principle (fixes #24719)
- Passing interface to generic function result in C error. (fixes #18320)
- Error when using options fields (fixes #18333)
- Add support for generic struct params (fixes #24191)
- Cross compiling for windows on Linux Mint, openssh issue (fixes #13978)
- Comparing interface with struct instance gives c error: invalid operand types for binary
  operation, invalid aggregate type for register load (fixes #24018)
- Maps with non-generic interfaces as values don't work (fixes #16576)
- Types should be interchangable if they have the same structure (fixes #26190)
- Segmentation fault when trying to use an array return type for a pool_processor callback (fixes
  #21543)
- Fix cannot use `[]Data` as `[]Cols` even though `Data` implements `Cols` (fixes #23666)
- Fix type inference with generic structs and generic interfaces (fixes #19618)
- Fix cannot convert struct to struct pointer in generics (fixes #21835)
- Do not force the declaration of unused callback params (fixes #24460)
- Fix empty interface array push with fixed array c error (fixes #23011)
- Implement syntax change for fixed arrays (fixes #25183)
- Fix enum taking function as init value when cast to int (fixes #25908)
- Fix mut smartcasts not working correctly (fixes #17440)
- Fix TCP server socket file descriptor corruption when using GC (fixes #18263)
- Fix anonymous generic struct shadow variable (fixes #15535)
- Fix using only C functions from a module making it appear unused (fixes #26232)
- Fix wrong error when smartcasting references to sumtypes (fixes #17236)
- Fix wrong alias management in generic methods (fixes #24012)
- Fix checker error for veb handler param type (fixes #24870)
- Fix nested `if` expression causing compilation error (fixes #26865)
- Fix smart casting on array's element (fixes #14766)
- Fix simple generic structure declaration error (fixes #21989)
- Fix missing compile time error for option selector in or block (fixes #17761)
- Fix wrong alias management in generic methods (fixes #24011)
- Fix compiler bug with bound mut ref callback (fixes #14741)
- Fix invalid utf8 string warning in character literal (fixes #23741)
- Fix silent conversion of u64 to f64 (fixes #21778)
- Fix wrong check error when using `mut` + `interface` in function parameter (fixes #26159)
- Add @[nocopy] attribute to prevent struct value copying (fixes #26721)
- Fix type promotion not working with bitwise operators (fixes #9943)
- Fix error for same function signature passed as argument (fixes #13965)
- Fix private C definition causing compile error if importing `os` earlier than others (fixes
  #15811)
- Fix cannot assign to `*val` with StructTypePointer (fixes #23020)
- Fix vdoc failing to compile on macOS Sequoia (fixes #26698)
- Fix .str() method inconsistent behavior (fixes #25825)
- Fix failed type inference for fold with lambda expression (fixes #25934)
- Prevent mutation of a function result which should be immutable (fixes #13817)
- Fix infix arithmetic on explicit struct pointers (#26810)
- Fix cgen error redefinition of type (fixes #26884)
- Delete the default zero value in v (fixes #23940)
- Fix returning private struct from public function works without noinit (fixes #18427)
- Fix setting variable through generic function to any{} field (fixes #19010)
- Fix generic function with generic sumtype compile error (fixes #25248)
- Fix getting index of an array with ref arg (fixes #17800)
- Fix checker checks wrapped generic type while cgen uses incorrect type (fixes #20664)
- Support passing generic types to orm select (fixes #24041)
- Fix option smartcast after non-option assignment (fixes #23611)
- Fix stacking multiple types producing error in match smartcast (fixes #25418)
- Fix c error when reference field improperly initialized (fixes #25980)
- Fix implements keyword not working with generics (fixes #22629)
- Fix ice when sorting an array of functions (fixes #10739)
- Support $for variant in field.typ.variants for sumtype fields (fixes #26902)
- Fix return 0; throwing unreachable code error (fixes #26916)
- Fix named function type embedding (fixes #26918)
- Fix !-propagating call to always-erroring function still requires placeholder return (fixes
  #26895)
- Fix mutable pointer parameters under certain circumstances (fixes #24408)
- Allow c declarations imported from an external module to be used for casting (fixes #26192)
- Fix assert expression with -(-2) or +2 sub expression (fixes #26815)
- Fix unhandled exception on map with anon fn value (fixes #23522)
- Fix ?&t cannot be compared to nil in comptime indirections branch (fixes #26893)
- Fix passing fixed array [n]t to generic function expecting []t (fixes #26899)
- Fix int values incorrectly promoted to f32 (fixes #7692)
- Fix Compilation crash on OpenBSD since commit ee64e96 (fixes #26930)
- Fix cgen error when using `sdl.Window` as non-ref type for struct field (fixes #23042)
- Fix app timeouts once "before_request" middleware is registered. (fixes #24782)
- Fix Compiler doesn't catch type mismatch with `int` and `time.Duration` (fixes #18873)
- Fix Regression: V can't match generics variant (fixes #26866)
- Fix Modifying an immutable pointer indirectly is allowed (fixes #12899)
- Fix arrays in maps should be inferred based on the first value in the map (fixes #19253)
- Fix Error in return `none` from or block inside `match` (fixes #17422)
- Fix Generic method unable to implement an interface with a different interface passed as argument
  (fixes #20670)
- Fix empty `[noreturn]` function (fixes #18018)
- $if (int(typeof(val).idx) >> 16) & 0xff == 0 {  (fixes #20398)
- [ ';' expected (got "MessageError") ] (fixes #13484)
- Err fix (fixes #26975)
- Generics fix (fixes #27032)
- Validate or-block defaults before outer casts (#27059)
- Overwrite stale unresolved fixed-array sym for struct fields (fix #27078) (#27081)
- Update fixture outputs (#27155)
- Report unwrapped option in infix arithmetic (fix #27082) (#27225)
- Allow `C.S{}` zero-init for C structs with reference fields (fix #27170) (#27228)
- Explain smartcast narrowing in `or {}`/`?` error on unwrapped option (fix #27130) (#27238)
- Warn when a local variable shadows a function declaration (fixes #22685) (#27272)
- Accept `[]Alias` ↔ `Tokens` payload equivalence (fix #27006) (#27278)
- Fix static method used as `map`/`filter` argument (#27328) (#27331)
- Fix cgen 'pointer expected' for loop-local var passed to variadic interface arg (#27327)
- Fix return if fn multi-return (#27347)
- Improve missing C function diagnostics (#27414)
- Reject optional array args for plain arrays (#27425)
- Require common fields for match aggregates (#27428)
- Infer generic fn values from call args (#27426)
- Reject pointer targets in json.decode (#27427)
- Infer generic fn values from call args (#27432)
- Fix spawn-in-if/match-expr, zero-alloc error sentinel, cheaper slice marking, scalable GC (#27544)
- Reject multi-return elements that disagree on option-ness (fix #27562) (#27565)
- Register nested generic str deps (#27442)
- Reject address of bound method values (#27657)
- Reject `&` reference of fixed array alias (fix #27646) (#27661)
- Require mutable array for reverse_in_place (#27743)

#### Parser improvements
- Fix array init with parenthesized optional elem type (fixes #16515)
- Support `.to_fixed_size()` method on array literals (fixes #22849)
- Fix function body `{` error message is not correct (fixes #16133)
- Fix wrong error when declaring attribute after incomplete variable declaration (fixes #23396)
- Fix compiler does not infer field type and raise inappropriate error when initializing struct
  (fixes #14762)
- Fix referring map entries in template files (fixes #12091)
- Fix vweb.html() converts at characters in links of template file to dollar characters (fixes
  #14104)
- Fix thread variable in struct causing inconsistent expecting type declaration error (fixes #25330)
- Fix function argument commas (fixes #20526)
- New syntax for attributes (fixes #25502)
- Fix c functions do not warn for param named interface (fixes #25859)
- Fix incorrect error message for badly constructed struct (fixes #25380)
- Avoid closure auto import for field names (#26808)
- Generic interface methods expect old syntax (fixes #25087)
- V doesn't ignore variables in HTML comment template (fixes #12171)
- Template allows $ instead of @ (fixes #14788)
- Add support for optional parameters in function declarations (fixes #24910)
- Error: ';' expected (got "main__V4") (fixes #26422)
- `foo := bar` ; `foo[2..]` works but `bar[2..]` don't (fixes #14339)
- Failed to compile: Reference to a function prefixed with a type name is expected to be an enum
  (fixes #26414)
- Fix for loop not working in $tmpl templates (fixes #23447)
- Move error/warning messages from parser to checker (fixes #26097)
- Fix initializing fn field with matching fn function with ref params (fixes #16291)
- Fix inconsistent compiler bug with type resolution (fixes #25701)
- Fix $tmpl not locating template file for composed paths (fixes #24752)
- Fix chained methods not parsing correctly when . is separated from name (fixes #23258)
- Fix defer not being executed in compiler code (fixes #14438)
- Fix line indication for channel push syntax error (fixes #23571)
- Fix initializing anonymous struct (fixes #16207)
- Module function name conflict to keyword/type (fixes #23173)
- Import : warning err (fixes #24110)
- All fields within a structure param should be public by default (fixes #24234)
- Allow to omit commas in multiline function signature block (fixes #22021)
- Vfmt "breaks" invalid code with map of `[]u8` with `cap:` instead of giving error (fixes #24055)
- Generic closure that returns multi return with array generic type does not work (fixes #17876)
- Fix inaccurate error message in match expressions (fixes #13669)
- Allow using orm as a value in `if` expressions (fixes #23680)
- Fix vdoc panic with invalid type when generating docs (fixes #26348)
- Allow getting element by index or propagating an error to the caller (fixes #23452)
- Fix errors using conditionals in vweb templates (fixes #19475)
- Fix assert without comma but with message confusion with vfmt (fixes #25005)
- Add `$` compile-time code on root/module level (fixes #20420)
- Fix comptime $else { import log } error when in one line (fixes #26527)
- Fix assignment error with recursive definition in sum types (fixes #14160)
- Fix as cast cannot cast v.ast.unknowntypeinfo to v.ast.array (fixes #23704)
- Add inline syntax to construct []t from a [n]t element type at comptime (fixes #26898)
- Add inline syntax to allocate a fresh pointer of comptime-discovered field type (fixes #26897)
- Fix calling function wrapped in a parexpr (fixes #22652)
- Fix `$tmpl` error message improvement (fixes #16127)
- Fix Failed to compile `mut threads := [4]thread (int64, int){}` with multiple values (fixes
  #26795)
- Fix Receiver methods only work when top declared (fixes #7280)
- Fix support explicit asc keyword in order by clause for select (fixes #26951)
- Fix segfault in orm `where` expression check when left side is an Ident (#26989)
- Fix and test for list of generic bug (#27141)
- Allow short positional struct init in for-in array literal (fix #27146) (#27217)
- Count duplicate sumtype fields once (#27253)
- Fix @@ escape before complex at-expressions in templates (#27701)

#### Compiler internals
- optimize v3 ownership checking (#27708)
- reflection: rework attrs handling (fixes #21537)
- Fix native printing of runes, fixes native_test.v and CI failure (#26881)
- Fix dump native error (fixes #24610)
- Fix unhandled os ifdef name "x32" (fixes #20024)
- util: qualify modules relative to compilation project root (fix #27138) (#27219)
- v/v2: support array update/spread syntax `[...base, e1, e2]` (#22834) (#27261)
- gen: avoid heap allocation for empty `.attrs`/`.attributes`/`.args` in $for (fix #27274) (#27276)
- compiler: walk mut interface dispatch dependencies (#27430)
- compiler: fix generic sumtype aliases and duplicate imports (#27523)
- gc: add boehm thread-local alloc opt-out (#27572)
- compiler: fix invalid UTF-8 and ternary codegen (#27636)
- compiler: fix ownership translation and C backend blockers (#27644)
- vlib,builder,v3: add i18n and fix shared builds (#27721)
- builder: fix dynamic library loading and cc improvements (fixes #16899)
- builder: detect C++ headers included in C compilation (fixes #20634)
- builder: add Cosmopolitan/APE support for cross compiled bins (fixes #20992)
- builder: fix can't use eval in shared library compiled with tcc (fixes #24586)
- builder: fix compilation fails with bad architecture warning (fixes #14330)
- v.util: simplify the use of local modules and submodules (fixes #26025)
- v.util: fix module register being called twice with v.mod (fixes #26001)
- v.util: fix lookup fails for nested modules (fixes #14715)
- pref: allow path without filename for -o/-output flag (fixes #21766)
- builder: using structures defined in C header file leads to compilation error (fixes #19050)
- builder: "v run src" and "v run ./scr" behaves differently (fixes #24205)
- v.util: compilation error if theres "-" in path to executed file (fixes #17764)
- v.util: compiling with tcc breaks v doc (fixes #13420)
- builder: unused import (fixes #21606)
- markused: C compilation error when indexing a string, in a method, on a generic struct (fixes
  #26421)
- pref: fail : `v -o v2 -usecache cmd/v -gc boehm_full` (fixes #24980)
- builder: addr2line: 'v': No such file, instead of meaningful output, when build fails due to
  internal bug (fixes #20768)
- checker,pref: implement hover method for vls (#26821)
- builder: fix compiler bug error (fixes #25499)
- builder: fix compiler not found but still working (fixes #25949)
- markused: fix extra code in generated c code (fixes #26019)
- builder: fix libatomic detection to make v doc work on CentOS 8 (fixes #11949)
- builder: fix hot reload on mac thinking single implementation is duplicated (fixes #12235)
- builder: fix module resolution depending on working directory (fixes #22038)
- builder: fix linking failure with -cc gcc -parallel-cc (fixes #23209)
- builder: fix sibling module imports (fixes #21498)
- pref: fix undefined reference to tcc_backtrace when linking (fixes #23198)
- transformer: fix different test results with and without -prod (fixes #26568)
- pref: fix segfault when using gc on musl-based system (fixes #14737)
- builder: fix cannot use submodules defined inside src folder (fixes #15374)
- scanner: v parser should provide more accurate error msg (fixes #25309)
- builder: Default msvc produces slower and less optimized output than when explicitly flagging with
  -cc msvc (fixes #17729)
- builder: Add a .ico or .png to the .exe file in vlang? (fixes #19211)
- builder: v allows pass to -cc any compiler name and ignores if it is not found (fixes #17126)
- builder: fix wrong import check error for module (fixes #25999)
- builder: fix bad module definition in `.vmodules` (fixes #12292)
- builder: fix compiler bug when using imgui (fixes #12362)
- pref: fix setstacksize test failure across bit widths (fixes #24394)
- builder: fix unable to run v files with obscure filenames (fixes #19013)
- scanner: fix '$str' resulting in string interpolation/compilation error (fixes #26382)
- builder: fix crun not rebuilding c source (fixes #26876)
- scanner: fix wrong error message when identifier name starts with a number (fixes #14560)
- builder: fix module builder error (fixes #20147)
- pref: fix v -prof not working (fixes #24163)
- builder: add setting to specify sub directories as part of the same module (fixes #19902)
- builder: add a "base url" to v.mod to resolve module names (fixes #24223)
- builder: fix sdl2 creating window failure (fixes #13138)
- builder: fix default compiler cc not detected during compilation (fixes #22240)
- builder: fix building v on Debian 32-bit systems (fixes #15447)
- builder: fix error building graphic app webview due to cflags (fixes #12445)
- builder: fix c error that should never happen during tcc retry (fixes #15191)
- builder: add statically compiled tiny_gcc support (fixes #21576)
- builder: fix c error semicolon expected (fixes #25384)
- builder: fix import vsl.la failing (fixes #17389)
- markused: fix deducing generic type k from internal generic chain (fixes #22494)
- builder: fix difference in process arguments (fixes #25031)
- markused: fix segmentation fault during generic fn instantiation pruning (fixes #26928)
- builder: fix msvc builder error preventing v from running (fixes #19851)
- builder: fix cross compilation with shared argument fails (fixes #17608)
- builder: fix when using `v run <file>` in a path containing spaces i get "%1 is not a valid Win32
  application" (fixes #16501)
- builder: fix Error when using duarteroso.glfw (fixes #23648)
- pref: fix Add bsd environment specific file support (fixes #26755)
- builder: fix Confusion between v modules and subdirectories (fixes #17232)
- v.util: fix unknown function: cli004.sub.greetings (fixes #26828)
- pref: fix Bananas compile time with termux (fixes #22671)
- builder: fix V compiler has become significantly slower (fixes #26961)
- builder: fix Aliasing of a C Struct not working unless by adding a typedef attribute (fixes
  #17101)
- pref: fix build failed with msvc 2022 (fixes #14784)
- pref: fix invalid option -- '-bt25' (fixes #18199)
- markused: fix generics (fixes #26979)
- pref: Add arm64 and x64 to backend message (#27023)
- builder: fix TCC compiler integration for parallel compilation (#27033)
- builder: add Macports legacy software options (#26691)
- builder: default to hidden symbol visibility for -shared (fix #27167) (#27216)
- pref: re-enable boehm GC by default for musl (fix #27090) (#27220)
- markused: keep generic `next` for `for in` over instantiated iterators (fix #27147) (#27221)
- builder: skip foreign v.mod project dirs when resolving imports (fix #27151) (#27231)
- scanner: fix out-of-bounds read for \x, \u, \U escapes truncated at EOF (#27212)
- builder: submit C compiler error reports (#27279)
- builder: use bugs.vlang.io for C error reports (#27298)
- builder: skip C error reports in GitHub CI (#27308)
- builder: skip bug reports for missing C libraries (#27317)
- builder: send the V source line that caused a C error in bug reports (#27332)
- builder: fix resolving symlinked modules nested in a .vmodules namespace (#27391) (#27502)
- markused: fix generic fn instantiation dedup key collision for identical module names (#27399)
- markused: mark mut-receiver interface implementors (fix skip-unused dropping anon fn) (#27380)
- builder: cover libbacktrace with tcc (#27588)
- markused: fix undeclared C identifier for alias array type (#27660)
- builder: fix bundled TCC TLS fallback and stdatomic collision (#27740)

#### Standard library
- Un-private `datatypes.Set.elements` (#26710)
- x: fix It is recommended that vlang provide a data analysis tool library similar to Python
  Pandas (fixes #19355)
- Add an AES-GCM support into the `aes` module (#27484)
- archive: add tar library (fixes #1180)
- compress: fix compilation fails because of multiple includes of same .h (fixes #18378)
- maps: compilation error when using `.to_array()` with a map whose value type is an interface
  (fixes #26567)
- term.ui: fix mouse text marking for copy/paste (fixes #16191)
- yaml: [RFE] Add a YAML Module (fixes #708)
- x.markdown: add pure V markdown module (#26925)
- mcp: implement mcp server-side protocol (fixes #26917)
- encoding: fix xml module unhandled exception crashing the program (fixes #26164)
- snappy: add snappy compression (#26914)
- yaml: split module, raise conformance and performance (#27021)
- dtm2: introduce parsed runtime template manager (#27011)
- strings: fix edge case for 1 byte strings for jaro similarity (#27042)
- compress: add pure V bzip2 module (#27107)
- Context improvements (#27110)
- x.markdown: UTF-8 handling and plaintext render (#27115)
- compress: add newest compression types to README (#27126)
- compress: add pure V lz, supporting multiple variations (#27137)
- compress: make vlib/compress/lz/interop/lz77_ref.py pass on older Python versions too (Python
  3.8.10) (#27143)
- lz: add lzma2 variation (#27145)
- hash.crc32: add crc32c, crc32k, and crc32q variants (#27149)
- compress.deflate: changed to pure V RFC-compliant code (#27156)
- mcp: align with the 2025-11-25 spec (#27133)
- term.ui: use CSI ?2026 h/l for synchronized updates (fix #27136) (#27218)
- compress.zlib: changed to pure V RFC-compliant code (#27263)
- compress.gzip: use deflate for RFC compliance (#27320)
- hash.huffman: add shared canonical Huffman builder; migrate HPACK to it (#27392)
- compress.deflate: build Huffman trees via the shared hash.huffman builder (#27394)
- executor: add owner-thread executor module (#27540)
- strings: add Builder.write_u_decimal and write_decimal JS-backend parity (#27522)
- compress: fix deflate leaks and add brotli (#27613)
- image: add Go-inspired core image module (#27647)
- io: fix buffered writer flush and write loop (fixes #21975)
- gg: support translucent background colors with alpha blending (fixes #15755)
- io: fix stream_reader read function does not work (fixes #21768)
- strconv: fix common_parse_int not giving result when needed (fixes #17031)
- json: fix decode transforms empty objects to empty strings (fixes #19791)
- os: fix V should stop assuming characteristics of a system (fixes #17502)
- json2: fix json2.decode silently drops decoding all map values other than string (fixes #18734)
- strconv: fix compile error value `100000000000` overflows `u32` (fixes #20877)
- time: fix unexpected freestanding error (fixes #15777)
- builtin: fix execinfo.h is not available on musl (fixes #2397)
- json2: fix decoder2 can't decode an array of sumtypes (fixes #25262)
- builtin: fix closure support for s390x/riscv64/ppc/ppc64/mips/riscv32/sparc64 (fixes #18737)
- json2: fix alias type of json2.Any can't decode json used as generic (fixes #24127)
- regex: fix module ignores ^ and $ (fixes #22119)
- time: fix parse_format breaks under -autofree (fixes #21369)
- builtin: fix error when matching literal '*' using match_glob (fixes #22867)
- builtin: fix undefined symbol and clang failure for musl (fixes #24866)
- sync: fix inconsistent doc for chan try_pop (fixes #18231)
- pref: fix no file paths for flag.new_flag_parser(os.args).string() possible (fixes #19996)
- builtin: fix VUI components not removable from stack like other widgets (fixes #25066)
- thirdparty,sokol: handle xdg_wm_base ping/pong events (#26717)
- x.crypto.mldsa: add ML-DSA signature algorithm (#26711)
- sokol: add explicit casts for g++ compatability (#26744)
- crypto.blake2b: use fixed arrays for block manipulations (#26751)
- crypto.blake2s: use fixed arrays for block manipulations (#26750)
- crypto.blake3: use fixed arrays for block manipulation (#26754)
- crypto.rand: do not go beyond the buffer boundaries (#26764)
- crypto.cipher: copy to next only after encryption in OFB mode (#26765)
- builtin: set @markused for vgc_memdup_typed() (#26783)
- tmpl: stop ignoring tmpl test fixtures (#26800)
- json2: fix iterative json parser (fixes #8986)
- pref: fix cannot register struct os.file with -b wasm (fixes #17786)
- json: fix encoding an array of references (fixes #25266)
- regex: fix matching failure (fixes #16880)
- math.fractions: use bignum (bigint) in fractions (fixes #19089)
- builtin: fix string.is_upper() issue (fixes #25560)
- toml: fix nested tables array parsing issue (fixes #26747)
- strconv: fix string interpolation with large float format (fixes #23359)
- builtin: fix string interpolation by format function (fixes #24338)
- sokol.sgl: fix limit in the pixels amount that can be drawn (fixes #14163)
- gg: fix gui program cpu consumption is too high (fixes #14691)
- thirdparty: update libbacktrace from libbacktrace project (fixes #22268)
- math: add the decimal library (fixes #25010)
- sync.pool: fix v hangs with parallel http.fetch commands (fixes #10148)
- time: fix new_time() allows completely invalid time struct (fixes #17395)
- docs: fix os.walk() cannot update mut array passed to closure (fixes #23166)
- json2: fix decoding embedded structs with references (fixes #24950)
- thirdparty.mbedtls: upgrade to v3.6.6 (#26803)
- json: unable to decode struct with Sumtype. "unknown sum type value" (fixes #15081)
- math: decimal data type (fixes #21754)
- builtin: array.get (fixes #22837)
- strconv.atoi64: parsing "1.7596215426069998e+12": invalid radix 10 character (fixes #26420)
- builtin: is wyhash broken (fixes #26651)
- os: `process.stdout_read()` blocks execution (fixes #16598)
- builtin: alias reference test fails (fixes #25101)
- json: output of json encode/decode of structs containing f64 arrays is not equivalent to the input
  (fixes #22860)
- gg: Copy gg.Event results in runtime memory access error (fixes #24157)
- io: `BufferedReader.read` returns `io.NotExpected: invalid copy of buffer` (fixes #24291)
- json: encodes differently unicode strings yet decoded well (fixes #25103)
- builtin: fil-C complains about the test map_generic_call_test.v (fixes #25757)
- thirdparty: ./thirdparty/stdatomic/nix/atomic.h:12:23: fatal error: stdatomic.h: No such file or
  directory  #include <stdatomic.h> compilation terminated. GNUmakefile:93: recipe for target 'all'
  failed (fixes #12911)
- json2: features required for complete generic json implementation (fixes #25218)
- builtin: optimized path for concatenting integers into strings (fixes #26703)
- builtin: VUI Menu Can Not Be Removed From The Stack or Switched Like Other Widgets (fixes #24135)
- os: just installed Vlang on system and when running program it's shows failed createprocess:%1 is
  not valid win32 application (fixes #14579)
- os: year-2038 problem (fixes #26664)
- crypto: add ML-DSA algorithm (fixes #26683)
- builtin: fix strings builder bug with -cg (fixes #13613)
- stbi: fix bad function parameter name (fixes #21044)
- strconv: fix v_sprintf variadic voidptr rvalue (fixes #23767)
- os: fix process module reading stdout/stderr correctly (fixes #20123)
- json2: fix decode with skipped fixed array field in union (fixes #25607)
- gg: implement context.resize() (fixes #24013)
- gg: add option to remove window decoration/frame/border (fixes #25696)
- json: fix decode() segfault on recursive struct with ?&t (fixes #26385)
- time: fix elapsed time occasionally printing 0ns (fixes #18132)
- json2: fix raw_decode failing to parse valid json content with escapes (fixes #23884)
- json: fix inconsistent serialization/deserialization for u64 (fixes #25605)
- time: fix format deprecations (fixes #26302)
- json: fix json and json2 sumtype decode issues (fixes #16477)
- json2: fix c error when using both json2.decode[json2.Any] and json2.encode (fixes #24128)
- builtin: fix map memory management (fixes #24835)
- gg: improve error message for missing assets (fixes #14501)
- encoding.binary: add stream reader/writer (fixes #19037)
- regex: add case-insensitive matching support (fixes #24664)
- sync: fix reading from a closed channel (fixes #24679)
- os: fix error reading input from shell pipe (fixes #24701)
- json2: fix decoder cannot convert float to u64 (fixes #25426)
- os.filelock: fix unreliable locking for existing files (fixes #12059)
- gg: fix draw_rect_empty drawing ugly rectangle (fixes #14491)
- json: fix no error message given when [raw] fails (fixes #19801)
- builtin: fix stdout to be line buffered (fixes #21001)
- builtin: add support for splitting strings into unicode grapheme clusters (fixes #22117)
- builtin: fix free() not releasing memory on maps, arrays, strings (fixes #17416)
- io.fs: add standard library (fixes #24689)
- gg: fix preferred swap interval ignored on some platforms (fixes #20681)
- json2: fix decoding embedded structs (fixes #23354)
- time: Performance Issues with time.now？ (fixes #19554)
- builder: sokol: shader v compiler error (fixes #21426)
- gg: gg.update_pixel_data() empty buffer still draws (fixes #10989)
- builtin: a.delete(a.len - 1) runs very inefficiently. Causes segmentation fault on armv7 (router)
  (fixes #11150)
- toml: cannot decode array of tables (fixes #22633)
- json2: x.json2 can't encode struct with shared data (fixes #25610)
- crypto: Tests fail for vlib/x/crypto/mldsa/usage_test.v (fixes #26827)
- sync: OS's behave differently in runtime concurrency locks (fixes #19376)
- crypto: argon2 (fixes #24389)
- gg: Image loading with stbi+gfx not working properly (Throwing unhandled exception) (fixes #16670)
- json: Possible bad transcription of struct to JSON - indentation of member of type structure
  without given name (fixes #20600)
- os: std_output / std_error is not always captured as expected (fixes #21410)
- Missing sokol.html page on modules.vlang.io (fixes #25403)
- gg: background image doesn't work (fixes #17815)
- flag: Params in Flag module return Option type (fixes #19235)
- flag: repeated int option in a single argument does not work (fixes #25362)
- cli: add command alias support (fixes #19136)
- io: fix BufferedReader.read_line undocumented behavior on new line characters (fixes #18751)
- builder: fix MSVC failing to compile thirdparty libraries with -m32 after -m64 (fixes #9151)
- sync: fix waitgroup behaving differently from Go (fixes #6870)
- os: fix using spawn with os.execute inside a thread causing runtime error (fixes #25721)
- json: document @[omitempty] and @[raw] attributes (fixes #20121)
- io: fix using io.read_all on a SSLConn giving a strange error (fixes #16557)
- flag: include default values of options in program usage printout (fixes #22977)
- sync: fix read from closed channel behavior as in Go (fixes #26796)
- builtin: optimize array modifiers to follow slice rules and avoid unnecessary memcpy (fixes
  #11223)
- os: fix problems executing programs (fixes #14486)
- sync: fix LIFO channel select order in sequential functions (fixes #18553)
- sokol: fix numpad arrow keys not returning correct values (fixes #15775)
- toml: fix cannot decode tables into maps (fixes #22634)
- sokol: fix issue with sokol and stbi opening images (fixes #22064)
- os: fix os.read_lines panic from int cast overflow (fixes #15908)
- gg: add texture filtering controls for pixel-perfect rendering (fixes #24934)
- os: allow using `os` constants without importing `os` in vsh scripts (fixes #17280)
- crypto.aes: fix vulnerability to cache-timing attacks (fixes #23791)
- x.json2: fix @[omitempty] not skipping empty arrays, nil pointers and empty maps (fixes #26908)
- x.json2: fix @[raw] decode stripping inter-token whitespace (fixes #26910)
- x.json2: speed up decode[t] on small nested structs (fixes #26911)
- term: add termui keyboard and mouse keyup event detection (fixes #20440)
- builtin: fix two dimensional array with f64 elements cannot store large values (fixes #17736)
- sokol: add vplayground feature to print out graphics (fixes #19857)
- os: fix builder error unc path does not exist (fixes #24180)
- sokol: fix gg.draw_text text corruption with font size and long string on mac (fixes #20457)
- sokol: fix fontstash freetype compiler bug (fixes #17376)
- os: provide default font location in addition to os default (fixes #25068)
- sokol: fix gg .char event inconsistency (fixes #26024)
- x.json2: fix encoder omitting _type discriminator field for sumtype values (fixes #26904)
- x.json2: fix @[json_as_number] enum attribute silently ignored on encode (fixes #26906)
- x.json2: fix f64 encode-decode round-trip not bit-exact (fixes #26909)
- os: fix notify polling on default backend (fixes #26225)
- builtin: fix runtime.nr_jobs assert without VJOBS env variable (fixes #26798)
- os: fix win_spawn_process with paths containing spaces (fixes #18812)
- sokol: fix gg unable to prevent resize (fixes #20099)
- x.json2: fix @[json_null] field attribute ignored on encode (fixes #26905)
- time: fix `time.Time{}` value is wrong? (fixes #25346)
- json: fix json.decode does not parse time into Struct (fixes #15610)
- x.json2: fix x.json2: encoder emits embedded-struct fields out of declaration order, breaking
  byte-for-byte round-trip (fixes #26907)
- builtin: fix [ARM64] - failed to build (fixes #26267)
- io: fix BufferedReader.read_line description is misleading (fixes #24667)
- x.json2: fix Module x.json2 fails to compile decoding to a type with references. (fixes #25614)
- thirdparty: fix Cross-compiling from amd64 to arm64 double definition C error (fixes #26534)
- time: fix time.Time is_zero method (fixes #24765)
- sokol: fix C error when running `gg` under Wayland (fixes #18030)
- x.json2: fix Batch test failed file collection (fixes #26949)
- Enable ALL_INTERIOR_POINTERS for bundled libgc; drop toml.ast_to_any GC wrap (#27007)
- os: remove warning for unused variable in JS implementation (#27028)
- builtin: remove useless test for array (#27027)
- rand: fix warnings for unused variables in JS implementation (#27026)
- os: fix unused variable in sleeping JS implementation (#27035)
- x.async: add structured concurrency helpers (#27029)
- Remove unused variables (#27047)
- thirdparty.mbedtls: apply upstream fix for a TLS 1.2 client regression (#27091)
- crypto.sha3: fix aliasing in write() (#27101)
- encoding.cbor: add CBOR (RFC 8949) module (#27018)
- strconv: fix atou64 silently wrapping on overflow (#27102) (#27105)
- term: remove extra spaces sent to methods in ok_message(), fail_message(), and warn_message()
  (#27128)
- cli: drop trailing periods and use 'Print' in default help/version/man descriptions (#27123)
- Revert "rand: use the OS CSPRNG for `uuid_v4`, `uuid_v7`, `UUIDSession` and `ulid` (#27152)"
- stdatomic: Remove unused aarch64_cas functions (#27160)
- hash: add pure V crc64 (#27164)
- hash: pure V adler32, RFC-1950 compliant (#27176)
- gg: mipmap generation when using sokol (#27206)
- gg: draw lines as lines instead of line strips (#27194)
- datatypes: BSTree to_left and to_right fix (#27198)
- thirdparty/libgc: gc.h uses GC_word instead of u64; valid standalone C (#27179) (#27201)
- json: fix builtin___option_ok cast for option decoder (fixes #27103) (#27234)
- x.json2: fix decode/encode regressions (fix #26967) (#27252)
- bitfield: optimizations, corrections to code and docs (#27289)
- crypto: add hkdf (#27315)
- builtin: guard array push len panics (#27335)
- regex.pcre: small fixes (#27341)
- builtin: add opt-in heap allocation hooks (-d track_heap) (#27357)
- builtin: fix track_heap cross C generation (#27367)
- encoding.hex: cleaner code, options for encode (#27378)
- builtin: preserve array capacity when deleting elements (#27419)
- flag: fix help text generation for xdocs containing colons (#27454)
- builtin: speed up single element array push (`a << x`), fixes #27468 (#27470)
- builtin: add closure lifetime reclamation (#27483)
- builtin: skip heap allocation for zero-capacity arrays (#27487) (#27500)
- async: add bounded pool, periodic, and group helpers (#27524)
- sync: fix ordering in Once and ManyTimes -- store count after f() completes (#27490)
- encoding.cbor: build option payloads via comptime `$zero(field.typ.payload_type)` (#27536)
- x.json2: decode option fields via comptime `$zero`/`$new` type accessors (#27535)
- crypto: document bcrypt, scrypt and pbkdf2 in the README (#27521)
- strconv: add buffer decimal writers (#27573)
- builtin: fix compiling with tcc showing v_stable_sort for all frames (#27417)
- gg: fix X11 C aliases for gg import (#27586)
- gg: add draw_rounded_rect_border function (#27605)
- time: add unix_now(), the cheapest wall-clock read (seconds, UTC) (#27641)
- time: allocation-free HTTP-date writers: write_http_header + incremental update_http_header
  (#27639)
- toml: handle comments in nested array tables (#27693)
- bitfield: add way to convert back into byte array (#27670)
- x.multiwindow/gg: add opt-in native multi-window support (#27690)
- x.multiwindow/gg: complete native event coverage part2 (#27711)

#### Web
- vweb: fix maps in applications not working properly (fixes #18985)
- vweb: fix print_backtrace_skipping_top_frames_tcc backtrace (fixes #15094)
- vweb: fix builder error with orm module (fixes #15571)
- vweb: path is mixed case, return 404 (fixes #15075)
- fix(fasthttp): rearm keep-alive poll events (#27585)
- veb: fix picoev chunked request body handling (fixes #25451)
- net.mbedtls: fix TLS 1.3 session ticket handling in ssl read (fixes #25760)
- net: fix address autofree and addr len handling (fixes #20635)
- veb: fix memory leak (fixes #22141)
- veb: add creation and serving of compressed files handling (fixes #26139)
- net.http: fix http.get panics with ssl read timeout (fixes #23719)
- net.http: add option to bypass https certificate check (fixes #20958)
- net.http: fix got symbols instead response body (fixes #14746)
- veb: fix @import gives `invalid character` but should `undefined ident` (fixes #23623)
- veb: add middleware per route path and http method combination (fixes #24368)
- net.html: unmatched closing tag breaks dom parsing (fixes #26619)
- vcreate: migrate vweb model to veb (#26745)
- veb: support graceful shutdown for veb server (fixes #25655)
- net: fix http.server and net.conn concurrency issues (fixes #18396)
- veb: filter mime types for enable_static_* (fixes #26038)
- net.mbedtls: fix ssl compile error with tcc on arm macs (fixes #19118)
- net.http: fix server different behavior between prod and non-prod (fixes #20899)
- veb: add ssl support (fixes #23663)
- net: concurrent processing of large response bodies results in `substr(start, length) out of
  bounds` (fixes #18094)
- wasm: backend indexing issue (fixes #21997)
- veb: context.set_header not working as expected for .content-type (fixes #24016)
- builder: fix mbedtls build error when using nix (fixes #20518)
- net.websocket: add proxy support to websocket client (fixes #21273)
- veb: fix memory leak (fixes #25518)
- veb: fix before_request not triggered after adding middleware (fixes #20757)
- veb: fix statichandler and ctx.file() not functioning properly (fixes #23596)
- net.http: fix http.get only returning after timeout (fixes #20283)
- net.smtp: add configurable timeout when sending mails (fixes #23287)
- veb: fix middleware access to app struct and resources (fixes #24372)
- net.smtp: separate config from client struct (fixes #19928)
- net.urllib: fix parsing of consecutive slashes in URLs (fixes #22958)
- net.mbedtls: fix websocket bug (fixes #26662)
- Fix v new --web creating vweb projects instead of veb (fixes #24270)
- net.smtp: fix attachments not fully conforming for all mail clients (fixes #23488)
- all: should rename picohttpparser to pico_http_parser in vlib? (fixes #16151)
- veb: Compile error `unknown type veb.Server` (fixes #26811)
- veb: fix response being sent twice over one connection (fixes #23715)
- net.ssl: fix mbedtls http.get_text returning nothing (fixes #23717)
- net: fix `UdpConn.set_read_timeout` not working for `UdpConn.read()` (fixes #26799)
- wasm: fix wasm backend browser issue (fixes #26833)
- veb: fix CSRF module (fixes #26871)
- net: fix socket bug (fixes #15026)
- net.ssl: fix cannot get whole response body on concurrent requests with -prod (fixes #20962)
- net.http: fix random error in download_file_with_progress (fixes #24917)
- veb: fix nested structure c compilation error (fixes #25415)
- veb: fix statichandler not working with veb.controller (fixes #24195)
- net.smtp: add support for sending both HTML and text emails (multipart/alternative) (fixes #23288)
- net.http: fix long-running HTTP polling program encountering socket error (fixes #24302)
- doc: update "building a simple web blog with veb" tutorial for fetching data with ORM (fixes
  #24708)
- net: fix veb test for listening on both IPv4 and IPv6 by default (fixes #26016)
- net.ssl: fix C error on Mac M1 when compiling pure V code (fixes #21820)
- veb: fix instantiating a SSE with vweb (fixes #17407)
- veb: fix timeout when receiving multipart/formdata request from a browser (fixes #24975)
- veb: add parallel event loop (fixes #22134)
- veb: fix long process started from app hogging CPU (fixes #26742)
- net.http: fix download_file_with_progress in net.http module (fixes #25002)
- net: fix net.html parser ignoring inner tags in tag.content (fixes #14138)
- net: add udp multicast support (fixes #25450)
- net.http: fix post requests not working (fixes #24226)
- net.http: fix when i run v download or v searh or v install it always fails (fixes #24553)
- net.http: fix `net.http.Request.proxy` is public but cannot be interpolated because `HttpProxy` is
  private and has no explicit `str()` (fixes #26938)
- veb: fix vweb handlers must be written in order to avoid being overwritten by "'/:path..."
  handlers (fixes #13277)
- compress: fix veb: unable to compile with clang (fixes #26936)
- veb: fix veb: segfault when serving static files (fixes #26939)
- wasm: fix wasm backend as a shared library (fixes #17621)
- net.websocket: treat zero-byte frame-header reads as peer close (#26956)
- net.websocket: add server on_attached hook after handshake attach (#26955)
- fasthttp: generalize kqueue implementation to the bsd os family (#26984)
- fasthttp: add BSD support in README (#26987)
- net.http: fix HEAD/1xx/204/304 responses hanging or erroring on Content-Length (#27000)
- Add an S3-compatible client and a scheme-handler dispatch in http.fetch (#27008)
- net: stop using vlib-specific symbols in C. defenitions in `net` module (#27052)
- veb: support reusable takeover connections (#27050)
- net.smtp: strip display name from MAIL FROM / RCPT TO envelope addresses (#27072)
- net.http: support Schannel validation modes (#27092)
- net: pure-V RFC 5952 IPv6 canonicalization, fixes Ip6.str() emitting deprecated ::a.b.c.d on libc
  (fix #27095) (#27096)
- net.http.file: fix unused parameter notice, when using `v -http` (#27185)
- net.http: make Header.get/get_custom return Option instead of Result (fix #27177) (#27214)
- fasthttp,veb: fix sendfile() failing on large static files (fix #27080) (#27223)
- net.ssl: add ALPN protocol support to mbedtls and openssl backends (#27343)
- net.http: add HPACK header compression (RFC 7541) for HTTP/2 (#27353)
- net.http: add HTTP/2 frame codec (RFC 7540) (#27356)
- net.http: add synchronous HTTP/2 client connection (H2Conn) (#27361)
- net.http: negotiate HTTP/2 in fetch via ALPN (opt-in) (#27362)
- net.http: add TLS termination to Server (HTTPS support) (#27373)
- net.http: stream response callbacks and stop limits over HTTP/2 (#27369)
- net.http: add server-side HTTP/2 (ALPN + h2 frame demux) (#27382)
- net.http: enable HTTP/2 by default for https requests (#27384)
- net.http: fix server_tls h2-negotiation test for default-on HTTP/2 (#27393)
- net.http: fix TLS server listener shutdown (#27429)
- net: fix creating UNIX stream sockets through net.new_tcp_socket/1 (#27449)
- wasm: add browser stderr builtins (#27452)
- net.http: add connection-pooling Transport with HTTP/1.1 keep-alive (#27412)
- net: record bytes written before a write error (last_write_sent) (#27460)
- net.http: track h2 server connections for idle shutdown once, not per frame (#27435)
- net.http: fix TLS server read/handshake timeouts and idle-shutdown fd race (#27434)
- net.http: fix four h2 server correctness gaps found in #27435 review (#27469)
- wasm: resolve fixed-array `.len` instead of aborting with "could not find field len" (#27518)
- wasm: make integer/string builtins available to the `-os browser` target (#27517)
- net.http: fix TLS server close_idle fd-reuse race and remove dead set_read_timeout (#27542)
- net.http: run TLS server handshakes on worker threads (#27433 item 3) (#27552)
- wasm: add table & element sections, call_indirect, and function values (#27532)
- v.gen.wasm: floor-safe wasm-opt/wasm-validate feature allowlist + memory-contract test (#27526)
- wasm: emit a clean error for scalar `?T`/`!T` returns instead of an internal ICE (#27516)
- ci: add h2spec RFC 9113/7541 conformance gate for net.http HTTP/2 (#27563)
- net.openssl: fix double-free on shutdown() (#27482)
- veb: fall back to peer IP from client fd (#27568)
- net.http: add multiplexed HTTP/2 client connection (H2MuxConn) (#27413)
- net.http,net.mbedtls: harden TLS parallel-handshake + idempotent-shutdown test guards (#27559)
- net.http: validate HTTP/2 server request headers (RFC 9113 §8.1.2) (#27569)
- net.http: HTTP/2 server stream state machine (RFC 9113 §5.1/§6.1/§6.4) (#27589)
- net.http: h2 server — close the final 7 h2spec conformance gaps (146/146) (#27627)
- veb: preserve middleware response context (#27698)
- net.http: pool multiplexed HTTP/2 client connections in Transport (pooling Phase 3) (#27643)
- net: avoid BSD fasthttp loopback deadlock (#27723)

#### ORM
- Skip sanitize check of orm_transaction_test.v (#26718)
- Add multi-tenant filtering support (fixes #26517)
- Fix C compilation error (fixes #26224)
- Fix DB changes table name to lowercase (fixes #24036)
- Fix sqlite with pragma foreign_keys=on error (fixes #11181)
- Support more advanced postgres types (fixes #18843)
- Fix errors and panics when using anonymous structs (fixes #23299)
- Fix where field == nil not working (fixes #15304)
- Fix using a generic struct leads to cgen error (fixes #18788)
- Ignores columns with type time.Duration (fixes #23033)
- Postgresql backend: invalid syntax for inserting default values (fixes #18319)
- Selecting struct with ORM does not get deeply nested `struct_field []arr @[fkey: 'some_id']`
  (fixes #23340)
- Fix tcc undefined symbol error with orm enums (fixes #19818)
- Fix cannot directly convert []string to union type (fixes #25851)
- Fix cgen error with v.ast.IfExpr not supported (fixes #25877)
- Add h2database support (fixes #22797)
- Add rails style updates for struct (fixes #22531)
- Fix c compilation error (fixes #25882)
- Table structures support joint primary keys (fixes #25579)
- Fix inserting many-to-many relation (fixes #24832)
- Add function-based query support (fixes #24931)
- Fix cgen issue when updating embedded structs (fixes #23023)
- Add dynamic select/update syntax support (fixes #26222)
- Add upsert SQL method (fixes #23957)
- Fix -prod transformations causes ORM to emit invalid queries (fixes #25983)
- Fixdynamic query-data guard folding (#27114)
- Add bulk insert/update support with CASE WHEN batch updates, MySQL time conversion, and
  checker/codegen validation (#27132)
- Support OR in dynamic where blocks (#27336)
- Add DataScope support for per-instance request-level filtering (#27324)
- Deprecate global tenant filter APIs, deadline 2027-06-08 (#27389)
- Add execute method to Connection interface for raw SQL queries (#27416)
- Fix O(n²) late-used-fn-bodies pass (7-10x faster transform) (#27663)

#### Database drivers
- db.mssql: fix builder error when db.mssql is imported (fixes #19141)
- db.mssql: avoid .sort() in get_conn_str to unbreak tcc CI (#27255)
- db.mysql: fix does not allow retrieving of statement results (fixes #17957)
- db.sqlite: add tables, columns, schema, db_size methods (#26791)
- db: support and cooperate with pool to implement a connection pool (fixes #26500)
- db.mysql: fix mysql.h not found on RHEL 9 (fixes #14952)
- db.sqlite: fix -prod with gcc causing program issues (fixes #24800)
- db.mysql: fix real_query to return proper mysql error (fixes #18059)
- db: db.pg and db.mysql consistency (fixes #24035)
- db.mysql: fix malformed error messages from real_query failing to encode to json (fixes #19842)
- db.sqlite: fix orm dynamic select with multiple conditions and in operator (fixes #26913)
- db.sqlite: fix no such file or directory error (fixes #26887)
- db.mysql: fix Seg fault on Mysql package if app.db.connect() is not at the right place (fixes
  #14287)
- db: fix V support to Microsoft SQL Server or to ODBC connection (fixes #4531)
- db.sqlite: fix [ORM] vfs_lowlevel.c.v:22: unexpected dot . where type is expected (fixes #26889)
- db.mysql: add Config.ssl_mode to control MYSQL_OPT_SSL_MODE (fix #27139) (#27215)
- db.pg: thread-safe pool-backed DB, Tx, and Conn (Go-style API) (#27265)
- db.mysql: support multi-statement queries (fixes #18061, #18063) (#27271)
- db.pg: decode TIMESTAMPTZ / fractional-second timestamps into time.Time (fix #27556) (#27561)
- db: add common driver and pg SSL config (#27628)

#### C backend
- C compilation error when using generics with multiple instantiat… (#26786)
- Preserve interface arrays as single varargs (#26771)
- Add coutput regression test for empty .attrs inline init (#27274)
- Fix sumtype assignment copy semantics (fixes #25839)
- Fix enum explicit size for tcc and gcc (fixes #25041)
- Fix autofree does not call free on unassigned returned struct value (fixes #13821)
- Fix modifying a struct pointer by passing it as mut to a function (fixes #17788)
- Fix incorrect f64 -> u64 conversions (fixes #20944)
- Fix C error while compiling using -autofree with the V UI library (fixes #18952)
- Fix C error when passing expression directly as argument instead of variable (fixes #19152)
- Fix -autofree C compiler error (fixes #23527)
- Import submodule of third-party module (fixes #14548)
- Fix error when trying to convey a variadic argument (fixes #22049)
- Fix V test coverage running against lilly lib results in C generation error (fixes #24842)
- Fix `could not find method` for compiling a veb program with an app alias (fixes #25253)
- Fix conflicting types for 'gc_enable' (fixes #24095)
- Fix autofree compile error '{' expected (fixes #25366)
- Fix removing code while executing in hot code mode may cause Segmentation fault (fixes #6669)
- Fix invalid C code generated (fixes #17200)
- Add sparc64 arch (#26730)
- Don't clone array fn args in struct field init, add test (#26709)
- Fix generic closure type parameter substitution (fixes #26629) (#26671)
- Fix C error array of incomplete type for fixed-size optional array (#26780)
- Avoid builtin print handling for user print fns (#26781)
- Allow embedded interface upcasts (#26772)
- Stop treating every .m as an Objective-C import (#26794)
- Fix short-circuit evaluation in asserts with || and && (#26777) (#26784)
- Fix veb.context vs x.json2.any (fixes #23777)
- Fix string | charptr sum type with unsafe{nil} (fixes #25994)
- Fix live programs hang if a [live] function calls another (fixes #15412)
- Fix if-guard struct copy for [heap] vars (fixes #17825)
- Fix recursive anonymous functions and closures (fixes #16349)
- Fix bad function argument name causes compilation error (fixes #26746)
- Fix function parameter mismatch (fixes #26760)
- Fix error for value := &(m[key]) with map values (fixes #15115)
- Fix -g incorrect line number in backtrace (fixes #15781)
- Fix generics gets wrong about types (fixes #25852)
- Fix interface with method str() returned as option (fixes #25931)
- Fix possible memory allocation issue (fixes #26758)
- Cannot use interface b as interface a, although interface b embeds interface a (fixes #18864)
- When calling dump() on a array with a type containing multiple types outputs wrong values and
  breaks execution (fixes #24154)
- Dynamic string interpolation format specifiers (fixes #19077)
- X__json2__Any_free cgen error (fixes #19289)
- Error assignment from incompatible pointer type (fixes #18977)
- C error instead of clean compile or V error (fixes #24462)
- Returned value differs from value to return (fixes #26346)
- V compiler bug: pointer-based sumtype heap allocation creates dangling pointers (fixes #26657)
- Builder error (fixes #14819)
- Keep fn calling order if subsequent expression needs to use a temporary variable (fixes #26134)
- Builder error: C error. This should never happen (fixes #14859)
- Referenced values are displayed incorrectly (fixes #18440)
- Unable to debug using GDB or LLDB (fixes #14904)
- C error found: /box/code.v:14: error: cannot convert 'struct _option_main__Foo_T_int_ptr' to
  'struct main__Foo_T_int *' (fixes #26425)
- Initializing struct in channel bug (fixes #10342)
- Compiling issue (fixes #16832)
- The gc makes the apps run slow at first (fixes #24827)
- Allocating structs on the heap is not efficient (fixes #16575)
- Install from source failed on macOs X Sierra (fixes #16961)
- Incorrect Auto De-referencing of &net.TcpConn in Map Access (fixes #21067)
- Error that occures when using gcc, clang or msvc but not tcc (fixes #25711)
- Struct pointer comparison with nil causes segfault (fixes #26370)
- Int refs interpolate strangely into strings (mut as hex, immutable as addresses) (fixes #15405)
- C error while compiling code on Playground (fixes #17809)
- Types are not respected with -no-builtin (fixes #21264)
- Generic function pointer returns wrong output (fixes #21499)
- Cant compile free standing type well can it (fixes #21934)
- C error, array: initializing an array of list into inside a struct using index (fixes #26372)
- Fix c error in conditional attribution (fixes #26375)
- Fix not finding structure defined in a separate file (fixes #15724)
- Fix wrapping a generic in a struct causing builder error (fixes #22250)
- Fix initializer element is not a compile-time constant (fixes #25684)
- Fix showing the line where interface is used as generic type (fixes #23004)
- Fix c error while migrating vpm to veb (fixes #24044)
- Fix dump() cross-reference field printing recursively (fixes #13370)
- Fix atomic int not respected by tcc (fixes #15365)
- Add switch to turn on generation of boilerplate in c output (fixes #17089)
- Fix undefined behavior signaled by clang sanitizer (fixes #21525)
- Fix incompatible types for redefinition of memcpy (fixes #14458)
- Fix asm volatile with no instructions generating invalid c code (fixes #26719)
- Fix duplicate code generated when using interface from a package (fixes #18326)
- Fix function pointer expected error (fixes #22256)
- Fix referencing an option creating incorrect option (fixes #26160)
- Fix incorrect comptime return with $if/$else (fixes #17262)
- Fix plugin creation not being called properly (fixes #20047)
- Fix two functions returning generic type with one casted and one not (fixes #18077)
- Fix custom print function with -no-builtin (fixes #26216)
- Fix wrong shift (fixes #26378)
- Optimize string concatenation chains (fixes #276)
- Fix compilation with -freestanding missing main (fixes #20227)
- Fix c compilation error using type parameters in function fields (fixes #26629)
- Fix runtime invalid memory access passing decomposed variadic array (fixes #24757)
- Fix asan complaint about comptime_map_it_test (fixes #25765)
- Fix c compilation issue with quoted items in xdoc attrs (fixes #23045)
- Fix static array unknown type c issue (fixes #24164)
- Assigning C.var to var triggers a compiler bug. (fixes #15971)
- Variable declarations after `continue  <label>` cause builder error with `-cc gcc -cstrict` (fixes
  #19973)
- C error when asserting value from `sql db { select from...}` (fixes #23345)
- C compiler error (fixes #24993)
- Compiler fails in submodule definitions (fixes #24649)
- Generic funtion infers base type for pointers (fixes #25208)
- Data read is corrupted, depending on the order of struct embedding (fixes #26788)
- V panic by sync__pool__process_in_thread (fixes #26826)
- Cgen error when changing the signature of a function with a specialized generic struct parameter,
  that is not called (fixes #23014)
- Can't spread rlock-ed shared variable (fixes #17273)
- 'Handling' assert failure (fixes #7868)
- (bug report summary) Builder Error (fixes #17430)
- Incompatible redefinition of 'size_t' (fixes #21477)
- Can't compile generated C (fixes #22762)
- Not having `[console]` makes application hang (fixes #11277)
- Instantiating struct with global on heap causes c error (fixes #22970)
- C code compiling error (fixes #21939)
- Cgen doesn't create temporaries for arguments with multiple references (fixes #22749)
- Building with MSVC Results in Error with Mutable Static Strings (fixes #25541)
- Wrong compile assigment on termux (fixes #17038)
- Str.bytes() bug (fixes #18243)
- Failed to build with make -clang command (fixes #18463)
- Using non-ref `app`, while vweb expects ref (fixes #20826)
- Use freestanding mode, but encounter incompatible size_t redefinition error by C (fixes #23228)
- Unhandled Exception when setting const to function that returns error or struct (fixes #23555)
- Fix global string array not being modifiable in function (fixes #17377)
- Fix os.File.seek() not generating correct C code for mode parameter (fixes #12003)
- Fix memory leak when using closures (fixes #21019)
- Fix c error when inserting struct reference into map that doesn't expect one (fixes #26860)
- Remove all #includes from vlib and manually define function signatures (fixes #304)
- Fix array.repeat(n) not deep-copying interfaces (fixes #14705)
- Fix c error on build with string interpolation of struct with context interface (fixes #15223)
- Fix circular printing not showing item count in array (fixes #21689)
- Fix segmentation fault with json in struct (fixes #13492)
- Fix sort_with_compare not working correctly (fixes #19575)
- Fix wrong array checking when using interface and multiple type bindings in generics (fixes
  #26004)
- Fix for loop with sleep and dump using more memory (fixes #25378)
- Fix program hang in `for` loop with u8 boundary at 255 (fixes #25379)
- Fix using `debug.dump_callstack()` with `-d callstack` causing a C error (fixes #23323)
- Fix compilation error with strings.Builder alias as array (fixes #26767)
- Fix u64 from C losing high part (fixes #14783)
- Fix string interpolation of generic structs and methods returning generic struct references (fixes
  #16340)
- Fix fixed array with option dynamic elem not compiling (fixes #25460)
- Fix inline `if` expression cannot return a closure (fixes #26595)
- Fix weird behavior on iterating an array (fixes #26874)
- Fix appending reference to array of sumtype references generating new memory address (fixes
  #14832)
- Enable referencing C global variables from V code (fixes #22691)
- Fix cgen error for generic function type inferred implicitly (fixes #25388)
- Fix use of float types as vweb function parameters leading to c error (fixes #15220)
- Fix build hang until timeout when using shared object (fixes #18915)
- Fix `bad address` error when using `os.execve()` (fixes #26007)
- Fix local headers not found (fixes #14706)
- Fix c error from a name shadow using the same name as a C function in unsafe (fixes #17831)
- Fix nested `if` in `if var := foo()` broken with `-prod` (fixes #26006)
- Add runtime guards for unsafe math operations (fixes #4261)
- Fix nesting of fixed arrays (fixes #16393)
- Fix cgen error with `-cstrict -cc clang` and defer in match branch (fixes #19092)
- Fix `dump` modifying decoded generic linked list when struct is @[heap] (fixes #25731)
- Fix println strange behavior in struct methods leading to runtime error (fixes #17629)
- Fix c compiler error when using datatypes.LinkedList[&SomeType] (fixes #25214)
- Fix interface deep embedded fields bug (fixes #17667)
- Fix memory leak when inserting random value into struct reference (fixes #18555)
- Fix memory leaks when using `if var := some_map[type]` (fixes #19454)
- Fix c error while compiling freestanding v program (fixes #25567)
- Fix c backend bug on tuple reassign to struct local (fixes #26594)
- Fix c error when building gui library (fixes #26861)
- Fix v generated shared .so crash on dlclose (fixes #15657)
- Fix runtime memory access for sumtype field access without smartcast (fixes #26297)
- Fix json.encode failing under some circumstances (fixes #15840)
- Fix array of empty interface push function c error (fixes #23013)
- Fix runtime error with invalid memory access regression (fixes #26875)
- Optimize string interpolation performance (fixes #7516)
- Fix c transpilation type bug (fixes #10802)
- Fix json voidptr is not struct error (fixes #13491)
- Fix generic methods passing lambda needing type hint (fixes #26259)
- Fix pointer expected error (fixes #26824)
- Fix invalid memory access when smart casting an alias fntype (fixes #17799)
- Add support for array as a map key (fixes #22992)
- Fix error related to empty interface (fixes #25872)
- Fix struct or union expected error (fixes #26837)
- Fix ability to modify a struct from another thread when it's already locked (fixes #14851)
- Fix implicit reference when appending to an interface array (fixes #25448)
- Fix optional val return in map got wrong value (fixes #26239)
- Fix println(struct) unhandled exception 0xc00000fd (fixes #19178)
- Fix -(-2) translated into --2 (fixes #26813)
- Fix json.decode for apidetails map in array with sumtype (fixes #23883)
- Fix incorrect casting of pointers to interface or sumtype (fixes #24309)
- Fix heap struct copy when accessing via an array in if-guard (fixes #10429)
- Fix $embed_file not compiling on win10 with microsoft compiler (fixes #12035)
- Fix autofree memory leak on reused assignment (fixes #18408)
- Fix invalid memory access when iterating on interface types in an array (fixes #26882)
- Fix comptime $for f in t.fields over generic struct with ?[]t / ?[n]t fields (fixes #26903)
- Fix generic-method symbol mangler strips pointer indirection for []&t (fixes #26892)
- Fix comptime passing ?t field to generic uses wrong payload type (fixes #26900)
- Fix v allocating too much memory for generic method returning option (fixes #20276)
- Fix member to c struct giving field not found error (fixes #24102)
- Fix invalid memory access printing union containing interface member (fixes #25953)
- Fix segfault or error c code when shared variable initialized (fixes #26379)
- Fix hot reload failure when using time.now() in interpolation (fixes #19456)
- Fix v-ui binding issues with sumtype ptr cast payload (fixes #22886)
- Fix program freezing with tcc but working with msvc (fixes #23793)
- Fix c compilation error in nested array declaration (fixes #23818)
- Fix flag -live with bug (fixes #14300)
- Fix json.decode on a sum type with a struct variant, results in incorrect data when the input json
  does not have a _type field (fixes #14058)
- Fix Cannot concatenate chars or runes into strings (fixes #17202)
- Fix Nested aggregate temporaries can be collected too early with Boehm in -prod (fixes #26945)
- Fix usecache will build modules with different sumtype _typ define (fixes #25116)
- Fix C errors with generic fn type (fixes #26156)
- Fix Compile error on alpine, /v/thirdparty/zip/ related problem (fixes #26963)
- Fix Debugger not updating variable values correctly during array iteration (fixes #17436)
- Fix Shared objects make function parameters shared (fixes #11957)
- Fix C error with interface combination (fixes #25982)
- Fix "builder error / C error. This should never happen.", when calling
  C.xcb_setup_roots_iterator() from XCB library (fixes #16906)
- Fix The line of code `println(json.encode_pretty(data))` will trigger a compilation error. (fixes
  #26611)
- Fix cast between pointer and integer of different size with a sum type (fixes #14492)
- As cast: cannot cast `v.ast.FnType` to `v.ast.Struct` (fixes #26944)
- Fix support cast expression in dynamic update blocks (fixes #26957)
- Fix C compiler error with arrays.filter_indexed (fixes #26959)
- Fix Fatal error of compilation generic structs (fixes #26675)
- Scope fix (fixes #26891)
- Keep nested aggregate temporaries alive under Boehm GC (#26946)
- Fix generic if-guard string interpolation (#27061)
- Resolve generic sumtype match method calls (#27068)
- Preserve option fn concrete type names (#27085)"
- Preserve option fn concrete type names (#27085)"
- Allow comparison between Option[T] and `none` literal (#27097)
- Pointer compare instead of deep struct_eq when one side is &lvalue (fixes #27089)
- Fix generic closure result expression temps (#27070)
- Avoid or-block err name collision (#27060)
- Fix generic sort comparator reusing wrong body across instantiations (fixes #27121)
- Fix NetBSD build by including system stdio headers (fix #27190) (#27211)
- Fix `$for method in field.methods` dispatch (fix #27076) (#27226)
- Fix `IError` assignment to `?IError` field (fix #26973) (#27227)
- Call GC_set_pages_executable(0) for shared libs on all OSes (fix #27165) (#27230)
- Fix string interpolation of `for mut item in []string` (fix #27122) (#27232)
- Allow consts referencing each other inside anon fn bodies (fix #27087) (#27224)
- Guard C extern fn decls with #ifndef to coexist with macros (fix #27098) (#27236)
- Fix C error on `return $tmpl(...)` when fn returns Result/Option (fix #27094) (#27235)
- Resolve generic map types in concrete contexts (#27058)
- Guard test coverage counter file creation (#27075)
- Fix invalid C for nested `or` block whose last expr is `!void` call (#27012) (#27256)
- Use c_fn_name for fn-variable signatures and closure captures (fix #27109) (#27259)
- Fix returning ?T/!T into ?Alias/!Alias and container variants (fix #27056) (#27264)
- Emit GC_allow_register_threads() in `_vinit` (fixes #27178)
- Keep interface typeof independent of builtin string (#26812)
- Heap-wrap interface-to-pointer-interface `as` casts (fixes #25785) (#27273)
- Fix bound interface method values (#27293)
- Clone comptime selector assignments (#27295)
- Allow chained type aliases (fix #27055) (#27296)
- Fix shared alias field access (#27313)
- Fix C codegen for generic chan pop via if-guard bound var (#27205) (#27337)
- Fix heap struct init hoist positions (#27349)
- Fix fixed array return via local (#27350)
- Use union tag for C union keepalive helpers (#27351)
- Unwrap option smartcast for interface casts (#27352)
- Fix fixed array expression field assignment (fixes #27360) (#27359)
- Add deref for aliased reference types using mut captures (#27377)
- Fix autofree temp args in map expressions (#27321)
- Unwrap option sumtype as casts (#27431)
- Fix option sumtype if expr struct init (#27443)
- Fix fixed array match return temps (#27444)
- Prevent main propagation panic fallthrough (#27462)
- Match aliases by runtime tag (#27461)
- Snapshot Boehm scope GC pins on the stack, fixes #27467 (#27471)
- Fix comparing two option-of-struct values (`?Struct == ?Struct`) (#27496)
- Fix `#line` directive glued to expression in array literal branches (#27495) (#27497)
- Fix bogus generic suffix on alias-of-generic method calls (#27465) (#27505)
- Fix fixed-array `if`/`match` return mixing a call and a literal branch (#27457) (#27504)
- Fix `as`/`is` on option-type sumtype variant using wrong union member (#27478) (#27499)
- Fix sumtype string-rvalue cast, ?&T == nil unwrap, and generic default interface field (#27551)
- Lower Boehm GC free-space divisor to 1 for the opt modes (fix #27555) (#27560)
- Stabilize auxiliary type symbol hashes (#27570)
- Emit interface type-table index as a real symbol under `-usecache` (fix undefined
  `_IError_None___index`) (#27381)
- Include stdio for GCC MinGW prelude (#27577)
- Fix `go expr` handle referencing undeclared `thread__tN` (#27379)
- Fix heap struct init in if expression (#27659)
- Fix generic multi-return interface cast with stale checker types (#27610)
- Fix ownership cgen, or-expr/multi-return, markused dispatch; regex group flags (#27662)
- Fix inlined tmpl scope type reuse (#27687)
- Fix invalid C for `&` reference of fixed array alias (#27665)
- Include Boehm header before spawn wrappers (#27692)
- Simplify enum from_string helper (#27699)
- Prefer exact alias tags in sumtype match (#27719)
- Fix option sumtype match and static method refs (#27747)

#### JavaScript backend
- js: fix backend not supporting [export] attribute (fixes #11375)
- js: fix array.get index out of range panic (fixes #11379)
- js: Backend / unwraping Javascript Objects / TypeError: e.stack.contains is not a function (fixes
  #10393)
- js: add output file for js_browser_builtin_print_regression.v (#26847)
- js: fix tos functions support (fixes #26304)
- js: fix TypeError with in operator in map (fixes #16404)
- js: JS backend errors (fixes #16415)
- Fix optional pointer properties cannot be mutated (fixes #24406)
- Fix js-backend cannot compile life.v (fixes #20667)
- Fix Playground `@LOCATION` and `@FILE_LINE` interpolation problems (fixes #23554)
- Fix Javascript cross compilation error (fixes #24784)

#### Comptime
- gen: fix comptime zero/new type expression resolution (#27048)
- comptime: include parent methods in $for on alias types (fixes #25405)
- comptime: add comptime-evaluated functions (fixes #26475)
- comptime: fix mix user defines and system defines (fixes #25176)
- comptime: fix struct comptime remove attrs' quotation mark (fixes #24186)
- comptime: convert some useful functions like dump to comptime fns (fixes #22864)
- comptime: Detailed `attrs` for methods (fixes #19082)
- comptime: Unable to take address of constructed method call, but can make a constructed method
  call (fixes #16221)
- comptime: fix $compile_error to locate the actual error position (fixes #24575)
- comptime: allow only explicit auto-expand of []string in compile-time $for loops (fixes #9278)
- comptime: fix unknown type error when using a generic interface (fixes #20762)
- comptime: add type metadata accessors .pointee_type, .payload_type, .variant_types, plus
  $zero(TypeExpr) and $new(TypeExpr) (fixes #26980)

#### vfmt
- Preserve attribute call syntax in vfmt (#26769)
- Allow conditional selective imports (#26787)
- Fix vfmt breaks the new attributes syntax (fixes #26766)
- Fix v fmt can create uncompilable code (fixes #26035)
- Inline if stmt not strict enough (fixes #14875)
- Array initializers should be indented (fixes #24091)
- Prioritize internal error exit code (5) over format-diff exit codes (#26857)
- Fix inconsistent wrapping of long lines (fixes #16543)
- Fix inconsistent wrapping of lines with + and - (fixes #25992)
- Automatically add imports for vlib modules (fixes #23389)
- Fix format line break for ORM update with multiline function (fixes #25883)
- Fix match with or expressions (fixes #17201)
- Fix format error on types (fixes #25496)
- Fix single-line short if expressions forced to multi-line (fixes #26915)
- Fix `parser`: anonymous struct type literal not accepted as a generic type argument (`fn[struct {
  … }](…)`) (fixes #26894)
- Fix [vfmt] Single-line short if expressions are incorrectly forced to multi-line (fixes #26941)
- Orm fix (fixes #26968)
- Keep enum name when stringifying fixed-array size expressions (#27106)
- Keep trailing comment on array element when next line starts with `.enum_val` (fix #27074)
  (#27222)
- Keep single-line struct init inline inside single-line array literal (#27239)
- Respect VFLAGS preferences (#27305)
- Don't prefix current-module types inside `fn` typed struct fields (#27475) (#27506)
- Keep first multiline fn parameter (#27600)

#### Tools
- build: fix tcc error library 'atomic' not found (fixes #18183)
- build: combine the v.c and v_win.c (fixes #4868)
- build: use PGO in -prod (fixes #7024)
- build: add command for generate c project (fixes #19972)
- vsh: cannot use constants from auto-imported modules (fixes #6372)
- editors: push syntax highlighting to vim and neovim (fixes #10321)
- make.bat: bootstrap from v_win.c only (#26779)
- cmd/tools/vsqlite: route dot commands from CLI args to dot_cmd (#26801)
- make: fix building with legacy-support without macports (fixes #24227)
- makev.bat: fix Clang bootstrap on MinGW-targeted LLVM installs (#26978)
- cmd: handle v share API failures (#27598)
- doc: fix changelog formatting (#26713)
- ci: add missing egl dep to sanitized ci (#26712)
- vpm: add commands to link or unlink V projects (fixes #24386)
- vpm: fix installing package from local git repository fails (fixes #21986)
- Add V version manager (fixes #21797)
- vpm: support custom mirrors for package installation (fixes #26217)
- Fix v up removes v and v_old, then fails (fixes #18325)
- cmd/tools: add vsqlite interactive SQLite CLI (#26793)
- vet: warn for confusing regex (fixes #26011)
- ci: fix v-analyzer build in "V Apps and Modules" workflow (#26807)
- repl: mkdir temp folder before chdir to avoid startup failure (#26805)
- cmd/tools: watch flag breaks backend option (fixes #24571)
- cmd/tools: allow specifying the location of the symlink (fixes #25244)
- vvet: assert true, 'multi line string with spaces at the start of the next lines' causes `v vet
  a.v` to fail (fixes #26467)
- repl: vlang repl is slow on OSX (fixes #23128)
- ci: fix vtcc int(0x8000_0000) overflow; document discord.v disable (#26858)
- Fix vshare.v test failing due to linkage with clang (fixes #22692)
- vpm: fix contradictory v install behaviour (fixes #16385)
- Fix first line after // vfmt off being replaced (fixes #23629)
- Vdoc incorrectly looks for modules past v.mod (fixes #14224)
- Time recording error in repl. (fixes #24317)
- all: remove !*.* gitignore rule that interferes with personal exclusions (fixes #24590)
- all: fix vrepl when up/folder `xxx/cmd/tools` is not writable (fixes #10324)
- Fix wrong replacing of @ to $ in links in html vweb templates (fixes #11978)
- ci: fix vtcc sed patch — use int(-2147483648) not u32 for shf_private (#26869)
- Rename make.bat to another name (fixes #21497)
- ci: fix release numbering in manual release workflow (fixes #26214)
- benchmark: fix nixos V panic: string.repeat: count is negative: -26  (fixes #10974)
- Fix v doc: cannot generate an HTML documentation of my own project (fixes #9170)
- Fix vdoc does not generate enum description immediately following $if statement (fixes #23338)
- vpm: refuse to overwrite an installed module with uncommitted or unpushed git changes (#27014)
- all: restore .gitignore rule for extensionless binaries (#27019)
- ci: update cross-platform-actions/action to v1.1.0 for BSD CI (#27195)
- vpm: normalize module path on update/remove (fix #27192) (#27210)
- Surface command failures in cmd/tools/fast/fast.v docs upload (fix #27038) (#27237)
- ci: fix vfmt and http redirect failures (#27319)
- Store C error reports as SQLite columns (#27322)
- Store C error report context lines (#27325)
- Store the V source line of a C error in a bug_reports.v_lines column (#27342)
- Fix `v watch run` not reloading on source changes (fix #27463) (#27501)
- ci: deploy docs.vlang.io from GitHub Actions (fix #27038) (#27520)
- Fix vdoc dropping the module overview comment when the first symbol also has a doc comment (fixes
  #27672) (#27677)
- Include build flags and V source in C error bug reports (#27735)

#### Operating System support
- make: add RegQueryInfoKeyW, RegEnumKeyExW, RegEnumValueW to advapi32.def (fixes #18918)
- build: fix 'this app cannot run on your PC' error (fixes #13795)
- closure: add sparc64 support (#26731)
- ast,pref,genc: bootstrap ppc64 arch (#26743)
- closure: add ppc64 ELFv1 support (#26749)
- build: fix compilation error on Raspberry Pi (fixes #12907)
- properly define stdin, stdout, and stderr for FreeBSD (#26920)
- tcc/bionic: fix unresolved __builtin_bswap16/__builtin_nanf on Termux (fix #27207) (#27277)
- mssql: add macOS support and improve ODBC build detection (fixes #18966)
- Fix parse_file() permanently breaks spawn + os.execute() on macOS (fixes #26633)
- net: fix importing net.openssl on linux causes tcp_conn.accept to fail (fixes #21257)
- net.mbedtls: fix cannot use mbedtls modules on macOS arm with tcc (fixes #21639)
- veb: fix session_app_test.v failure on OpenBSD (fixes #26012)
- Fix V fails to symlink after updating on Windows 10 (fixes #15580)
- net.http: fix HTTPS GET request fails on OpenBSD with tcc (fixes #26398)
- os: fix inconsistent behaviour of os.glob() on Windows and Linux (fixes #15448)
- db.sqlite: fix thirdparty amalgamation not found on Linux (#26724)
- builder: fix linux cross compilation for veb with -d use_openssl (#26733)
- builder: fix unable to override minimum macos version (fixes #10796)
- ci: increase timeout for gcc-freebsd job in FreeBSD workflow (#26814)
- net: `net.listen_tcp()` doesn't work on ipv6 disabeld Linux (fixes #12176)
- Cannot cross compile to linux from mac (fixes #18089)
- `vlang` 0.3.5+ broken on PowerPC (macOS, FreeBSD, Linux); while 0.3.4 builds fine (fixes #20507)
- sokol: restore Linux GL 4.1 default (fix the X11/EGL context creation regression for Ubuntu 20.04
  on older integrated GPUs, similar to 765cb7cfb6) (#26849)
- sqlite: use bundled amalgamation on Linux/macOS when pkg-config is unavailable (#26817)
- pref: fix c error building from source on Void Linux (fixes #14559)
- term.ui: add support for raw linux tty (fixes #25463)
- Subtle runtime segfault on Linux x86_64 in GitHub actions CI (fixes #26121)
- clipboard: clipboard not working on windows and doesn't use global on linux (fixes #11338)
- builder: Compile error parallel-cc on windows (fixes #23174)
- os: `os.data_dir()` is not common for Windows (fixes #24288)
- os: on windows, os.execute() disallow some char in cmd (fixes #25756)
- net: Compiling on windows with openssl (fixes #13980)
- gg: `fn gg.Context.text_width` does not return the correct width of the font on Windows (fixes
  #19516)
- os: Windows 10 folder corrupted 'v run' command (fixes #25364)
- builtin: windows gg apps runs without having a window when launched from a file explorer (fixes
  #25858)
- all: v symlink on Windows 11 broken. (fixes #24675)
- net: websocket client connection in windows (fixes #24715)
- Error: conflicting types for '__v_thread_bool_wait' on cross compile to windows (fixes #13871)
- all: vlang doesn't compile on arm windows (fixes #23917)
- pref: fix .vsh compilation not working on macOS (fixes #13601)
- Implement cg_call() for ARM64 on macOS (fixes #26878)
- builtin: fix undefined GC symbols when building with tcc and bundled libgc on macOS (fixes #25527)
- term.ui: fix key events not working in iTerm on macOS (fixes #14924)
- pref: fix macOS builtin option error (fixes #16243)
- db.mysql: fix no output on windows when using mysql lib (fixes #14464)
- builtin: fix v commands changing console font on windows (fixes #15124)
- builder: fix msvc error with cflags and windows config (fixes #15638)
- builtin: fix sort() behaving differently on linux and windows (fixes #16512)
- make: fix cannot build v under windows 7 32b (fixes #23137)
- builder: fix hot reload on windows (fixes #3548)
- Fix db.sqlite.sqlerror on windows 11 from release download (fixes #20744)
- pref: fix 32bit closures broken on windows (fixes #25803)
- Fix windows cannot compile v.exe (fixes #26919)
- pref: fix v -cc msvc does not include bwdgc under windows (fixes #24229)
- builder: fix db.sqlite errors on windows (fixes #25069)
- Fix v repl not working in certain shells on windows (fixes #15712)
- builder: fix cannot cross compile to freebsd while windows works (fixes #22333)
- Fix parallel compilation failing on windows (fixes #26877)
- stbi: fix c.stbi_load failing on clang windows (fixes #17248)
- encoding: add support for windows-1252 encoding (fixes #19198)
- builtin: fix building on windows 7 failing due to missing psapi.h (fixes #26885)
- builtin: fix windows backtrace false positives (fixes #6654)
- sokol: fix sokol.audio not working on windows tcc (fixes #15863)
- Fix hot code reloading not working on windows (fixes #16256)
- net.http: fix incorrect error messages on windows when http request fails (fixes #25393)
- Fix incompatible integer to pointer conversion on windows execinfo (fixes #17032)
- builtin: split cfns.c.v into windows and linux parts (fixes #25821)
- builder: fix windows cross compilation arm error (fixes #24785)
- builder: fix hot code reload with graphics not working on windows 10 (fixes #3054)
- os: fix prebuild release and manual installation crash on windows (fixes #19466)
- builtin: fix lf automatically converted to crlf on windows (fixes #25640)
- Fix makev.bat fails on windows-latest: TCC bootstrap crashes at runtime, Clang 20 fallback fails
  on vc/v_win.c (fixes #26958)
- builder: fix Cross compiling for Linux on Windows does not work (fixes #12128)
- builder: fix Cross compilation failed, windows>linux (fixes #15461)
- builder: fix Cross compiling from linux to windows produces very slow performing binary (fixes
  #17737)
- Fix sporadic runtime failure of assertion with `-gc boehm_full_opt` on windows (the default gc
  mode) (fixes #17916)
- Fix Rethink the way DLLs are created under Windows (fixes #24641)
- Fix v up error on windows (fixes #15298)
- net.http: fix Strange error message for invalid site on Windows (http.get) (fixes #16968)
- net.http: fix windows: Failed to upload a file via content_type: multipart/form-data (fixes
  #19256)
- builtin: fix libbacktrace not supported on OpenBSD (fixes #22261)
- readline: fix The read_char () of the readline module does not work in Windows OS. (fixes #24686)
- builtin: fix flaky segfault with boehm gc on FreeBSD (#26970)
- db: sqlite: fix ADDR macro conflict on Windows by using #flag instead of #include (#26982)
- makev.bat: fix Windows TCC bootstrap (#26998)
- sync: fix sync on freebsd so that shared_nested_lock_runtime_test.v passes (#27013)
- builder: prevent coroutines_runtime_test on FreeBSD (#27016)
- ci: install SQLite via PowerShell instead of v vsh on Windows (#27071)
- ci: fix windows tcc stack (#27084)
- builder: fix cached vsh run on windows (#27083)
- ci: group logs sections for FreeBSD and OpenBSD (#27099)
- ci: group logs sections in Tools CI for FreeBSD and OpenBSD (#27135)
- makefile: fix compatibility with BSD make (or bmake on Linux) (#27157)
- builtin,cgen: address Windows compilation errors when using tcc toolchains (#27186)
- vdoctor: remove redundant ANSI decoding for wmic output on Windows (#27203)
- pref: fall back to bundled tcc on Windows when gcc is not in PATH (fix #27119) (#27233)
- doc: document compiling for iOS on macOS (#27245)
- all: fix master CI failures on OpenBSD and markdown (#27246)
- gg: fix compiler error of ved on windows (adjust declaration of struct C.RECT from windef.h)
  (#27275)
- Fix macOS tcc header lookup (#27134)
- db.sqlite: link libm on linux (#27323)
- net.http: add ALPN negotiation to the Windows SChannel backend (#27395)
- net.http: speak HTTP/2 over the Windows SChannel backend (#27397)
- net.mbedtls: enable MBEDTLS_THREADING_C on Windows and macOS (#27437)
- builder: fix infinite loop in find_module_path for projects at a Windows drive root (#27473)
- builtin: fix GetFinalPathNameByHandleW declaration for TCC on Windows (#27534)
- builtin: guard linux_bare amd64 syscall asm with $if amd64 (#27564)
- ci: use FreeBSD version 15.1 (#27597)
- sokol: add opt-in Windows D3D11 support (#27654)
- time: declare the Linux timerfd C API (timerfd_create/settime/gettime) (#27642)
- fasthttp: add Windows IOCP backend (#27710)
- fasthttp: preserve pointer-sized Windows sockets (#27727)
- net.http: fix vschannel https_make_request() buffer leaks on Windows (#27717)
- sync.stdatomic: restore TCC Linux thread fence (#27750)
- ci: run gitly (veb/fasthttp) on Windows and check it serves the expected HTML (#27741)

#### Examples
- Fix cannot run abcd example from documentation (fixes #18538)
- Improve the AI heuristic for 2048, in order to consistently reach above 4096 (#26716)
- Add a 15 puzzle game (#26752)
- eventbus: fix example fails to compile (fixes #26763)
- Update wasm_codegen for current wasmer (fixes #22607)
- Memory leak in many of the examples in V (fixes #24738)
- Mac: examples/database/mysql.v fails (fixes #20475)
- io: fix io.read hanging for server example (fixes #12194)
- Improve error message when running shader examples (fixes #16125)
- net: examples/concurrency/concurrency_http.v fails on BSD with tcc (fixes #24728)
- Examples/2048: consumes GPU without user interaction (fixes #6602)
- net.http: fix comparison example fetch HN stories failing on OpenBSD (fixes #15548)
- doc: fix special channel features example needing set capacity to succeed (fixes #23481)
- builder: fix termux hot reload example segmentation fault (fixes #18135)
- all: convert js_dom_draw example to veb (fixes #22603)
- compress.zstd: fix use zstd example outputting nothing (fixes #25071)
- builder: fix compiler bug when trying to run the 2048 example on macOS (fixes #15519)
- doc: fix array slice example to match documentation (fixes #21487)
- db.sqlite: fix v examples sqlite (fixes #17888)
- Fix bugged numbers in 2048 example (fixes #13620)
- Remove unused variables for veb middleware (#27025)
- Remove unused variable in snek JS (#27036)
- Remove unused variable/function in viewer (#27037)
- x.async: fix format for example in README (#27046)
- cli: render command groups, inherited flags, examples and learn-more in --help (#27124)
- term: fix misleading example in README (fix #27120) (#27229)
- ci: smoke test the veb example (fasthttp) http server on windows (#27731)


## V 0.5.1

*9 Mar 2026*

#### Improvements in the language

- New clean and fast v2 backends: cleanc (similar to the old C backend), ssa/arm64, ssa/amd64,
  cleanc backend can already self host!
- Add a new generic solver stage (gated behind `-new-generic-solver`) (#26280)
- Refactor $var to ${var} across entire repository, make vfmt always output the newer form
  `${expr}` (#26494)
- Fix support for match exprs with nested if exprs (#26599)
- Add OS-specific headers support for #include directives (#26654) (fixes #26562)

#### Checker improvements/fixes

- Fix compiler panic on wrong arg count with or block (#26665)
- Support gotodef for fn param and []Type (#26193)
- Error for unwrapped option/result types used with in operator (fix #26208) (#26223)
- Expand @VEXEROOT, @VMODROOT, DIR, $d(), $env() inside $embed_file(path) too (#26319)
- Fix global empty const type check (fix #26324) (#26332)
- Add error message call stack support (requested by #16127, #24575, etc) (#26356)
- Fix option in struct member infix expr and swapped none comparion (fix #26351) (#26373)
- Disallow `foo()? == foo` where foo returns `!string` (fix #26383) (#26403)
- Unset `@VCURRENTHASH` for V build/bootstrapped outside of a Git repository (fix #26407) (#26426)
- Check generic struct fields and initialisation (fix #26433) (fix #26436) (#26450)
- Preserve mut in other non-none if branch (fix #26491) (#26495)
- Fix sql statement using an unwrapped option value from an if guard (fix #26496) (#26505)
- Add type checking for param of fn passed as generic arg (fix #26195) (#26257)
- Add warning for `fn f(x u8) {} f(999)` (fix #26584) (fix #26585) (#26586)
- Add passes for top level decls (fix #26306) (#26589)
- Avoid panic on unresolved infix operand types in -check (fixes #26458) (#26607)
- Fix shared array slice type with implicit clone (fixes #26663) (#26666)
- Fix autofree crash with option/result method chains (#26694)

#### Parser improvements

- Disallow `[3]!int{}` (fix #26244) (#26249)
- Get correct generics for generics struct fn with generic param (fix #26191) (#26251)
- Fix dump() free bug for v.ast.TypeSymbol (fix #26282) (#26283)
- Disallow `[T]` as fn return type  (#26530)
- Show where another declaration is located (fixes #26483)
- Fix `pub:` not being detected in structs in -vls-mode (#26581)
- Fix anonymous function name collisions across files (#26642)
- Remove @[minify] from structs with enum fields (#26661)

#### Compiler internals

- v.comptime,v.generics: unwrap receiver type, support more generic comptime exprs (#26350)
- v.generic: improve new generic stage, unwrap generic ident info, set ct_expr to false if solved,
  update receiver_type generic flag (#26366)
- v.generics: improve the new generics stage, by fixing unwrapping in nested generic struct, also
  fix suggestions from previous PR (#26430)
- table: fix generics crash (fix #26438)
- markused: add array method map and filter support (fix #26233) (#26238)
- v.pref: exit early with an error message, if coroutines are not supported yet on the current
  platform, instead of producing a cgen error (#26342)
- builder: fix compile error message for -m32 (fix #16639) (#26353)
- v.builder: add -stats for top level statements and non-vlib top level statements (#26451)
- v.pref: improve musl detection; fixes __atomic_thread_fence for all musl nixes (fix #26449)
  (#26460)
- v.builder: always apply -fno-strict-aliasing too, on `-cc gcc -prod` to avoid the need for the
  `-cflags -fno-inline-small-functions` workaround with gcc > 12.0 (fix #26512) (#26552)
- v.scanner: optimise ident_dec_number, ident_oct_number, ident_hex_number, by using precomputed
  digit_table and letter_table consts, instead of u8 method calls
- v.scanner: eliminate str_helper_tokens changes outside string interpolation (fix speed loss after
  106da40)
- markused: add typ==0 guard for MapInit to fix panic in comptime $else branch (#26652)

#### Standard library

- builtin.closure: improve ppc64le closure if PIE (#26172)
- rand.xoroshiro128pp: prevent generation of extra zeros in u16() (#26229)
- thirdparty: fix tcc __atomic_thread_fence (fix #25856) (fix #26158) (#26185)
- builtin.closure: use volatile register for s390x (fix #24383) (#26256)
- thirdparty: update zstd patch with commit 8aa0369 (#26312)
- regex.pcre: add non-greedy quantifiers like `*?`, `+?`, `??` (fix #26579) (#26582)
- regex.pcre: optimise for speed the PCRE implementation (#26609)
- atomic: and/or bitwise ops (#26646)
- x.json2: add a `strict: true` mode for x.json2.decode(), that rejects string-to-number type
  casting during decoding (fix #26082) (#26220)
- builtin: add array.last_index() (#26252)
- bitfield: fix pop_count(), add test (#26262)
- io: deprecate the `io.string_reader` module (not used in vlib, with confusing and under
  tested/documented API - see #25713 ) (#26274)
- time: add Duration.times/1
- os: add Pipe.write_string/1 (#26286)
- gg: add .draw_ellipse_filled_rotate and .draw_ellipse_empty_rotate APIs (#26309)
- gg: add draw_ellipse_thick and draw_ellipse_thick_rotate (#26327)
- os: fix args quoting in win_spawn_process (fix #26261) (#26339)
- gg: optimize ellipses draw functions (#26340)
- gg: text_width_f
- math: fix acosh() for 0.0 (#26360)
- math: rewrite round() to match closely the Go version (and mpfr's one), update test (#26381)
- gg: optimise the ``draw_rounded_rect_filled`` function (#26390)
- os: add missing is_opened checks to File.read* functions (fix #26096) (#26413)
- x.json2: add `@[json: name]` attr support for enum values (fix #26437) (#26441)
- x.json2: rename Any.arr() to Any.as_array() for consistency with as_map(), as_map_of_string();
  deprecate Any.arr() (#26455)
- breaking,x.ttf: extract vlib/x/ttf/render_sokol_cpu.v in a separate module x.ttf.render_sokol,
  to enable headless programs, that do not use gg, to not depend on OpenGL, DX12, Metal etc, through
  sokol (#26477)
- crypto.blake3: add @[direct_array_access] and improve f() performance (#26480)
- crypto.rc4: add `@[direct_array_access]` (#26507)
- x.crypto.slhdsa: fix slh signature testing on latest version (fix #24086) (#26519)
- crypto.pbkdf2: replace a panic with an error return (#26526)
- regex: fixed missing OR operation on anchor flag (#26540)
- regex: new PCRE compliant regex submodule written in pure V, available through
  `import regex.pcre` (#26545)
- x.json2: fix decoding wrong value depending on field order (fix #26503) (#26571)
- crypto: add shake128 and shake256 entries into crypto.Hash enum (#26576)
- vlib: add x.atomics - implement native_x86-64_atomics in V and assembly, without depending on an
  external C library (impl #26474) (#26529)
- os: use _dyld_get_image_name() to increase compatibility with older versions of Mac OS X like
  10.4 (#26617)
- crypto: move up AEAD interface from experimental namespace to `cipher.AEAD` (#26632)
- builtin: fix `camel_to_snake` underscore placement in uppercase runs (#26634)
- time: parse_http_header_string (#26636)
- flag: add DocOptions/Show to FlagParser (#26630)
- runtime: fix issues with nr_cpus() (#26679)
- thirdparty,sokol: add wayland support (#26682)
- thirdparty,sokol: fix frame pacing issues on xwayland sessions, prevent sending some keycode
  events on wayland (#26706)

#### Web

- net: add raw sockets support (implement feature request from #19565) (#26237)
- veb: remove 2 clones of response bodies; reduce the GC load for the most common case (fix #25423)
  (#26236)
- wasm: support basic match keyword handling (#26246)
- wasm: fix infinite loop using continue in C-like for loops (#26250)
- wasm: add basic `for x in start .. end {` support (#26248)
- wasm: implement basic string operations (#26260)
- veb: fix double-send error when after-middleware sends response (#26270)
- builder,wasm: fix pointer size to 4 for `-b wasm` before the checker stage (#26281)
- wasm: support basic string interpolation (#26288)
- wasm: fix string plus assign with call expr (#26287)
- wasm: handle `for` in strings and FixedArrays (#26290)
- wasm: support WASI program arguments and IO functions (#26294)
- net.mbedtls: increase default timeout to 10s (like in Go): 550ms was too low
- net: add jsonrpc module (#26330)
- fasthttp,veb: static files via sendfile
- wasm: fix size of pointers in structs (#26357)
- thirdparty.mbedtls: upgrade to v3.6.5 (#26365)
- wasm: only compile `.wasm.v`, and platform independent `.v` files (#26386)
- fasthttp: fix sendfile (#26402)
- wasm: add run support with wasm-micro-runtime/iwasm (#26417)
- veb: fix unset Content-Length header, in responses with an empty body (#26431)
- veb: fix error lines for html templates via source to source mapping
- net.http: enable test for relative redirects (#26513)
- fasthttp: fix IPv6 support (fix #26548) (#26549)
- mbedtls: better ux around client timeout by mentioning the mbedtls_client_read_timeout_ms flag
  (#26574)
- Document `$veb.html()` too in the compiler error messages, as a known comptime function (#26605)
- fasthttp: remove zero-byte initialization in read buffer #26640
- net.http: stop reading after Content-Length bytes on keep-alive responses (#26669)

#### ORM

- Add explicit JOIN support (INNER, LEFT, RIGHT, FULL OUTER) (fix #21635) (#26400)
- Support embedded structs
- Make work with generic structs
- Fix generic struct creation inside a generic function
- Resolve generic inserting object type
- Cgen bug fix (fixes #25847)
- Handle inserting enum fields (#26680)
- Add aggregate function support (#26697)
- Add transaction API with savepoint-backed nesting (#26707)

#### Database drivers

- mysql: use correct link flag for both tcc and msvc (#26539)
- pg: exec_no_null(); gx: remove deprecated test; parser/tmpl: %raw translations;
  veb: time_to_render()
- fix(db.sqlite): replace vstring() with tos_clone() to prevent use-after-free (#26700)
- feat(db.sqlite): add Row.names, get_string/get_int, and improve exec_map (#26702)

#### C backend

- Fix multi dim fixed array with opt elem (fix #26243) (#26258)
- Fix array.contains() when right is ref (fix #26253) (#26255)
- Ast,checker,cgen,parser: fix comptime $if assign expr (fix #26061) (#26242)
- Promote non generic sumtype pointer initialiations to the heap too (#26285)
- Fix generic function error propagation type mismatch (fix #26263) (#26295)
- Fix interface pass string ref arg (fix #26293) (#26296)
- Fix shared array assigned call expr with fixed array (#26320)
- Fix fixed array of option with different size (#26326)
- Fix call with fixed array of builtin struct (#26328)
- Fix array init with option array (fix #26329) (#26331)
- Fix alias indent (fix #26272) (#26333)
- Fix chan autostr (fix #26337) (#26338)
- Transformer,markused,cgen: fix some problem for array init when use `-new-transformer` (#26341)
- Fix `-assert backtraces` after e317c63
- Fix for function-like macro '_BIONIC_AVAILABILITY_GUARD' which is not defined in older termux
  releases (#26345)
- Fix empty shared struct init (fix #16234) (#26354)
- Add rv32 inline assembly support (#26362)
- Fix fn arg for struct nested fields (fix #26346) (#26349)
- Fix `+=` overloading for aliases, regression after 29e60da #23967 (fix #26416) (#26423)
- Fix unused functions returning fixed arrays of custom structs (fix #26439) (#26440)
- Fix or-block with fixed array constants with GCC 15.2 (fix #26442) (#26443)
- Fix uninitialized interface bug (closes #17372)
- Fix regression in `./v test vlib/toml` after 38ac4e6 (#26485)
- Fix generation of struct initialisers for structs with option fields, inside ternaries (fix
  #26476) (#26493)
- Fix the saving of g.skip_stmt_pos and g.stmt_path_pos when generating anonymous fns (fix #26498)
  (#26508)
- Fix generic type handling bugs
- Fix -autofree used for code doing "string ${f(@VEXE)} interpolation" (#26521)
- Fix multi-return match in closure (fix #26558) (#26566)
- Fix alias for interface and option types (fix #26551) (#26565)
- Autofree fix generic math.min[T] used with time.Time (fix #26575) (#26577)
- Fix extra dereference when indexing array of fns passed by pointer (fix #26556) (#26591)
- Fix orm shared conn on sql expr (fixes #26479) (#26610)
- Fix comptime match assign in generic fn, T.name string intp (fix #26053) (#26597)
- Fix bit-field generation for option/result types in minified st… (#26670)
- Use unsigned int for enum bit fields or unspecified size in @[minify] structs (#26678)
- Fix auto-deref var in autofree string re-assignment (#26689)

#### vfmt

- Fix parser failing on duplicate methods in $if/$else blocks (fix #26271) (#26278)

#### Tools

- vwatch: fix process handle leak in kill_pgroup() (#26269)
- vwatch: fix `-o` short flag conflict that broke hot reload (fix #26221) (#26277)
- vcomplete: add git-fmt-hook command (#26396)
- vrepl: fix handling of `//` inside string literals (fix #25603) (#26240)
- v.help: add help for git-fmt-hook tool (#26394)
- Add support for `v missdoc @vlib`
- Add support for `v quest`
- Add support for `v install --local gui`
- Support .vcheckignore pattern files for `v check-md .` (#26623)

#### Operating System support

- msvc: split multi-token -I/-L values from pkg-config (#26637)
- wasm: fix path separator in windows (#26264)
- time: fix overflow in time.sys_mono_now() on windows (#26273)
- sokol: fix errors for audio unsupported on OpenBSD (fix #26299) (#26305)
- db.pg: improve support on OpenBSD (#26316)
- os: fix get_raw_line for EOF on OpenBSD (fix #26361) (#26368)
- Add support for vgit-fmt-hook on OpenBSD (fix #26344) (#26388)
- builtin: use -Xlinker flags on macos, for compilers != tcc, to pass the rpath folder (fix for
  folders with spaces)
- builtin: fix for tcc builds on paths with spaces on linux
- os: implement readlink/1 on !windows (#26405)
- builtin: fix compilation with tcc on OpenBSD using libgc (fix #26447) (#26448)
- fasthttp: multi threading fix reads in the socket in linux (#26478)
- time: prevent linux time functions from being included in non-linux platforms (#26596)
- Fix hanging when printing to console in a `-subsystem windows` executable (#26572)
- builder: fix Windows pkgconfig paths and MSVC flags (#26631)
- net.vschannel: chunk large TLS payloads to fix 16KB EncryptMessage crash on Windows (#26681)

#### Examples

- examples,strings: add a new `strings.lorem` module; use it in the Markov chain text generator
  example (#26387)
- Add examples/gg/pong/pong.v (#26528)
- Improve pidigits.v using a much faster spigot algorithm
- sokol: fix `v run examples/2048/` on macos (regressed after 5d6de17) (#26705)

## V 0.5.0

*31 Dec 2025*

#### Improvements in the language

- Add comptime `if is shared` support (fix #25600) (#25602)
- Make `defer{}` scoped by default, use `defer(fn){}` to get the old behavior #25639) (#25665)
- Add gotodef support for nested struct members, fn return types, etc (#26131)
- Add a new v.comptime stage `COMPTIME`, that runs after the checker (`CHECK`), and before the
  transformer (`TRANSFORM`), to simplify the work that later stages do #26068 (#26161)

#### Checker improvements/fixes

- Correctly detect variadic arg passed to struct fn (fix #25504) (#25509)
- Fix $(field.name) access on closure fn (fix #25513) (#25514)
- vls: skip unrelated files (#25531)
- Fix mutability in `for in` loops with pointer values (fix #25520) (#25536)
- Fix type inference, when pushing an empty array to a 2D array (fix #23854) (#25508)
- Prevent array.insert for array of references when non-reference is passed (fix #25511) (#25557)
- Add more support for mod autocomplete, allow for .vv files too (#25562)
- Fix cast from an empty struct to option (fix #25566) (#25581)
- Ensure ?Struct is not parsed as ??Struct when param is ?T (fix #25559) (#25564)
- Fix if branch type nr_muls mismatch (fix #25556) (fix #25555) (#25571)
- Fix comptime else branch handling (fix #25586) (#25589)
- Smart detect `or {}` inside loop when using `c <-val` (fix #24550) (#25435)
- Vls fix goto definition (#25595)
- Fix generic resolve for external module generic static method call (fix #21476) (#25634)
- Correctly detect type, when prepending to generic array (fix #25585) (#25645)
- Allow cast from voidptr to sumtype in unsafe block (fix #25652) (#25657)
- Disallow calls to a shared receiver method, on a non-shared var (fix #25577) (#25656)
- Fix or block endwiths expr (fix #25329) (#25667)
- Set ast file fallbacks for vls (fix #25678) (#25679)
- Error/warn when using `defer(fn)` inside function-scope and `lock` stmts (#25681)
- Maintain correct ref level in generic fn (fix #25676) (#25687)
- In vls mode, make ensure_type_exists return true (#25695)
- Only collect/hoist inner vars, when `defer` is function-scoped (#25693)
- Improve type checking for sumtypes with generics (fix #25690) (#25699)
- Unwrap for base type if ft.typ and inferred_typ are both opt (fix #25517) (#25728)
- Disallow deference of nil (fix #25740) (#25746)
- Fix comptime main fn (#25747)
- Parser,fmt,checker: use a trie for matching the generic array methods `all`, `any`, `count`,
  `filter`, `map`, `sort` and `sorted` (#25759)
- Fix array fixed unresolved return check and resolver (fix #25774) (#25790)
- Allow explicit sumtype to option casts (fix #25796) (#25812)
- Fix possible race on expected arg types unwrapping on cgen (#25815)
- Skip init check for options (fix #25798) (#25830)
- Fix module var set at change_current_file() (fix #25845) (#25846)
- Improve handling of array decompose for dynamic arrays and array init (fix #25838) (#25843)
- Force all fn declarations to follow after all other top level statements (fix #25889) (#25890)
- Fix used features tracking when printing pointer values (fix #25899) (#25901)
- Match type when auto deref occurs (fix #25913) (#25916)
- Relax the redundant () check to a notice, to enable a future `v -W test vlib/builtin` job on the
  CI
- remove () from match branch exprs (fix #25950) (#25952)
- Fix array map anon fn return fixed array (fix #25928) (#25977)
- Cleanup the output of `v new --web abcd` after feedback from https://youtu.be/IuE6Bo1klK0?t=555
- Allow assign to a shared int var (fix #25986) (#25988)
- Ensure type of global exists (fix #25910) (#25998)
- Ensure fn pointer cannot be used as non-fn argument (fix #26017) (#26022)
- Make sure  `$for` eval body statements at least once to set types and avoid markused issues later
  (fix #26058) (#26063)
- Fix return static method name (fix #26105) (#26110)
- Support gotodef for struct init and sumtype rhs (#26157)
- Detect circular type references in sumtype declarations (fix #24511) (#26162)
- Add interface type handling and new testcase (fix #24116) (#26165)
- Allow enum fields to reference previously declared fields (fix #25241) (#26173)
- Clear all ref from autostr receiver_type (needed by #25857) (#26202)
- Allow for `_` being used as both `import x as _` and `fn f(_ int) {` (fix (#26219) #26230

#### Parser improvements

- Fix vls mode strut mut keyword (fix #25548) (#25551)
- Fix vfmt comment in struct init after the update expr (fix #24361) (#25668)
- Fix infix expr comment in middle (fix #24183) (#25671)
- Disallow using generic functions as a field type name inside struct decl (fix #25452) (#25705)
- Warn on `@[deprecated_after]` used without a corresponding `@[deprecated]` attribute (#25712)
- Fix last stmt is fn call in or_expr (fix #25732) (#25739)
- Allow for `|mut x, y|expr` (fix #25734) (#25735)
- Allow using `a`, `b` and `it` as var names, when using the builtin array methods (fix #25729)
  (#25755)
- Disallow generic function to be exported (fix #25794) (#25806)
- Support `-d trace_parse` to ease diagnosing problems related to the order of parsing of .v files
  in modules
- Fix the language support for a nested anonymous C.struct (fix #25807) (#25789)
- Disallow untyped `chan` used as a fn parameter type (fix #25818) (#25854)
- Improve the unused import warning message (add fixing alternatives) (#25880)
- checker,parser,ast: make `type MyBuilder = strings.Builder` work (part 1); add `mod` fields to
  ast.SumTypeDecl and ast.AliasTypeDecl (#25943)
- Remove dead code in Parser.is_array_type/0 (#26080)
- Check invalid struct name in struct_init() (fix #26030) (#26093)
- Remove the support for the obsolete generic fn call syntax f<T>() (first deprecated in 2022/11)
  (#26126)
- Fix comptime for lock shared field (fix #26143) (#26146)
- checker,parser: add multifile gotodef support for -line-info (#26167)
- Optmize Parser.call_kind (#26196)

#### Compiler internals

- markused: fix markused struct heap (#25542)
- markused: fix array.prepend C code dependency (fix #25573) (#25582)
- markused: fix fn marked as used when variable and fn uses same name (fix #25649) (#25650)
- checker,transformer: add always true/false branch detection for the `if` and `match` constructs
  (#25674)
- v.util: measure more precisely how long a new tool recompilation lasts in launch_tool, when using
  `v -d trace_launch_tool self`
- transformer: fix struct init comparison turning into boolean (#25724)
- v.builder: support V_NO_RM_CLEANUP_FILES=1, to ease debugging of -usecache issues
- v.builder: make it easier to reproduce the exact specific stages of -usecache module compilation
  by logging the full CLI options for each
- v.builder: fix `.vsh` mode doing an implicit `import os`, now only for .vsh file itself (fix
  issue spotted in #25736) (#25745)
- v.builder: improve diagnostic information for a failed build_thirdparty_obj_file
- transformer: transform ArrayInit into a function call for C and native backends (part 1)
- builder,pref: add  `-file-list` support (implement feature #25707) (#25749)
- pref: for -usecache, set .parallel_cc = false and .no_parallel = true to make compilations more
  deterministic and ease CI diagnostics
- markused: fix missing builtin__memdup definition, when an option struct field is used (fix
  #25801) (#25802)
- transformer: move array logic to array.v
- v.builder: improve the error message for failing cgen; suggest `-g` and `-show-c-output`
- v.pref: fix GitHub download URL for the photonwrapper .so file (fix #25708) (#25831)
- v.pref: use `v download` for downloading the prebuilt `photonwrapper` shared library (#25849)
- markused: fix const as fn mark as used (fix #25888) (#25895)
- transformer: disable generic str_intp opt (fix #25896) (#25897)
- v.scanner: remove obsolete .is_crlf and .is_vh fields (#25918)
- v.scanner: use a named return for decode_XXX_escape_single methods, to reduce the generated C diff
  churn, during scanner code updates
- markused: add new auto_str() used funcs for bootstrap (#25938)
- v.builder: provide more detailed error message, on `msvc: failed to build a thirdparty object`,
  not just the failed command
- v.builder: improve formatting of the `failed to build a thirdparty object` message for msvc
- scanner: remove old generic check logic (fix #25959) (#25997)
- transformer: fix the setting of a generic flag for fixed array type with `-new-transformer` (
  #26009)
- transformer: add file/line info for fn with `expand_simple_interpolation` (#26135)
- transformer: add early return to avoid transform getting applied twice for a `for x < y {` body (
  #26153)
- markused: fix option none markused (fix #26147) (#26151)
- v.builder: enable gc back with msvc, build separate `.debug.obj` thirdparty files when -g is
  passed, to prevent linking issues (#26215)
- v.builder: support compiling asm .S files to .o files, mentioned in #flag directives (needed for
  #26185) (#26211)
- v.builder: fix compile asm file, followup of PR #26211 (#26227)

#### Standard library

- arrays: fix rotate_left() and rotate_right(), add test (#25539)
- encoding.base58: fix encoding, add test (#25538)
- x.crypto.chacha20poly1305: move up responsibility for allocs into higher caller (#25574)
- crypto.cipher: fix decryption in CBC mode, add test (#25584)
- os: use `@[noinline]` on os.create/1 to workaround a `-cc gcc -prod` panic (fix #25549)
- time: fix non-digit checks for parse_rfc3339() (#25597)
- gg: add explicit bounds checking for image caching methods in gg (fix #25590) (#25591)
- time: fix quarter calculation in custom_format() (#25608)
- rand: fix randomness in shuffle() (#25617)
- gg: destroy unused GPU resources before replacing cached images (#25615)
- encoding.binary: fix serialize skip struct shared fields (related to issue #25600) (#25613)
- x.crypto.chacha20poly1305: make implementation use fixed sized arrays more (#25627)
- builtin: make result string end with null in `u8(x).repeat(y)` (fix regression after #22100) (
  #25625)
- gg: fix address of const warnings for `v -experimental program_using_gg.v`
- builtin: add .hex() methods to the `rune` and `char` types too (#25635)
- datatypes: fix insert() and delete() for items in second half of DoubleLinkedList[T]{}, add test (
  #25647)
- builtin: use an explicit loop to determine min_common_indent in string.trim_indent/0 to reduce
  allocations and reduce the reasons for misfires of the closure detection heuristic
- vlib: use `defer(fn) {` syntax where appropriate (part 2 of #25639) (#25653)
- x.json2: fix decode_number not initializing value to zero (fix #25641) (#25675)
- crypto.hmac: optimize hmac.new, support calculations with a blocksize > 256 (#25686)
- math.unsigned: fix put_bytes(), add test (#25718)
- builtin: reset .len and .cap to 0 too, in the array.free() method (#25717)
- os: add pipe and stdio_capture support (implement #25714) (#25716)
- encoding.utf8.validate: fix validation, add test (#25748)
- crypto.blake2b,crypto.blake2s: add `@[direct_array_access]` to hot functions (#25750)
- strconv: fix handling of subnormal numbers like `'1.23e-308'.f64()` (fix #25751) (#25752)
- crypto.sha3: remove `import math` (just for int_max), to improve compilation time and complexity
  for code that uses sha3
- builtin: add declarations for C.GetCurrentThreadId(), C.gettid() and C.pthread_self()
- builtin: add pid: and tid: fields to the panic reports (part 2 of #25808) (#25809)
- gg: add doc comments for the FN** types (#25814)
- rand: add missing i8() utility function (#25819)
- builtin: fix C.SYSTEM_INFO (fix #25788) (#25823)
- builtin: support `-d no_getpid` and `-d no_gettid` for systems that lack proper process management
  APIs
- math: fix vec2,3,4 project not using the right formulas (fix #25811) (#25813)
- math.vec: swap u and v in the .project() method of Vec2,Vec3,Vec4 (#25841)
- crypto.cipher: fix xor_key_stream() for OFB mode, add test (#25844)
- encoding.binary: use unions for small speed increase and readability (#25867)
- math.complex: replace `==` with eq_epsilon() in equals() (#25873)
- crypto.cipher: fix xor_key_stream() for CTR mode, add test vector created with OpenSSL (#25866)
- os: enhance os.cp() to mimic Python's shutil.copy2() (#25893)
- io.util: use correct TempDirOptions parameter type name in temp_dir() (#25904)
- builtin,sync: eliminate calls to _us32_lt in new_map/6, and in the spinloops in
  Channel.try_push_priv, Channel.try_pop (#25912)
- rand: restore error margin in dist_test.v back to 0.05 (the updated seeds were found by @tankf33er
  in #25907)
- builtin: reduce the max size of string representations of integers (#25919)
- builtin: remove commented code, improve comments
- x.crypto.chacha20: fix deprecation warning during compilation of Cipher.rekey/2
- math.easing: fix in_out_expo(), add test (#25944)
- builtin: split builtin.v and builtin.c.v into smaller, and more focused .v files, to ease working
  on unrelated subsystems (#25965)
- transformer: fix `v -new-transformer vlib/strconv/atoi_test.v` (#26021)
- gg: add more documentation for color substraction (fix #21549) (#26023)
- toml: fix for single `\r` occurence in multi-line `"""` strings (`\r\n` is still allowed) (#26029)
- toml: remove workarounds + `TODO`s for fixed issue #9507 (#26037)
- x.json2: fix decode_number for u8 (fix #26027) (#26033)
- rand.wyrand: switch to using the original C._wymix() as a performance optimisation (#26051)
- strconv: fix float scientific notation (fix #26045) (#26046)
- x.json2: fix decoding of float values in scientific notation (fix #26043) (fix #26062) (#26060)
- builtin: add a declaration for C.memchr too (#26054)
- toml: add compliance up until official toml-lang/toml-test@c6a78f1 (#26067)
- builtin: fix some C fn parameter types (#26069)
- toml: add compliance to official toml-lang/toml-test@8bb8d9c (#26070)
- toml: remove special cases for `jq` normalization (#26092)
- toml: fix remaining valid `key/*` exceptions (#26125)
- builtin: make string.index_ public, to simplify code using a redundant
  `x := s.index(sub) or { -1 }` pattern (#26123)
- builtin: add declarations for C.memmem and C.mempcpy (#26129)
- builtin: speed up, fix and test impl_utf8_to_utf32 (#26109)
- toml: fix remaining valid `array/*` exception (#26138)
- toml: fix unicode decoding panic on invalid TOML `key/duplicate-keys-06.toml` (#26140)
- toml: allow `true` and `false` as keys when parsing root table (#26144)
- toml: allow dotted key lengths > 2 within nested arrays of arrays (#26145)
- flag: fix `v vet -W vlib/flag/` (fix remaining doc comments)
- x.json2: fix memory access error, when decoding string enum values (fix #26176) (fix #26179) (
  #26178)
- toml: fix invalid exception by erroring on duplicate keys in inline table (#26177)
- time: implement faster and simpler `push_http_header` (#26155)
- toml: fix remaining invalid exceptions for `table/*` (#26189)
- toml: reach 100% TOML v1.0.0 compliance with the official test suite (#26203)
- x.json2: remove workaround_cast(), add isize usize decode support (#26210)

#### Web

- net: fix cookie parsing when `;` is used (fix #25544) (#25561)
- veb: new fasthttp module with -d new_veb (multithreaded, epoll/kqueue): makes veb multithreaded
  and fixes frequent hangs
- veb: fix gzip middleware decode/encode (fix #20865) (fix #25753) (#25754)
- veb: gzip support for StaticHandler (fix #20859) (#25758)
- veb: support markdown content negotiation, compliant with https://llmstxt.org/ (#25782)
- fasthttp: move kqueue related code to a separate file
- veb: add zstd compression support (#25816)
- veb: remove println('send_file ct=...') leftover (#25834)
- ci: reduce false positives for veb_should_listen_on_both_ipv4_and_ipv6_by_default_test.v by
  retrying it 3 times (since sometimes binding to the port it listens to fails)
- veb: add an early startup panic error message, when the result type of route handler methods *is
  not* `veb.Result` (fix #25970) (#25973)
- net.mbedtls: make errors more verbose, to ease remote diagnosis of issues
- net.openssl: make errors more verbose, to ease remote diagnosis of issues
- veb: improve the before_request documentation
- veb: add method.location too, to the invalid return type error, to ease diagnosing problems while
  prototyping
- wasm: fix const reference another const (fix #25722) (#26010)
- fasthttp: fixes and improvements (#25906)
- wasm: export pub fns in main module when targeting wasi (#26041)
- net.http: use error_with_code in download_file() (fix #26056) (#26057)
- net.http,veb: fix detection of the headers/body boundary in parse_request_head_str (fix #26091) (
  #26112)
- fasthttp: expand http request parser (related to #26091 part1) (#26104)
- net.ftp: fix get() command conversation, add test (fix #18858) (#26194)
- x.sessions: verify HMAC signatures when extracting sessions IDs from cookies (#26199)
- net.http: fix a panic in parse_multipart_form, for small/incomplete form data (fix #26204)
- net.http: support keep-alive connections in server (fix #26136) (#26218)

#### ORM

- Mark orm_where_in_test.v to be skipped in the sanitize-memory-clang job
- Fix fkey insert as assigment expr (fix #25568) (#25575)
- Fix double fkey insert and update (fix #25593) (#25606)
- Add index attr support (#25604)
- Fix autofree detection for is_or with block style (fix #25969) (#26089)
- Allow multiple set() in one update() call (fix #26116) (#26117)
- Add check for invalid index field name (#26142)
- Supoprt DISTINCT keyword (#26163)

#### Database drivers

- db.sqlite: fix orm f32 field retrieval for sqlite (fix #25583) (#25592)
- db.pg: support returning `Result` type with column names (#25737)
- db.sqlite: allow for
  `mut db := sqlite.connect_full(":memory:", [.readwrite, .create, .fullmutex], "")!` defaulting to
  unix/win32 depending on the platform
- db.pg: support LISTEN/NOTIFY (implement feature #23983) (#26133)
- db.pg: fix `v check-md vlib/db/pg/README.md`
- Revert "db.sqlite: support calling exec_param_many with [][]string or []string (it now accepts a
  sumtype of both) (#26100)"
- Reapply "db.sqlite: support calling exec_param_many with [][]string or []string (it now accepts a
  sumtype of both) (#26100)"

#### Native backend

- Fixed array, `-new-transformer` dynamic array (#25817)
- Add `$if trace_native_todos ? {` to reduce noise in `v test-all`

#### C backend

- Fix resolution type Map[string]T when T is AliasToMap (fix #25494) (#25510)
- Fix markused for option generic param (fix #25501) (#25525)
- Fix empty struct initializer for clang (fix #25467) (#25526)
- Fix match codegen for option match case (fix #25533) (#25537)
- Fix codegen for alias for array fixed initialization (fix #25512) (#25540)
- Ensure option none/ok state is also compared (#25532)
- Fix match codegen for option expr on case (fix #25545) (#25553)
- Add `-no-closures` option to detect closure usage earlier (for emscripten or for less well
  supported platforms) (#25565)
- Create ctemp before lockexpr gen (fix #25576) (#25612)
- Fix if expr with condition that requires temporary variable (fix #19584) (fix #23903) (#25621)
- Fix multi return of a fixed array (fix #25626) (#25628)
- Fix generic multiple indirections on print (fix #22793) (#25633)
- Fix `fn (d Struct) a[T]() T { return d }` when T is a sumtype (#25644)
- Minimize code generated for asserts (generate the common parts for the pass/fail case once) (
  #25642)
- Handle pointers in json map decode/encode (fix #25632) (#25646)
- Fix `defer` stmts with `if` exprs and `or` blocks that return a value (#25651)
- Fix infix expr ComptimeSelector type (fix #25659) (#25662)
- Fix passing sumtype child to generic function taking sumtype parent (fix #25660) (#25664)
- Fix multi generics fn name (fix #23886) (#25673)
- Fix `defer` generation within comptime `$if`/`$match`/`$for` (#25677)
- Fix codegen for if comptime and array fixed (fix #25691) (#25697)
- Correct function definitions for callbacks in imported modules (fix #25700) (#25719)
- Improve codegen for array fixed init for g++ compiler (fix #25723) (#25725)
- Fix codegen for operator overload method_name on alias to builtin types (fix #25709) (#25726)
- Fix missing cast if fixed array is surrounded in brackets (fix #25629) (#25741)
- Fix comptime for types not being recognized with maps correctly (fix #25742) (#25743)
- Fix dump(ptr_to_fixed_array_value) - it now returns the argument directly (thanks @tankf33der) (
  #25764)
- Cast member variables to correct types in comptime $for (fix #25771) (#25773)
- Include `ast.ComptimeSelector` in fixed array checks (fix #25767) (#25777)
- Checker,cgen,type_resolver: prevent stale type cast on comptime `$for`, handle in dumpexpr (fix
  #25781) (#25784)
- Reduce the nested expr level complexity of Gen.ident
- Fix tcc __attribute__, fix os.notify (followup to #25779) (#25804)
- Ensure array of string is not cloned with depth 0 (fix #25783) (#25793)
- Support `-d trace_check` and `-d trace_cgen` to help diagnose checker and cgen ordering issues
- Support `-d trace_cgen_fn_decl` and `-d trace_cgen_gen_fn_decl` too
- Show the v_gettid() hex with `-d trace_cgen_fn_decl` and `-d trace_cgen_gen_fn_decl`
- Use variadic_count == 1 when passing variadic to call of same array type (fix #25827) (#25837)
- Fix nested or in assign decl (fix #25864) (#25865)
- Fix variadic on translated (fix #25862) (#25876)
- Allow @[cinit] for const variables (#25881)
- Fallback to field type when default_expr_typ is 0 (fix #25891) (#25903)
- Fix map value init with array fixed const (fix #25887) (#25902)
- Fix cast type changed before last stmt in `stmts_with_tmp_var` (#25915)
- Update wyhash to version 4.2 (#25907)
- Use final_sym for elem_sym in index_of_array (fix #25960) (#25961)
- Fix variadic call on sumtype with array of itself (fix #25898) (#25964)
- Correct T{} init for []Type aliases (fix #25962) (#25963)
- Fix array init with fixed array from return call (fix #25954) (#25971)
- Fix fntype unwrap on ifguard (fix #25911) (#25914)
- Add a source .location field to `$for method in Type.methods {` (#25976)
- Fix iterator on alias to fn ptr (fix #25911) (#25978)
- Fix shared int string intp (fix #25984) (#25989)
- Allow init shared field with default value (fix #25990) (#25991)
- Allow init of struct from struct with array of optional values (fix #26000) (#26005)
- Fix default value in if/else or block (fix #26002) (#26020)
- Fix fnptr indirections declaration (fix #25940) (#25987)
- Fix bool cast from value (fix #26028) (#26031)
- Fix cast() generic type bug (fix #26065) (#26066)
- Fix fn_var_signature() support nr_muls (fix #26049) (#26075)
- Fix cast_expr() for alias (fix #26076) (#26079)
- Handle CallExpr in dumpexpr (fix #26084) (#26087)
- Clean code in return stmt (fix #25968) (#26118)
- Fix cast to array (fix #26099) (#26102)
- Fix fn_var_signature() allow option type (fix #26088) (#26120)
- Fix scoped struct array fixed generation (fix #26111) (#26114)
- Fix option array init with non option values (fix #26148) (#26170)
- Fix heap fixed array assign (fix #26149) (#26169)
- Fix stack overflow for `@[heap]` structs with large fixed arrays (fix #22690) (#26183)
- Fix print interface when arg0 is function call (fix #26184) (#26188)
- Checker,table,cgen: fix generic interface confusion (fix #25478) (#26181)

#### vfmt

- Force conversion of []Type{init: it} -> []Type{init: index} (#26201)

#### Tools

- ci: run `v doc` with VJOBS=1 on the CI, to make remote diagnosing of failures easier
- Remove unused `sw := time.new_stopwatch()` call
- Add support for VTEST_SHOW_CMD=1 in `v test .` too
- ci: use VJOBS=1 for the `v test cmd/tools/vdoc` step too, to ease diagnosing remote CI failures
- ci: bump cross-platform-actions/action from 0.29.0 to 0.30.0 (#25666)
- Fix showing the *failed* compilation output with `v -silent test .`
- ci: bump all `timeout-minutes: 15` to `timeout-minutes: 20` to reduce false positives due to
  network timeouts (mostly for the Termux job)
- Note about `v help check-md` when `v check-md .` fails
- ci: skip invalid_utf8_string.vv in compiler_errors_test.v for msvc
- ci: reduce annotation noise, remove dead code
- ci: skip the multistage v->v2->v3 -usecache checks for now (reduce false positives on the CI for
  unrelated PRs, until the root cause is fixed)
- ci: add new job `sanitize-address-clang-without-gc` that passes `-gc none` through VFLAGS (#25780)
- Support
  ```
  VTEST_SHOW_LONGEST_BY_RUNTIME=5 \
  VTEST_SHOW_LONGEST_BY_COMPTIME=5 \
  VTEST_SHOW_LONGEST_BY_TOTALTIME=5 \
  v test .
  ```
- Print total time at the *end* of the `v test-all` output to ease visual comparisons in separate
  shells, without scrolling
- Use unbuffer_stdout in TestSession.test, to ensure consistent output on the CI jobs
- v.builder: remove the obsolete check for V_NO_C_ERROR_INFO (VQUIET=1 replaced it in 2023); add
  VQUIET to the `-q` description
- Make `v search` failures easier to diagnose (on the CI)
- Support `v download -o some/folder/local.toml TOML_URL`, in addition to --target-folder
- Add `--sha3-256` support for checksumming the content that `v download` saves
- Add a watchdog timer in test_if_v_test_system_works.v to speedup the failure of stuck CI jobs
- Use local `vtest build:` tags to eliminate the need for the skip_fsanitize_too_slow list in
  vtest-self.v
- ci,vpm: make dependency_test.v more robust, and easier to diagnose remotely
- ci: set VTMP too in set_test_env/1, to avoid cloning conflicts during parallel test executions
- v.builder: do not produce `If the code is in a folder with multiple .v files` for temp V REPL
  files, to improve messages for `'asdas'.starts_wiz('xyz')`
- Add a `-new-transformer` task to `v test-all`. Remove `-skip-unused` flags (it is the default
  for ~1 year).
- Improve development experience for `v -W -silent test-self vlib` (especially on CIs); *always*
  show compilation errors for failures
- Support `VTEST_KEEP_SESSION=1 ./v test vlib/math`
- vet: use new annotation syntax ([] -> @[]) (#26026)
- ci: bump cross-platform-actions/action from 0.31.0 to 0.32.0 (#26074)
- Make the `is_sqlite3_present` check more robust (work with the system packaged sqlite library
  again too)

#### Operating System support

- ci: fix gcc-windows -std=c99 (#25534)
- os: add windows stdin_write() support (#25546)
- ci: use `macos-14` instead of `macos-13` (the older runner is being deprecated) (#25670)
- v.builder: fix json-errors with a windows path separator (#25680)
- ci: fix unsetting of VFLAGS in `v run ci/linux_ci.vsh v_self_compilation_usecache_clang`
- ci: stop unsetting VFLAGS completely in ci/linux_ci.vsh and ci/macos_ci.vsh
- builtin,os: fix windows execute ANSI encoding result, make msvc error messages readable in a
  Chinese locale (fix #25727) (#25736)
- db.sqlite: update windows version to https://sqlite.org/2025/sqlite-amalgamation-3510000.zip (
  #25766)
- os.notify: fix struct epoll_event alignment on ARM64/Linux (fix #25778) (#25779)
- fasthttp: Linux/epoll support
- math: reduce the nested level of expressions, to reduce the chances of stack overflows on windows
- net.http,ci,db.sqlite: rewrite .github/workflows/windows-install-sqlite.bat in .vsh, fix vschannel
  on windows downloading content > 32KB (#25792)
- v.builder: bump the default stack size for executables, when compiling with msvc on windows, to
  32MB (#25824)
- ci: reduce the chances of false positives due to hangs of use_net_and_net_unix_together_test.v on
  windows
- doc: add subsections about using SQLite on windows and about installing the self contained
  `sqlite` module.
- v.builder: switch to using `-std=c99`, instead of `-std=gnu99` to avoid name colisions with C
  `linux` macros defined by gcc/clang (#25848)
- gg: set more sensible and user friendly defaults for the width, height and the title of new
  windows
- thirdparty: update thirdparty-openbsd-amd64_tcc.sh (#25945)
- ci: install plain gcc on the OpenBSD jobs
- ci: use `gcc` as the name of the compiler instead of `egcc` on OpenBSD
- ci: remove the gcc-openbsd job, until OpenBSD people fix their broken conventions on 7.8
- ci: run `v -W -silent test-self vlib` on linux, so deprecations/warnings introduced in PRs, can
  fail (and be fixed) earlier (#25955)
- ci: use VTEST_SHOW_LONGEST_BY_* vars on OpenBSD (#25958)
- ci: update to use FreeBSD version 15.0 (#25985)
- crypto.ecdsa: update to test and use OpenSSL 3.5 on OpenBSD (#25995)
- x.crypto.slhdsa: add support on OpenBSD using OpenSSL 3.5 (#25996)
- ci: reduce failure rate for the gcc-windows job, in test_if_v_test_system_works.v
- ci: skip use_net_and_net_unix_together_test.v on gcc-windows (many weird timeouts on unrelated
  PRs)
- db.sqlite: fix exec_param_many on linux for the case of a [][]string parameter
- v.util: add `-d max_suggestions_limit=140` for v itself, to improve handling of large .v files
  with many thousands of lines on windows
- v.util: bump max_suggestions_limit to 200, to account for windows
- ci: extract windows_ci_msvc.yml from windows_ci.yml to enable finer grained workflow/job control
- ci: extract and split windows_ci_tcc.yml and windows_ci_gcc.yml from windows_ci.yml for improved
  job control

#### Examples

- Handle closing of the window in the event manager in examples/viewer (#25522)
- ci: add a report-wrong-examples-in-doc-comments job, that runs
  `./v doc -check-examples -f none vlib/` (#25554)
- Make reproduction of failed examples easier (make sure that all the checked sources have an ending
  \n)
- Use math.vec in path_tracing.v and in vyper.v
- Support `v -d trace_execution run examples/brainvuck.v mandlebrot.bf`
- ci: do not use `-silent` for the `v build-examples` task on windows, to make it easier to diagnose
  recent gcc-windows timeouts
- doc: add an example for reading from a non empty buffered channel, after closing it
- Fix and improve vanilla_http_server (#25905)
- ci: remove `-silent` from the macos build_examples task too, to make remote diagnosing of CI
  timeouts easier
- Add optional `update_fn: fn (dt f32, ctx &gg.Context)` to gg.Context and gg.Config . Pass
  consistently the current GG context to *all* callback functions, instead of nil.
- Add expanding_rect.v (modeled after the example from https://love2d.org/wiki/love), add generic
  helpers gg.frgb/3 gg.frgba/4
- tools,examples,veb: fix `v -d trace_before_request run examples/veb/veb_example.v` after feedback
  from https://youtu.be/IuE6Bo1klK0?t=2100
- Move flag/ .v files 1 level up, to prevent module lookup confusion for unrelated examples
- Add a Lorem Ipsum Generator (#26036)
- examples,net.ftp,v.builder: remove remaining matches of
  `rg --multiline --multiline-dotall "continue\n\t+\}\n\t+\}\n\t+return" -B3 -A3 `
- Update lorem.v with a Markov algorithm for better text generation (#26085)
- fasthttp: fix the correctness of the minimal server example, when tested with curl (#26072)
- v.gen.native: fix `v -os macos -experimental -b native -o hw.macos examples/hello_world.v` on
  linux
- tutorials: remove newline in the example for c2v's cc compilation to `doomv` (#26200)
- Make all the labels fit in the default window size header in minesweeper.v

## V 0.4.12

*19 Sep 2025*

#### Improvements in the language

- json2: replace encoder with a new implementation. It's 70% faster than the old json2, and 110%
  faster than json that is based on cJSON (#25224)
- Virtual C consts with custom types (const C.MY_CONST u8)
- Support `-div-by-zero-is-zero`, which allows for `x / 0 == 0` and `x % 0 == x`, avoiding division
  by zero traps/panics (#24981)
- Limit -div-by-zero-is-zero influence to just the integer types (for f32 and f64, / produces a +inf
  or -inf value, and the program continues to run)
- VLS mode for the language server in pure V
- Add support for `@OS`, `@CCOMPILER` `@BACKEND` and `@PLATFORM` (#25174)

#### Breaking changes

- Deprecate `gx` and replace all occurences with `gg` (which now contains all the functionality of
  `gx`) (#24966)

#### Checker improvements/fixes

- Fix `sizeof(T)` usage in generic struct (fix #24806) (#24808)
- Add `$if sizeof(T) == int_literal {` support (#24831)
- Improve virtual C consts
- Markused,checker: fix hello world size after the introduction of `builtin.closure` in 2d87ac4 (
  #24989)
- Remove dump() dependency from ComptimeFor (#25000)
- Cleanup - remove unused c.using_new_err_struct (#25036)
- Cleanup `err` removal (#25043)
- Add comptime support for s390x, ppc64le and loongarch64 platforms (#25048)
- Allow for `v -is_o -o x mm.v`, where `mm.v` starts with `module abc` (i.e. not just `module main`)
- Fix calls with result propagation, using other consts, in const declaration expressions (fix
  #21609) (#25060)
- Fix array init with interface (fix #24255) (#25073)
- Fix missing map float key duplicated checking (fix #25098) (#25117)
- Fix missing check for struct generic init from call (fix #25084) (#25119)
- Fix missing check for empty array to generic param (fix #25056) (#25118)
- Rewrite comptime_if_cond() to support comptime if cond evaluate (fix #24938) (fix #25099) (#25122)
- Add error for struct not init (fix #24893) (#25134)
- Fix sql insert expr propagate result (fix #24833) (#25136)
- Fix checking return type call disregarding unwrapping (fix #25140) (#25143)
- Ensure the defer behavior matches that of cgen (fix #25148) (#25146)
- Nil check for c.table.cur_fn in gen_branch_context_string() (fix #25170) (#25171)
- Relax the "unreachable code after a @[noreturn] call" error to a warning to reduce prototyping
  friction (#25173)
- Fix multi return arg passing checking (fix #25167) (fix #25180) (#25177)
- Use keywords matcher trie for imported symbol presence checks, instead of
  `x in p.imported_symbol` (#25201)
- Fix iteration over mutable option (fix #24860) (#25199)
- Add `T.typ` and `T.unaliased_typ` checking to `$match` (fix #25200) (#25202)
- Add more checks for map.delete (fix #25204) (#25205)
- Fix static init var (fix #25203) (#25209)
- Add top level comptime support for `$match @OS {` too (#25222)
- Comptime match only eval true branch (fix #25223) (#25225)
- Fix multi return var passing to fn arg (potential fix for #24870) (#25250)
- Prevent usage of imported module name prefix as identifier names, to avoid cgen collisions (
  #25280)
- Disallow duplicate export names (fix #25301) (#25302)
- Reduce the verboseness of `unsupported size ... for global` messages, for
  `v -b native examples/hello_world.v`

#### Parser improvements

- Split parser methods to files based on topic (#24786)
- Fix arch loongarch64 comptime support (fix #24906) (#24907)
- Fix const error
- pref,parser: implement support for `-force-bounds-checking` to enable easier testing of functions
  tagged with `@[direct_array_access]` (essentially turning off that flag)
- Allow keyword as struct param key on fn call (fix #24957) (#24958)
- Fix syntax error for `for c in [othermod.Struct{field: 255}] {` (fix #24943) (#24978)
- Reduce calls to util.contains_capital
- Fix overriding of fn names in `-translated` mode (fix #25024) (#25061)
- Fix asm modifier parsing (allow for `=r, =&r, +r, +&r,=m,=rm,=@ccl, =*r`) (fix #25070) (#25072)
- Allow using aliased types in interface method implementations (provide backwards compatibility to
  `ui`, during the migration of code from `gx` to `gg`) (#25106)
- Fix interface method declaration with fixed array return type (fix #25137) (#25145)
- Prepare for eliminating a warning for `v -cross -o vc/v.c cmd/v` (part 1) (reduce CI annotation
  noise)
- Add duplicate import symbol detect (fix #25185) (#25187)
- vfmt,parser: move mark used from vfmt to parser (#25190)
- v.ast: add a `mod` field to ast.FnTypeDecl too

#### Compiler internals

- scanner: fix multi-level string interpolation in if/match branch (#24805)
- markused: fix mark for array init from sumtype (fix #24887) (#24889)
- markused: whitelist `_option_none` too (fix #24862) (#24885)
- markused: remove `@[markused]` from option and result fns (#24900)
- markused: skip unused symbols, dump fns and generic specialization (fix #24921) (fix #24927) (
  #24924)
- parser,markused: support `@[markused]` for interface declarations too (#24963)
- markused: fix interface fields and chan usage (fix #24961) (#24962)
- v.builder: add a clearer error message for `v -shared run empty.v` (issue found by Felipe Pena)
- markused: use eprintln for `PANIC DEPS` too (for consistency and easier redirection for the whole
  trace)
- v.util: add support for setting VUTIL_RETRY_MAX_COUNT=1 to ease the workflow for developing
  backends
- markused: improve the tracking of used closures (#25009)
- markused: improve array resources tracking + remove all_fns loop for orm (#25007)
- markused: fix generic map index (fix #25012) (#25022)
- markused: improve array tracking (range, gated) (#25023)
- markused: fix option tracking on sumtype (fix #25025) (#25028)
- markused: fix thread type mark by go/spawn expr (fix #25049) (#25054)
- scanner: refactor string interpolation (fix #24198) (#25053)
- markused: fix array append c code dependency (fix #25057) (#25058)
- markused: fix option array element (fix #23089) (#25179)
- markused: fix option map value (fix #25186) (#25188)
- parser,fmt,markused: add top level comptime `$if` support (enable
  `$if platform { import module struct Abc {} }`) (#25216)
- v.builder: add -DNO_DEBUGGING in addition to -DNDEBUG, when compiling with -prod
- v.builder: support `-d trace_type_symbols_after_checker`
- scanner: uncomment working rune test  (#25305)
- v.util: fix handling of "start \u005c${...} end" in cgen (fix #25304) (#25306)
- markused: fix marking of mutable generic method calls (fix #25312) (#25314)

#### Standard library

- x.crypto: initial addition of curve25519 module (#24748)
- thirdparty: add NDEBUG check before glGetErrorCode if-statement in sokol_gfx.h (#24754)
- math.big: remove unnecessary code from / and % (the same is done in div_mod, which they call) (
  #24766)
- builtin: add a rune iterator method to strings, allowing `for for i, r in s.runes_iterator() {`
  without first allocating an array for all the runes (#24769)
- builtin: support `-d builtin_free_nop` to help diagnose problems with too early manual free()
  calls
- builtin: use s.runes_iterator() in trim_runes/2 to avoid needless allocation
- builtin: add string.expand_tabs() (#24781)
- os: do not resolve symlinks in os.find_abs_path_of_executable/1 (fix #24759) (#24761)
- os: improve documentation (#24790)
- gg: allow for `-d gg_memory_trace_frame` to be used in combination with
  `-prealloc -d prealloc_dump`
- sync: add SpinLock (#24788)
- os: fix documentation for environ function (#24796)
- sync: fix documentation for new_spin_lock function (#24795)
- sync: add implementation for WaitGroup.go/1, add test (#24797)
- sync: improve documentation (#24799)
- sync: fix spin lock, add destroy() and try_lock(), add valgrind annotate support (#24798)
- os: add os.write_bytes/2 as a complement to os.read_bytes/1, add test
- sync: use SpinLock for channel (fix #24680) (#24802)
- crypto: fix ambiguous expressions in DES implementation (#24814)
- sync: use an atomic counter in test_waitgroup_go in waitgroup_test.v
- datatypes: add lockfree version of counter and ringbuffer (#24839)
- sync: add thread local storage (TLS) support (#24849)
- math.unsigned: fix rotate_left() for uint256, add test (#24872)
- math.unsigned: replace untested comments for uint256 public APIs (#24873)
- log: use `@[noinline]` for level_from_tag/1 and target_from_label/1 to avoid triggering panics for
  programs using `log`, compiled with -prod and -cc gcc>10 (fix #24874)
- math.big: fix toom-cook 3-way multiplication (#24888)
- runtime: add used_memory() (#24897)
- runtime: add note for the availability of the used_memory implementation (#24913)
- os: remove commented code in home_dir() function (#24929)
- math.big: fix the order of calculations in mod_pow() to improve performance (#24935)
- math.big: add shrink zeros to karatsuba and toom-cook (#24937)
- math.big: fix big_mod_pow() (#24939)
- os,runtime: move some C struct and fn def to `builtin` (#24942)
- math.big: fix validate_string and integer_from_regular_string (check for characters.len > 0,
  before accessing characters[0])
- builtin: prepare for adding a `-force-bounds-checking` option
- strconv: fix bounds check bug, discovered by the equivalent of
  `./v -g -force-bounds-checking test vlib/toml/` (thanks to tankf33der)
- builtin: fix OOB bugs in s.is_bin, s.is_oct, s.is_hex, discovered through
  `./v -force-bounds-checking test vlib/builtin/`
- regex: fix OOB bug discovered through `./v -g -force-bounds-checking vlib/regex/` (fix by
  @penguindark) (#24960)
- time: fix custom_format panic (fix #24977) (#24987)
- time: fix more panics in the supported specifiers in Time.custom_format/1 (#24988)
- vlib: add `archive.tar` module to enable reading of .tar ang .tar.gz files (#24995)
- builtin: fix warnings for `./v doc -m -f html vlib/builtin/`
- sokol.gfx: set the missed array_count field too in the `set_vert_uniform` and
  `set_frag_uniform` APIs (#25019)
- builtin: fix `assert "ä ö å æ ã ø ô é ë".title() == "Ä Ö Å Æ Ã Ø Ô É Ë"`
  (fix #25017) (#25026)
- Apply `@[markused]` to builtin_init, remove its heuristic from markused.v
- gg: improve drawing effect and logic of draw_rounded_rect_empty (#25062)
- math.bits: add asm implementations for some 64 bit ops (#25020)
- vls: autocomplete for module functions: e.g. `os. ...`
- math.big: move from u32 to u60 digits (#25018)
- os: simplify file.c.v using cross platform f.seek/2 calls, add EINTR handling to
  f.write_full_buffer/2 (fix #25107) (#25110)
- builtin: add arr.pop_left() func (#25133)
- math.big: refactor add_digit_array() (#25138)
- math.big: optimize add_digit_array() (#25139)
- math.big: optimize subtract_digit_array() (#25142)
- strconv: produce a maximum of 8 digits after the `.` for f32.str() (fix #25141) (#25144)
- math.big: restore and refactor str() and integer_from_string() (#25154)
- os: remove `unknown host OS` panic from os.get_host_os()
- flag: fix tail/single bool flag error condition logic in `flag_to.v` (fix #25166) (#25172)
- flag: improve the fix for #25166 tail/single bool flag error in `flag_to.v` (#25189)
- readline: fix wide char display width for Chinese characters (fix #25219) (#25220)
- repl: fix handling of lines with comments like `math.pi // comment` (fix #25229)
- time: always return utc() timezone for Time.unix/0 (fix #17784) (#25233)
- builtin: fix C prefix for proc_pidpath() (#25239)
- math.big: replace division with Knuth, improve performance (#25242)
- time: move the nanosecond comparison before the rest in the Time == Time implementation
- builtin: add a temporary ctovstring_impl/1 API to enable `ui` to compile cleanly for PR#25264,
  part 1
- json2: replace encoder with new implementation (#25224)
- json2: improve enum decoding; fix handling of required fields at the end of a json string (#25289)
- json2: improve checker with better EOF detection (#25075)
- json2: prepare for moving into json2 (#25039)
- json2: fix remaining json2 discrepancies (#25029)
- json2: support custom decoders (#25021)
- json2: fix number decoding and improve errors (#25015)
- json2: add support for decoding utf-16 surrogates, produced by some JSON encoder implementations (
  Python, Java, C#) (#25193)

- x.crypto: add a new `ascon` cryptographic module, based
  on https://doi.org/10.6028/NIST.SP.800-232 (Lightweight Cryptography Standards for Constrained
  Devices) (#25260)
- x.crypto.ascon: improve the core of Ascon permutation routine (#25278)
- x.crypto.ascon: improve single-shot functions of ascon hashing variant; add benchmark (#25282)
- x.crypto.chacha20: improves the internals of chacha20, add a bench (#25311)

### V interpreter

- Add comptime-if support (#24919)
- Reset return value after const eval and fix if-expr (#24955)
- Add more infix op support; fix early func return (#24965)
- Fix if-else; add infix op; fix func calls (#24972)

#### Web

- picoev: fix documentation (#24811)
- veb: fix `app.text()` -> `ctx.text()` in `README.md`
- net.http: fix panic in parse_multipart_form for invalid boundary (fix #24974) (#24976)
- net.http: remove debug println statement from post_multipart_form (#25030)
- net.http: reduce the false positives on the CI for server_test.v, let
  test_host_header_sent_to_server return early, when the server can not start
- net: improve tracing output for `-d trace_tcp`; move `error_code()` calls right after the
  corresponding C APIs (errno is a global that should be read immediately to be valid)
- veb: fix a spurious error with Chromium, for POST requests, split into 2 parts, 1st with only http
  headers, without body (fix #25191) (#25195)
- net.http: Use a full url when using a proxy, instead of only the path (#25228)
- net.http.file: allow for serving requests to static files with cache busting suffixes like
  `/dist/littlejs.js?1117`
- veb: fix generic field access from alias (fix #25215) (#25246)
- ci: change url to http://archive.ubuntu.com in .github/workflows/disable_azure_mirror.sh

#### ORM

- Support lowercase operators `like`, `in`, `not in` etc (fix #25032) (#25035)
- Fix sub_structs (fix #25104) (#25105)

#### Database drivers

- db: modify mysql/pg/sqlite interface for pool working (#24780)
- db.sqlite: fix get_text trimming data after (including) first 0 character (#25040)

#### Native backend

- Add comptime cpu archs support (#24956)
- Add support for (elf) globals  (#25016)
- Improve consts, support more assigns (#25277)
- Structs multi_assign and multi_return (#25281)
- Support more assign ops, reduce code duplication (#25283)
- Begin array support, `a := []Type{len: x, cap: y}` and `a[i]` read/write (#25299)

#### C backend

- Only run freestanding_module_import on amd64 (#24763)
- Fix sumtype option unwrapping (fix #24746) (#24770)
- Protect against unlimited recursion in type_default_impl, by converting to a verror/1 call instead
- Fix `static` and `volatile` var deref (fix #24778) (fix #24779) (#24807)
- Fix codegen for interface method closure get (fix #24810) (#24818)
- Fix codegen for multi return assignment with option type (fix #24812) (#24817)
- Fix if codegen when func parameter is option type (fix #24813) (#24816)
- Skip `struct none {` in cgen, if `none` is not used by V code reachable from `fn main() {` (
  #24824)
- Skip `struct map {` and related type declarations, when no V maps are used (#24826)
- Fix anon struct encode (fix #24836) (#24852)
- Fix json decode option alias (fix #24843) (#24853)
- Fix const indexexpr dep (fix #24850) (#24851)
- Fix codegen for generic interface with multi return generic type (fix #24838) (#24858)
- Fix anon struct init passing (fix #24879) (#24884)
- Allow alias to map `type Dict = map[string]string` (fix #24878) (#24883)
- Builtin,cgen,markused: add struct @[aligned] support for structs allocated on the heap too (
  #24886)
- Add a `__closure_init` call for sokol/gg programs on android as well (#24892)
- Allow alias types to be iterated if parent type has `next` method (fix #24890) (#24894)
- Use alias `next` method if defined in `for x in iterator {` (#24905)
- Fix const fixed array with type alias (fix #24936) (#24946)
- Fix callback codegen on generic struct resolution (fix #24947) (#24948)
- Move sort fn after interface definitions(fix #24465) (#24967)
- Fix struct field init within fn without result type (fix #24970) (#24973)
- Move closure C code to V code under vlib/builtin/closure/ (#24912)
- Parser,ast,checker,cgen: use enum comparisons instead of string ones on
  ast.ComptimeCall.method_name (#25003)
- Fix generic key's type with `in` operation (fix #24983) (#25011)
- Remove unused enum declarations too (#25033)
- Parser,checker,cgen: remove unused `err` declaration or `or { }` blocks (#25034)
- Add a test for builtin_init being present (part 2 of 4a6941a)
- Fix closures on s390x, ppc64le, loongarch64 platforms, add test to s390x CI (#25047)
- Fix anon fn checking adding unresolved generic type on codegen (fix #25050) (#25055)
- Fix building on Termux after fa904c4
- Use `#if defined __BIONIC_AVAILABILITY_GUARD && ...` to be compatible with more Termux versions
- Fix asm stmt separators (#25067)
- Fix translated file fixed-array assignment (#25080)
- Fix codegen for passing int from selector to voidptr expect arg (fix #25081) (#25083)
- Fix codegen for option void fn return block unwrap (fix #25074) (#25082)
- Fix alias to sumtype cast initialization (fix #25086) (#25091)
- Allow alias sumtype smartcasting (fix #25085) (#25096)
- Fix codegen for generic struct field array option (fix #25093) (#25097)
- Fix mutable sumtype (fix #25108) (#25111)
- Fix generic return assign to ComptimeSelector (fix #25125) (#25131)
- Fix address of call with `cast(&(arr.last() as Type))` (fix #23528) (#25132)
- Fix eq for anon C structs (#25152)
- Fix generated str method for enums that have C values (use ifs, instead of switch) (fix #25135) (
  #25157)
- Fix autofree with option array (fix #25124) (#25149)
- Fix assigning fn address (fix #24537) (#25158)
- Fix veb alias type identification and generic CastExpr (fix #24895) (#25155)
- Revert "checker,cgen: evaluate comptime `$if` results in checker *only* (fix #25123) (fix
  #25156) (#25150)"
- Evaluate comptime if results in checker only (with fixed -cross compilation) (#25162)
- Fix generic_fn_name generating incorrect names for C structs (#25164)
- Add comptime match support (#25165)
- Fix resolving generic interface field from generic struct (fix #23556) (#25182)
- Fix autofree used vars on return (fix #25196) (#25198)
- Fix hash stmt code generation (fix #25184) (#25207)
- Expose is_embed in FieldData (#25232)
- Fix alias enum used in comptime `$for` (fix #25211) (#25212)
- Ensure variable names do not conflict with builtin methods (fix #25063) (#25178)"
- Add `@[reused]` attribute to mark methods, reusing the receiver memory on return (needed for
  autofree) (fix #25221) (#25235)
- Fix gen_struct_equality_fn null pointer crash (fix #25237) (#25231)
- Allow generic alias enum comptime (fix #25249) (#25251)
- Fix big IntegerLiteral LL postfix (fix #25269) (#25275)
- Prefix `builtin` APIs with `builtin__` (#25264)
- Fix fixed-array const initializer (fix #25291) (#25293)
- Fix generic cast to sumtype of empty struct (fix #25263) (#25290)
- Fix option variadic arg passing (fix #25261) (#25273)
- Support for 64bit int 1 (#25236)
- Cgen,parser,markused: add export const support (fix #25300) (#25303)
- Fix i64 enum as a map key, when the enum values are too small (fix #25294) (#25310)

#### JavaScript backend

- Simplify comptime if; catch up with cgen (fix #25295) (#25313)

#### vfmt

- Fix `if x := g() { x } else { return }` adding newline after `return` (fix #24908) (#24945)
- Fix eating the attribute from `@[deprecated] pub type Alias = int` (fix #24968), workaround
  -usecache bug (#24969)
- Fix call expr with single line comment in or expr (fix #24659) (#25159)
- Fix comment line number in file with crlf line separator (fix #23524) (#25163)
- Add support for 64bit int with `-new_int` (part 2) (#25298)

#### Tools

- v.vmod,tools: support a repo_branch property in v.mod files, in addition to the existing repo_url
  property, to allow for backlinks to repos that use `main` instead of `master` as their core branch
- Make the output of `v should-compile-all` more immediately useful in CI jobs (turn off stdout
  buffering)
- Add support for `// vtest vflags: -w` in `_test.v` files, to allow `v -W test .` later, for files,
  that have known warnings
- ci: make sure the generator for vlang/docs can be compiled with latest V (prevent silent doc
  update stops, after breaking changes)
- Add cmd/tools/gg_split_memdump_to_frames.vsh to ease working with memdump.bin files generated by
  gg programs (split by frames)
- Add find_doc_comments_with_no_dots.v
- Improve summary output of find_doc_comments_with_no_dots.v
- Skip _test.v and _test.c.v files in find_doc_comments_with_no_dots.v
- ci: add report-missing-dots-in-doc-comments job
- ci: mark tcp_test.v and unix_socket_test.v as flaky (they still fail sporadically on the CI,
  although very rarely now)
- ci: add `-prealloc` self compilation checks on more platforms (#24891)
- docs,ci: check more vlib modules in the report-missing-dots-in-doc-comments job (#24928)
- ci: add a watchdog timer thread to ringbuffer_test.v, to make sure the program exits in a
  reasonable time (~10s). Let the test be retried 2 times in a row if it fails.
- ci: bump cross-platform-actions/action from 0.28.0 to 0.29.0 (#24952)
- ci: retry session_app_test.v 2 times, since it is network dependent, and sometimes (rarely) fails
- v.help: document the new `-force-bounds-checking` option
- Improve alignment for `v repeat "program" "program_that_is_over_10x_faster"`
- ci: add checks for compilation of vlang/gui to v_apps_and_modules_compile_ci.yml
- ci: retry 2 times vlib/net/http/server_test.v to avoid false positives for unrelated commits/PRs
- ci: force changes to vlib/x/json2 to trigger the full sanitized checks (the implementation there
  uses unsafe blocks and vmemcmp/3...)
- ci: workaround -usecache issue afte 2d87ac4
- ci: add a performance-compare-with-master job
- Fix `return""` in vdoc html output (fix #24979)
- ci,tools: implement support for VREPEAT_SILENT=1 and `v repeat -S`, to only show the summary of
  the runs, without the progress lines
- ci: fix the performance-compare-with-master job, when run on PRs (#25014)
- ci: trigger updates to the module docs, even if just only the static files for the doc generator
  are changed
- ci: make sure to always compare with the latest commit on the main V repo's master branch, when
  running .github/workflows/compare_pr_to_master.v
- ci: compare the sizes of small programs like hello_world.v, but generated with `-cc gcc` too
- ci: improve the alignment of the results of file size comparisons in compare_pr_to_master.v
- Improve the output of `./v doc -m -f html vlib/`
- Use `Copying` instead of `Generating` for the static resources in `./v doc -m -f html vlib/`
- ci: bump actions/download-artifact from 4 to 5 (#25051)
- v.help: document the `-is_o option` (in `v help build-c`) and add a test for it (#25052)
- ci: add experimental support for building V and testing on a Termux docker container (#25059)
- ci: use retry.sh for the `pkg install` in termux_ci.yml to reduce false positives.
- ci: update vlang/gui commit its latest e5cc33fe816fef33d718cb1b91f66d6bd38fb4a4
- ci: bump actions/checkout from 4 to 5 (#25095)
- ci: retry 3 times vdoc_file_test.v
- ci: add a build_on_ubuntu_25_ci.yml script, for testing bootstrapping with GCC 14.2.0 (#25109)
- ci: define TERMUX_VERSION in .github/workflows/termux_ci.yml instead of using `-os termux`, to
  make the emulation closer to a real Termux (#25128)
- ci: reduce timeout-minutes for CI jobs that are normally fast to help detect anomalies earlier (
  #25129)
- ci: add a disable_azure_mirror.sh script, and use it before `apt update` to reduce the recent
  timeouts during installing dependencies (#25147)
- ci: bump timeout-minutes to 15 in termux_ci.yml
- ci: bump actions/setup-java from 4 to 5 (#25153)
- ci: retry vlib/v/eval/interpret_test.v 2 times
- ci: bump retry time from 10 to 15 minutes (reduce false positives for slow dependency
  installations on the CI)
- ci: change the azure mirror URL in /etc/apt/sources.list too
- ci: use `awalsh128/cache-apt-pkgs-action@v1.5.3` instead of a manual `apt update/apt install`
  step, to leverage caching more (#25256)
- ci: check if `awalsh128/cache-apt-pkgs-action@v1.5.3` works on master (#25257)
- ci: extract .github/actions/cache-apt-packages-action/action.yml, use it in puzzle_vibes_ci.yml

#### Operating System support

- docs: add section in README for compilation on OpenBSD (#24775)
- crypto.ecdsa: add support for OpenSSL on OpenBSD (#24772)
- picoev: add implementation for OpenBSD using kqueue (#24801)
- log: fix `Unhandled Exception` on windows 7 (#24803)
- ci: migrate the remaining jobs from the deprecated windows-2019 image to windows-2022 (#24825)
- os: fix windows get_error_msg() leak (#24899)
- runtime: reduce allocations done in runtime.used_memory/0 on linux (#24901)
- ci: skip checking vlib/datatypes/lockfree/ringbuffer_test.v on the gcc-windows job for now
- runtime: add used_memory() implementation for FreeBSD (#24909)
- runtime: add used_memory implementation for OpenBSD (#24918)
- ci: skip ringbuffer_test.v in the tcc-windows and msvc-windows jobs too, to avoid flakyness for
  unrelated commits/PRs.
- ci: use FreeBSD version 14.3 after the bump of cross-platform-actions/action to 0.29.0 (#24953)
- time: fix timezone test on windows
- ci: add a release build for Linux on arm64 to release_ci.yml (#25064)
- thirdparty: add `thirdparty-linux-armv7_bdwgc.sh` for building `libgc.a` on ARMv7 CPUs (#25077)
- ci: bump retry count for server_test.v to 5 (reduce false positives on windows)
- ci: use `v build-tools` without flags for the tools-windows job
- os: eliminate warning for `v -cross -o vc/v.c cmd/v` on linux (part 2, see also 037a3b4)
- os,sync: enable running `v -cross -o x.c cmd/v` on windows too (part 1, fix V errors)
- ci: run .github/workflows/disable_azure_mirror.sh before all `apt update` commands, in
  ci/linux_ci.vsh, when run in a github CI runner
- ci: retry 3 times cmd/tools/vtimeout_test.v on windows, before failing
- os,ci: use a conditional include, instead of a platform file, to include libproc.h on macos only
- ci: run input_rune_iterator_test.v only on linux for now
- builtin: fix thread naming issue on Windows by ignoring RaiseException (0x406D1388) (#25270)

#### Examples

- Fix for `v build-tools` and `v build-examples` running on a i686 (the problem was discovered by
  @tankf33der)
- Add examples/sokol/sounds/simple_keyboard_synth.v
- builtin,markused: consider println of non string to use .str() method calls too, reduce generated
  C code for `v -cc gcc examples/hello_world.v` (#24996)
- Use a sieve of Eratosthenes in primes.v, to handle bigger inputs more efficiently
- vdoc: make -run-examples compatible with all output modes, not just the plaintext one
- vdoc: extract vdoc_run_examples_test.v from vdoc_file_test.v
- vdoc: implement -unsafe-run-examples and -check-examples support, add tests and document them
- builtin,vdoc: fix the examples for the builtin methods, so that
  `v doc -check-examples -time -f ansi vlib/builtin/` pass
- builtin,vdoc: make `v doc -unsafe-run-examples -time -f ansi vlib/builtin/` pass too
- vdoc: improve failed example report
- vdoc: support `v doc -check-examples -f none vlib/builtin`
- bitfield: fix `v doc -unsafe-run-examples -f none vlib/bitfield/` too
- arrays.parallel: fix `v doc -unsafe-run-examples -f none vlib/arrays/parallel/` too
- arrays: fix `v doc -unsafe-run-examples -f none vlib/arrays/` too
- compress.deflate,compress.gzip,compress.zlib,compress.zstd: fix
  `v doc -unsafe-run-examples -f none vlib/compress/` too
- sokol.audio: fix doc comment examples
- encoding.base64: fix doc comment examples
- math: fix doc comment examples
- readline: fix doc comment example by removing it
- semver: fix doc comment examples
- vdoc: enable example lines that have explicit imports too, fixup the remaining vlib examples, so
  `v doc -v -unsafe-run-examples -f none vlib/` could be added to the CI
- Add euler.v
- examples,gg: add examples/gg/grid_of_rectangles.v; add gg.Context.draw_rect_filled_no_context/5
  and gg.Context.draw_rect_empty_no_context/5
- veb.auth: update the README.md example (#25245)
- builtin: fix `v -W -Wimpure-v examples/hello_world.v` (move ctovstring_impl to builtin.c.v)
- Fix rune casting from u32 in rune.v (#25307)

## V 0.4.11

*19 Jun 2025*

#### Improvements in the language

- Support a new CPU architecture s390x (#24107)
- Add initial support for ppc64le (#24287)
- Add initial support for loongarch64 (#24343)
- Support `js"string literal"` for JavaScript strings (#24653)
- VLS mode in the parser for the new language server in pure V

#### Breaking changes

- Remove deprecations made before 2024-11-06
- Add a deprecation note for `any` arg, prevent `any` from being used as map key,value or array
  type (#24277)

#### Checker improvements/fixes

- Fix chan element type validation with inexistent type (fix #23978) (#24008)
- Do not allow auto (de)reference in PrefixExpr *
- Fix check for pushing on an unwrapped option array (fix #24073) (#24093)
- Fix wrong type hint on predicate arg type mismatch (fix #24122) (#24123)
- Fix array generic return checking (fix #24104) (#24214)
- Fix stack var outside usage when var is a mutable param (#24249)
- Fix codegen for multi return with array fixed (fix #24280) (#24282)
- Check anon struct field valid case (partial fix of #24284) (#24286)
- Add check for recursive array init on struct (fix #21195) (#24278)
- Fix inherited var turning in auto heap (fix #24306) (#24312)
- Remove redundant callexpr `c.expr(mut node.left)` rechecks for `ast.CallExpr` (fix #24353) (
  #24380)
- Do not allow &u8(0), force nil like we do with &Type(0)
- Relax the new warning, allow for `pub const pname = &char(C.SDL_POINTER)` to fix the clean
  compilation of code using vlang/sdl3
- Fix for with mut generic value (fix #24360) (#24426)
- Add check for decomposing to interface (fix #24441) (#24453)
- Fix generic option array arg passing to `[]T` (fix #24423) (#24457)
- Fix resolver for returning struct generic (fix #24493) (#24506)
- Reallow passing closures as voidptr parameters with no warning, to enable convenient interfacing
  with C libs
- Disallow invalid expr for `filter`, `count`, `any`, `all` (fix #24508) (#24540)
- Replace warning by notice for UTF8 strings validation (fix #24538) (#24543)
- Revise logic for reporting import conflicts with module names (#24539)
- Fix struct update expr checking, when an alias is used (fix #24581) (#24582)
- Fix fn var resolver (fix #24525) (#24542)
- Fix checking for int to array of interface (fix #24624) (#24625)
- Cycle through all `ast.ParExpr` first in `prefix_expr` (fix #24584) (#24588)
- Move `arr <<` logic to `check_append()`
- Fix mutable const bug (fix #14916)
- Allow for calling main() inside _test.v files
- Fix missing type bounding to match expr on `or{}` expr (fix #24656) (#24658)
- Add error for `if mut x != none {`, when `x` is an immutable option (fix #24692) (#24694)
- Fix compound selector smartcasting/option unwrapping (fix #24662) (#24712)
- Fix mutable option (fix #18818) (fix #24622) (fix #24101) (#19100)

#### Parser improvements

- Fix parse_cflag() support other flags between allowed_flags (fix #24121) (#24146)
- Minimise allocations done for the common case in find_struct_field
- Fix orm generic struct table type parsing (fix #24049) (#24149)
- Fix mutiple imports at one line (#24241)
- Fix range expr precedence on compound logical and operator (fix #24252) (#24275)
- Fix invalid field name checking (fix #24279) (#24283)
- Fix wrong string parsing (fix #24297) (#24298)
- Fix panic for `struct Abc { pub mut: }` (fix #24404) (#24403)
- Allow `mut static counter := 0` inside `unsafe {}` blocks (prepare for removing a `-translated`
  mode quirk)
- Fix duplicate mod imports (fix #24552) (#24559)
- Reduce memory usage of ast.ScopeObject and ast.Ident instances (#24704)

#### Comptime

- comptime: fix comptime parameter resolve for `unsafe { nil }` to be `voidptr` (fix #25558) (
  #25570)
- comptime: fix codegen ptr field reading from comptimeselector (fix #25616) (#25620)
- comptime: dont emit empty blocks (#26171)
- comptime: support type interpolation in the msg argument of `$compile_warn(msg)` and
  `$compile_error(msg)` (#24992)
- comptime: fix $match with fn type (#25271)
- Support `$if T is $pointer {` and `$if T is $voidptr {`, to make it easier to implement a pure V
  dump(), without cgen specific code (#24628)
- i32 is now `$int` too (fix #24346) (#24378)
- Fix `$dbg` with `@[heap]` structs (fix #23979) (#23989)
- Check invalid comptime field name assignment (fix #24415) (#24421)
- Enable s390x + docs (#24114)

#### Compiler internals

- Remove closure usage from the compiler frontend (simplify bootstrapping/porting on more exotic
  platforms)
- markused: support orm or expr (fix #24040) (#24059)
- markused: fix for gated index range on string (fix #24187) (#24200)
- v.util.version: fix output for V full version when VCURRENTHASH not defined (#24264)
- markused: fix generic method call mark (fix #24395) (#24399)
- v.pref: add get_build_facts_and_defines/0 and set_build_flags_and_defines/2
- v.util.version: fix output for V full version (followup on issue #24263 and PR #24264) (#24478)
- v.util: use internal diff (#24495)
- v.pref: prevent overriding backend (fix #21758) (#24526)
- markused: fix for generic ptr receiver on method call (fix #24555) (#24558)
- markused: fix `x := t.wait()`, when `t := go fn () string {` (fix #24577) (#24580)
- markused: fix printing smartcasted interface values (fix #24579) (#24583)
- pref: avoid changing the backend with `.js.v` when `-backend` has already been used (fix #7840) (
  #24654)
- Remove dump() calls inside the compiler itself (make bootstrapping of dump() implemented before
  cgen easier)

#### Standard library

- builtin: string.index_after() ?int
- cli: account for initial indent on subcommands (#23985)
- Remove `strings.Builder.clear()`, fix `array.clear()` not working in the JS backend (#23992)
- gg: make draw_rect_empty/5 draw more exact borders, independent of the device, and fitting the
  draw_rect_filled/5 shapes (#24024)
- sync: fix a helgrind false positive, for a data race, on PoolProcessor (#24023)
- sync.pool: restore the parallel operation (surrounding the cb call in process_in_thread in a lock
  in 1b52538, effectively disabled parallelism)
- x.crypto.chacha20: change internal cipher to support a 64 bit counter (related to #23904) (#24039)
- os: fix swap_bytes_u64 (#24033)
- x.crypto.chacha20: fix `xor_key_stream` failing after a while (fix #24043) (#24046)
- crypto.sha3: be big-endian friendly (#24045)
- x.crypto.chacha20: makes the underlying cipher routine aware of the 64-bit counter (#24050)
- x.crypto.chacha20: enable support for 64-bit counter (fix #23904) (#24053)
- x.crypto.slhdsa: add a SLH-DSA implementation, a stateless hash-based DSA, a post quantum
  cryptographic module (#24086)
- encoding.binary: add encode_binary()/decode_binary() generic functions (#24106)
- crypto.rc4: change the return type of `new_cipher` to be `!&Cipher` (#24113)
- crypto: add a `crypto.ripemd160` module (#24119)
- encoding.iconv: fix iconv on termux (fix #23597) (#24147)
- sync: remove the call to C.pthread_rwlockattr_setpshared (not needed, since it is the default on
  POSIX) (#24166)
- pkgconfig, termios: Support NetBSD (#24176)
- encoding.binary: fix serialize map struct (fix #24190) (#24192)
- builtin,v.gen.wasm: support `-b wasm -d no_imports` (#24188)
- datatypes: add a Set.array/0 method to help get all the elements from a set as an array (#24206)
- json: fix option time (fix #24242) (fix #24175) (#24243)
- log: add local time / utc time selection support (#24268)
- json: link with libm (fix #24272) (#24273)
- rand: add uuid_v7(), session function, simplify uuid_v4() (#24313)
- toml: fix handling of multiline string with CRLF (fix #24321) (#24322)
- toml: fix crlf escape check (fix #24328) (#24329)
- x.json2: add u16(),u32() (fix #24337) (#24342)
- rand: fix uuid_v7 seperator (#24348)
- rand: check the separators for the generated UUIDs in random_identifiers_test.v
- builtin: add string.is_identifier() (#24350)
- x.crypto.chacha20: add a check counter overflow to set_counter for standard mode (#24365)
- comptime: fix `$if var.return_type == 1 {` (fix #24391) (#24393)
- comptime: enable ppc64le, add docs (#24433)
- toml: add compile error when passing `encode/1` types of T != struct (fix #24435) (#24443)
- sync.stdatomic: workaround for libatomic.a indirect symbols tcc bug (fix #23924) (#24472)
- math.big: fix the + operator for big.Integer for negative numbers, add test (#24487)
- math.big: respect the sign of the dividend in % operator, add test (#24489)
- os: add note for the availability of the debugger_present implementation (#24492)
- term: add writeln_color() (#24463)
- math.big: add missing assert for test_multiply_karatsuba_02 (#24534)
- builtin: fix mix prod and debug ucrt lib (#24498)
- math.big: fix Karatsuba's add_in_place() function, add carry handler on exit (#24541)
- math: add `exp_decay` to `interpolation.v` (#24545)
- math.big: optimize divide_array_by_digit() (#24566)
- sync.stdatomic: add atomic types (#24561)
- sync.stdatomic: turn panic() in new_atomic[T]() into a $compile_error() (#24573)
- sync: add condition support (#24574)
- builtin: flush stdout on panic (#24606)
- Document the behaviour of % for negative numbers; in V: -10 % 7 == -3 (#24604)
- math.big: remove unnecessary casting from Integer.is_power_of_2/0 (#24614)
- math.big: make is_power_of_2() be false for negatives (it now matches Julia's ispow2/1) (#24619)
- vlib: vanilla_http_server (#24202)
- os: support `dotfiles := os.walk_ext('.', '', hidden: true)` (#24617)
- builtin: remove playground related code (the current playground uses a container/sandbox) (#24632)
- comptime: fix `T.indirections` comparison (fix #24630) (#24636)
- math.big: add test for radix_str() and integer_from_radix() (#24644)
- runtime: make free_memory() and total_memory() return Result types to allow for reporting errors (
  #24651)
- math.big: improve the performance of radix_str() ~9 times (#24666)
- math.big: speed up ~10x integer_from_radix() (#24674)
- sync.stdatomic: fix bug with add() and sub() returning the new values, add voidptr support, add
  swap() and compare_and_swap() (#24685)
- sync.stdatomic: add atomic_thread_fence(), cpu_relax() (#24690)
- v: support `@DIR` (as a comptime equivalent to `os.dir(@FILE))` at runtime) (#24742)
- thirdparty: print the glGetError() code on failure too in sokol_gfx.h, to make diagnostic easier
- builtin: make array.ensure_cap/1 public
- os.font: fixes for `-os android`
- vlib: add a pool module (#24661)
- zstd: make the api more V like
- szip: fix panic on empty files (#24335)

#### Web

- net: add `read_ptr/2` (from `read/1`) to `UdpConn` for consistency with `TcpConn` (#24000)
- net: make `close/0`, `select/2` and `remote/0` methods of `UdpSocket` `pub` (#24004)
- Fix $dbg on function that uses veb comptimecall (fix #23999) (#24088)
- veb: allow route methods, that are tagged with `@[unsafe]`
- veb: support `-d veb_max_read_bytes=16384`, `-d veb_max_write_bytes=16384`,
  `-d veb_default_port=1234`, `-d veb_max_http_post_size_bytes=8388608`
- net.http: support `v -http -d http_folder=vlib/_docs` (allow customizing the folder, port, and
  index file through CLI arguments to v -http)
- thirdparty: upgrade to mbedtls v3.6.3.1, add a .patch file with the local changes (#24602)
- veb: fix handling of default CorsOptions.allowed_headers (#24703)

#### ORM

- orm: fix default value quote (fix #24052) (#24057)
- orm: fix type alias not supported in table columns (fix #15478) (#24062)
- orm: fix gen sql complex where (fix #24136) (#24138)
- orm: skip orm_complex_where_test.v for `sanitize-memory-clang` too
- orm: add function call based builder API for dynamic queries (fix #24178) (#24196)
- orm: set default value for require field if database value is null (fix #24221) (#24222)
- orm: fix option field with default null value (fix #24222) (#24228)
- orm: add or_where() method to the builder (fix #24244) (#24250)
- orm: add IN and NOT IN (#24634)
- orm: add `in` and `not in` to orm_func (fix #24639) (#24642)
- breaking,orm: add table attrs; add table/field comment support for mysql and pg (#24744)

#### Database drivers

- db.mysql: use mysql datatype for alloc string_binds_map, not orm's (#24126)
- db.mysql: fix handling of nullable timestamp (fix #24120) (#24125)
- db.mysql: add null result support (fix #24130) (#24131)
- db.mysql: use hardcoded const declare (fix #22086) (#24162)
- db: connection pool (#24161)
- db: mysql,pg,sqlite add transaction support (fix #24290) (#24352)
- db.pg: fix incompatible fn signature (#24549)
- db: add redis (#24730)

#### Native backend

- native: use builtin exit function (#24578)
- native: improve string support (#24600)
- native: implement `for in string` for amd64 (#24613)
- native: support nested structs, improve support for right expr of IndexExpr (#24627)
- native: leave only the unique paths in g.linker_include_paths, before doing lookups
- native: support C constants (#24660)
- native: add a temporary special case for `C.EOF` (#24724)

#### C backend

- Fix parallel cached_type_to_str access (fix #23980) (#23998)
- Fix codegen to make mutable sumtype working (fix #23982, part 1, needed for bootstrapping) (
  #23988)
- Fix arm64 asm operand position; fix arm64 asm imm; support arm64 dot instruction (#24017)
- Fix mutable ptr sumtype  (#24021)
- Fix asm comments of arm32 (#24025)
- Allow asserts inside fns, called in const/global initialization, in test files (fix #24029) (
  #24031)
- Fix codegen for option return unwrapping on last statement (fix #24026) (#24030)
- Fix match option with case non option (fix #24047) (fix #24048) (#24051)
- Support measuring programs, that use multiple threads in the new profiler column (turn
  `prof_measured_time` into a thread local, for the supported C compilers) (#24061)
- Fix `@[keep_args_alive]` with ptr (fix #23973) (#24058)
- Remove unused macro V64_PRINTFORMAT
- Fix option array push on unwrapped array (fix #24073) (#24079)
- Fix nested array support for the orm (fix #19327) (#24080)
- Fix `x in [...]!` operator with fixed arrays (fix #24082) (#24083)
- Fix codegen for comptime multiline attr (fix #23964) (#24087)
- Fix codegen for selector with embed field option (fix #24084) (#24085)
- Fix generic result return (fix #24097) (#24100)
- Fix showing the expression, as literal value, in case of `assert s[x..y] == "literal"` (fix
  #24103) (#24105)
- Fix codegen for option unwrapped var passed to generic option type (fix #23972) (#24096)
- Fix selector option unwrapping on infix (fix #24108) (#24115)
- Sort the paths, used in coutput_test.v
- Skip emitting mman.h and pthreads related code, for freestanding builds (#24118)
- Add s390x assembly support + test (#24129)
- Parser,checker,cgen: fix wrong auto heap deref of auto `index` loop var (fix #24117) (#24124)
- Fix non-voidptr to voidptr on `-cstrict` + notice about such usage (fix #24139) (#24143)
- Fix multi return with option type (#24144)
- Remove obfuscation (`strip` should be used instead); temporary fix for usecache + toml
- Fix zero left padding (fix #24199) (#24201)
- Fix variadic sumtype args passing (fix #24150) (#24207)
- Fix codegen for const to c string (fix #24235) (#24248)
- Fix codegen for fixed array init with init using structinit (#24269)
- Fix missing braces for const init with castexpr from option unwrapping expr (#24276)
- Fix codegen for index expr on for loop with branchstmt (fix #22760) (#24289)
- Fix codegen for assigning fixed array on defer var (fix #24300) (#24305)
- Fix codegen for multi return with aliased fixed array (fix #24280) (#24295)
- Fix codegen for nested selector unwrapping on lhs (fix #24292) (#24293)
- Add ppc64le assembly support + test (#24299)
- Fix s390x closure thunk (use floating point register) (#24258)
- Fix riscv64 closure thunk (use floating point register) (#24315)
- Fix codegen for writing on unwrapped selector (fix #24316) (#24323)
- Fix codegen for thread.call() on var auto heap (fix #24326) (#24327)
- Fix codegen for handling multiple return result type on call (fix #24341) (#24344)
- Fix codegen for nested selector option ptr (fix #24339) (#24345)
- Fix arm64 closure + remove stub in test (#24332)
- Workaround tcc aarch64 bug (fix #24331) (#24354)
- Fix riscv32 closure (#24355)
- Fix codegen for anon option fn struct field init (fix #24392) (#24400)
- Fix `if mut var != none {` for optional interface values (fix #24351) (#24410)
- Fix interface `unsafe {nil}` comparison and initialization (fix #24374) (#24411)
- Ast,cgen,parser,pref: support loongarch64 inline assembly, add test (#24440)
- Fix array init with interface element type (fix #24442) (#24454)
- Fix const declaration dependant mapping when using update_expr (fix #24437) (#24455)
- Fix comptimecall with map receiver (fix #24448) (#24449)
- Fix assign from `for mut var in arr {` to pointer (fix #24432) (#24456)
- Workaround tcc aarch64 fn call bug (fix #24473) (#24477)
- Workaround tcc aarch64 spawn call bug (fix #24482) (#24483)
- Fix map of fixed array value in if guard (fix #24488) (#24496)
- Fix codegen for assigning `nil` or `0` to option ptr field (fix #24447) (fix #24500) (#24502)
- Fix codegen for array of option element auto eq `a == [?int(none)]` (#24504)
- Fix codegen inconsistency handling `nil` param to arg expecting ptr (fix #24491) (#24503)
- Fix pattern generated by `const_init_or_block.vv` in `vlib/v/gen/c/coutput_test.v`, when
  VFLAGS=-no-parallel is used
- Fix tmp var redeclaration on const inited later (fix #24521) (fix #24517) (#24524)
- Fix generic name handling for struct generic (fix #24530) (#24565)
- Fix initialize error object in or_block (fix #24529) (#24576)
- Improve the readability of `switch() {` statements, generated by `match() {` ones (#24618)
- Reduce v.c size by ~4% by removing comments and using shorter literals
- Fix enumval str() call on stringinterliteral (fix #24702) (#24705)

#### JavaScript backend

- Fix array type checking in sum type match expressions (fix #24237 ) (#24259)
- js: fix callbacks in structure parameters (fix #24260) (#24324)
- Fix array initialization with "index" and "it" (fix #24397) (#24429)
- Cannot assign unsafe nil values (fix #24407, #24436) (#24458)
- Fix alias type initalization (fix #24475) (#24480)
- Fix casting (fix #24512) (#24519)
- Alias types are not properly resolved (fix #24486) (fix #24507) (#24514)
- Implement Map.keys() and Map.values() methods (fix #24209) (#24608)
- Fix string.runes method (fix #20500) (#24609)
- Fix direct map key access and map.len (fix #24616, fix #24605) (#24620)
- Fix map to string fails on rune keys (fix #24637) (#24638)
- Fix maps being always constructed using string keys (fix #24607) (fix #24671) (#24673)
- Fix slightly incorrect JS (esbuild was broken on master) (fix #23711) (#24676)

#### vfmt

- Convert `"hello".str` => `c"hello"` (fix #24635) (#24652)

#### Tools

- Let test_os_process.v use `unbuffer_stdout()` to make the output more reliable
- os,tools: make easier analyzing process_test.v failures on the CI
- ci: fix build conditions that had `sanitize-memory-clang?` instead of `sanitize-memory-clang`
- ci: skip running the `s390 CI` job for simple doc/yml changes (#24160)
- ci: fix shell script issues reported by actionlint (#24168)
- Remove the `src` subdir from projects, created by `v new` (#24236)
- Add support for `// vtest build: !os_id_ubuntu?` tags in the _test.v files, detected by `v test`
- ci: fix `v -o v2 -usecache cmd/v` after ad5b829
- Fix vrepl for `import mod { f }` (#24340)
- ci: debug hub_docker_ci.yml issue (try 1, disable cache, run linters)
- ci: debug hub_docker_ci.yml issue (try 2, add concurrency group, add a persistent single builder
  `gh-builder`)
- ci: debug hub_docker_ci.yml issue (try 3, restore the cache-from:/cache-to: lines)
- ci: fix hub_docker_ci.yml issue - comment out the cache-from:/cache-to: lines again
- Support vreduce timeout, vreduce custom run command (#24359)
- Rewrite `v timeout`, support killing the child process on timeout by default (#24367)
- Use breadth first search in vreduce (#24369)
- Vreduce fix var names (#24373)
- Fix `v timeout 2 sleep 5`
- Fix `./v -d network test cmd/tools/vpm`
- ci: reduce false positives for cover_test.v and vdoc_test.v
- Save the modified content more frequently in `v reduce`, fix timeout leaks (#24405)
- Reduce padding for `v doc` produced html nodes too
- ci: reduce the noise in check annotations for github PR reviews, due to the new warning in
  option_test.c.v
- Improve show_ancient_deprecations.v, by ignoring false positives for deprecation tags in //
  comments
- Check for Git repository in `v doctor` (packaged V versions often lack a .git/ folder) (fix
  #24419) (#24420)
- vlib,tools: add an `arrays.diff` module, implement a simple platform independent tool
  `v diff file1.txt file2.txt` using it (#24428)
- ci: bump creyD/prettier_action from 4.3 to 4.5 (#24439)
- ci: use `v retry` to reduce the false positives for retrieving the dependencies for vinix too
- ci: show `hg version` too, to ease the diagnosing of install_version_test.v failures
- Let cmd/tools/vpm/install_test.v use a .hg/hgrc file too
- repl: fix typeof(a) with warning (fix #24499) (#24515)
- Make `v doctor` show CFLAGS and LDFLAGS too (if set)
- Make `v search ui` work again through the vpm site (fix #23966) (#24535)
- ci: fix unused var warning in cmd/tools/vpm/common.v
- ci: prevent future changes to cmd/tools/vpm/common.v, that introduce warnings/notices to pass in
  PRs
- x.benchmark: align the output of BenchmarkResult.print/0
- Ease diagnosing CI failures of vtimeout_test.v
- ci: make sure that only one copy of native_test.v is executed at once, when run through
  `v test vlib` (fix #24505)
- Ignore .db and .sqlite files by default in `v watch` (such DB files are very likely to change
  during prototyping)
- .gitignore: ignore .db and .sesskey files as well
- ci: bump creyD/prettier_action from 4.5 to 4.6 (#24687)
- Make  `v doc -f md module` output useful by default (#24737)
- ci: fix native_backend_ci.yml concurrency group setting (prevent jobs for different commits on
  master to cancel each other)
- Fix overflow detected in the sanitized runs on the CI (#24064)
- ci: reduce code duplication in linux_ci.vsh

#### Operating System support

- os: implement Process.is_pending() on windows (fix #23990) (#23993)
- os: support .set_environment() on windows too (fix #10628) (#23996)
- thirdparty: update thirdparty-linux-amd64_tcc.sh, to also record its own full invocation command,
  and commit the changes automatically
- thirdparty: add thirdparty/build_scripts/thirdparty-freebsd-amd64_tcc.sh
- ci: reduce false positives for slow runs of the gcc-windows job
- gg: fix screen_size() on macos with multiple displays
- ci: add riscv64_linux_ci.yml (based on QEMU) as well (#24181)
- ci: use `apt update` before `apt install` in cross_ci.yml, to make the linux job more robust
- thirdparty: add thirdparty/build_scripts/thirdparty-macos-arm64_tcc.sh for compiling tcc on
  macos (first draft)
- Simplify the implementation of get_linux_os_name in `v doctor`
- os.filelock: compile without warnings with gcc on windows
- ci: use windows-2025 for the gcc-windows job (since it has gcc 14.2.0) (#24304)
- ci: skip option_ptr_unwrap_test.v on windows with msvc (#24320)
- os: fix windows rmdir GetLastError() (fix #24356) (#24357)
- Enable windows tcc_backtrace() support (#24377)
- ci: reduce false positives for init_global_test.v on windows (retry it 2 times)
- ci: reduce false positives for orm_func_test.v on windows (retry it 2 times)
- os: force using `C.CREATE_NO_WINDOW` on windows in os.raw_execute/1 (fix #24390) (#24418)
- Fix v doctor output on FreeBSD ; do not run ldd to get the glibc version (#24427)
- runtime: improve free_memory implementation for OpenBSD, by getting the stats from its UVM
  system (#24431)
- runtime: fix cast error in free_memory implementation for OpenBSD (#24445)
- Use a `.hg/hgrc` file for install_version_test.v (workaround windows failure)
- os: add debugger_present implementation for OpenBSD (fix #23603) (#24490)
- veb: reduce veb_max_write_bytes from 16KB to 2KB (fix sending large dynamic responses from veb on
  macos/freebsd) (fix #24523) (#24522)
- os: fix os.File's tell/0 method for windows (fix #24217) (#24218)
- net.openssl: replace SSL_get1_peer_certificate by SSL_get_peer_certificate for OpenBSD (#24556)
- net.mbedtls: disable AES-NI on OpenBSD with tcc (fix #22239) (#24560)
- net.mbedtls: enable MBEDTLS_THREADING_C and MBEDTLS_THREADING_PTHREAD on OpenBSD (#24572)
- thirdparty: add thirdparty/build_scripts/thirdparty-openbsd-amd64_tcc.sh for compiling tcc on
  OpenBSD (#24592)
- v.builder: enable -fwrap for C compilation on OpenBSD too (#24585)
- v.pkgconfig: add the default `/opt/local/lib/pkgconfig` for MacPorts on macos (#24626)
- sync: increase retries for vlib/sync/select_close_test.v to 3, to reduce CI false positives in the
  gcc-windows job
- ci: remove script to build tcc on FreeBSD (obsoleted by
  thirdparty/build_scripts/thirdparty-freebsd-amd64_tcc.sh) (#24681)
- encoding.iconv: add path for iconv library on FreeBSD (#24682)
- native: skip linux.vv too, for the sanitized jobs (similar to libc.vv)
- ci: migrate from windows-2019 runner to windows-2025 runner in most jobs (github deprecated the
  2019 runner) (#24672)
- runtime: fix -cstrict compilation (use usize() cast in free_memory) on OpenBSD (#24696)
- Remove specific case for FreeBSD in `cmd/tools/vtest_test.v` (#24707)
- docs: add section in README for compilation on FreeBSD (#24706)
- thirdparty: add script to build libgc on FreeBSD/amd64 (#24717)
- builtin: use local static libgc for FreeBSD with tcc (fix #24710) (fix #24683) (#24720)
- ci: update and improve FreeBSD CI (#24726)
- ci: add CI for OpenBSD (#24732)
- gg: fix .char event handling for backspace, delete, tab and enter for linux/x11 (send appropriate
  .char codes to the apps, similar to macos)
- Add aarch64 atomics support in thirdparty/stdatomic/nix/atomic.h (fix #24294) (#24296)
- v.trace_calls: now musl has gettid(), there is no need for the shim on newer Alpine etc (#24245)

#### Examples

- Fix `v -os wasm32_emscripten -o ms.html examples/gg/minesweeper.v` (use os.asset to load the font,
  avoid the implicit closures for the frame/event callbacks)'
- Update rotating_textured_quad.v with instructions on how to compile/run it with emscripten and a
  browser
- Add a small examples/gg/bouncing_balls.v simulation of falling balls
- Fetch 30 stories instead of 10 in examples/news_fetcher.v
- Add sync_pool.v for easier testing/diagnosing issues with the `sync.pool` implementation on
  different platforms
- Add a `-profile` report column, to show only the func time, *excluding* the accumulated children
  calls time (usable through `./v -profile - run a.v |sort -nk3` for example) (#24056)
- doc: improve Shared and Channels's topics, add more examples (#24155)
- orm: fix option type, convert from int to i8, add examples, etc (fix #24211) (#24213)
- Fix optional callback parameter and improve examples (fix #24325) (#24336)
- Reduce padding for code examples, to fit more examples on the same screen without scrolling
- Cleanup unsafe{} blocks that are not needed anymore in examples/sokol/08_sdf/sdf.v
- Show the number of pushes in sokoban too
- os.asset: add read_text/2 too, use it to simplify the sokoban example
- Support directly loading sokoban level files by path
- Add more Sokoban levels
- Support boxoban style collections of levels files (
  from https://github.com/google-deepmind/boxoban-levels/)
- Add a simple sudoku solver
- Add primes.v, that shows how to get command line arguments, and use loops and functions
- Add a small memory game (#24643)
- Cleanup memory.v (reduce it to 135 lines)
- builtin,os: enable no warnings for gg programs like
  `v -gc boehm_leak -cg -keepc run examples/gg/minimal.v` (part 1 - before the `gg` loop) (#24749)

## V 0.4.10

*20 Mar 2025*

#### Improvements in the language

- Implement assignable anonymous struct (fix #23855) (#23857)
- Remove ancient deprecations (#23479)

#### Breaking changes

- Make old `[attr]` syntax an error (`@[attr]` has to be used instead)
- builtin: `string.index_after()` now returns an Option (like `string.index()`), use
  `string.index_after_()` for the old behavior
- Vweb is now deprecated in favor of faster and more stable and easy to use veb

#### Checker improvements/fixes

- Allow `none` to be passed to `?T` param (fix #23381) (#23385)
- Fix `for` iterator method `.next()`, not marked as used (fix #23312) (#23321)
- Fix generic var inferring to be passed to `[]T` (fix #23315) (#23322)
- Clean up and optimise infix - reduce `as` casting (#23327)
- Fix structinit validation on nested generic Map[K]V (fix #23329) (#23332)
- Fix comptime indexexpr resolving (#23333)
- Fix comptime evaluation on infix expr (fix #23341) (#23344)
- Fix alias to fixed array w/ size defined by constant (fix #23356) (#23357)
- Fix missing option variable checking when casting using `as` operator (fix #23349) (#23358)
- Fix assign expected type on rechecking enum assigns (fix #23366) (#23367)
- Allow calling `foo(?i64(123))` for `fn foo(x ?I64) {` and `type I64 = i64` (#23373)
- Cache `node.args[0]` on `fixed_array_builtin_method_call` and `array_builtin_method_call` (#23411)
- Fix missing check for invalid prefixexpr expression `&(&var)` (fix #23365) (#23418)
- Disallow `&((&a))` and similar expressions, with innermost `ast.PrefixExpr` (enhance #23418) (
  #23419)
- Fix call with mut arg with different pointer levels (fix #23157) (#23428)
- Fix missing detection for `return` in lockexpr stmts (fix #23434) (#23435)
- Do not allow auto reference of voidptr params
- Check if unwrapped `m[key]` if m is `Option` (fix #23446) (#23459)
- Builtin,checker: remove `@[markused]` from `fn isnil()`, set
  `c.table.used_features.auto_str_ptr = true` instead (#23464)
- Fix checker generic alias type (fix #23474) (#23475)
- Fix missing check for `a := [none]` (fix #23457) (#23504)
- Fix missing check for concrete type on match branch expr (fix #23506) (#23508)
- Fix missing check for invalid argument for builtin (fix #23511) (#23515)
- Fix selector nested unwrapping (fix #23519) (#23521)
- Fix message with old attr syntax (#23529)
- Cache repeated `node.args.len`, `method.generic_names.len`, `node.concrete_types.len` and
  `node.op.str()` (#23536)
- Disallow `expr is Type` if expr is Optional (fix #23486) (#23510)
- Make `option_var.str()` an error, when done without unwrapping it first (fix #23557, fix #23558) (
  #23563)
- Fix private symbol visibility checking (fix #23518) (#23543)
- Disallow constant modification on unsafe {} (#23588)
- Fix sumtype variant option type mismatch (#23659)
- Disallow `arr = voidptr(0)` (fix #23675) (#23687)
- Allow for `module no_main` programs, that can redefine their own main function, or not define any
  of their own as well
- Fix match branch checking of nonreturn call on last expr (fix #23698) (#23699)
- Check and error for invalid utf8 string literals (#23721)
- Fix call from unknown enum (fix #23728) (#23730)
- Add checker for passing multi return as arg to func that expects less param (fix #23735) (#23744)
- Fix spreed operator ref field validation (fix #23759) (#23760)
- Fix missing check for method that returns veb.Result (fix #23647) (#23762)
- Allow generic operators to be called in fn (fix #23773) (#23774)
- Fix missing struct cast validation (fix #23748) (#23788)
- Fix map when casting to interface (fix #23790) (#23799)
- Allow for `pub type C.HINSTANCE = voidptr`, being used in
  ```
  @[export: "wWinMain"]
  fn mymain(x C.HINSTANCE, xprev C.HINSTANCE, lpcmdline &C.WCHAR, cmdshow int) int {
  ```
  in `module no_main` programs (#23812)
- Add option type inference on if expr (implement most of #23827, except the error for
  `v := if c { none } else { none }`) (#23829)
- Add missing check for IfExpr and MatchExpr with no valid type (#23832)
- Fix MatchExpr type inferring, when `none` is used (fix #23831) (#23833)
- Add missing check for generic fntype type names (fix #23453) (#23850)
- Add checking for comptime assign without comptime if checking (fix #23796) (#23848)
- Fix option ptr field assign checking (fix #23879) (#23880)
- Add missing `any` type validation on assignment (fix #23905) (#23906)
- Add fntype casting validations (#23872)
- Fix signed integer literal overflow error, when most significant bit occupies signed bit (fix
  #23782) (#23919)
- Add missing check for casting generic type to literal values (#23915)
- Check if next() method infers generic type correctly (fix #23927) (#23932)
- Disallow references to constants (fix #23935) (#23942)
- Fix typeof evaluation for generic reference (fix #23951) (fix #23952) (#23958)

#### Parser improvements

- Reduce allocations in empty_comptime_const_expr (#23324)
- Add error for array init of Results `[]!type{}` (fix #23360) (#23375)
- Allow map cast syntax `map[k]v(expr)` (#23401)
- Inline some commonly used fns (#23535)
- Fix anon fn return type option/result followed by comment parsing in vfmt mode (fix #23607) (
  #23608)
- Keep track of the number of all scanned tokens too, and show it with `-stats`
- Fix the error message position, for a `struct Abc`, that lacks a body (#23627)
- Prevent unused warning on `import mod { Sym }`, when `Sym` is later used, for more cases (fix
  #23412) (#23626)
- Add support for `-d trace_parse_file_path_and_mod`, to help diagnosing module lookup problems
- Allow for `@[has_globals]` to be used for all V programs, turn the `@[wasm_import_namespace]`
  error into a notice
- Remove table dep for script main check
- Fix enum value parsing inside array initialization (fix #23937) (#23941)
- Fix the registration of fixed arrays, when size_expr is a const (fix #23946) (#23949)
- Disallow invalid expr in comptime `$for` (fix #23953) (#23959)

#### Compiler internals

- markused: fix `-skip-unused` on a short program, that prints array (fix #23436) (#23437)
- markused: fix `eprintln(err)` on imported module on short program (related: #23498) (#23499)
- markused: fix markused auto str detection (fix #23501) (#23503)
- markused: fix option ptr printing (fix #23559) (#23562)
- checker,markused: add identification for sumtype.type_name() call (fix #23732) (#23739)
- markused: improve stability (avoid runtime crash) when processing generic functions (partial fix
  for #23927)
- markused: fix markused behavior on array / map index getter / setter / slice (#23931)
- markused: fix markused behavior on struct field's default expression (fix #23909) (#23933)
- builder: do not search for msvc when it is not needed (#23386)
- pref: stop parsing CLI options, on encountering `--` (#23470)
- util: show `unknown command` suggestions, for more misspelled variants, like `v sefl`; make
  util.new_suggestion calls parametrizable
- pref: add Preferences.vroot_file/1 (done here, without using it, to ease the bootstrapping of the
  cheaders extraction, that will follow next)
- pref: fix panic in parse_args_and_show_errors, called with no args (fix #23713) (#23794)
- pref: allow for `-os wasm32_emscripten` and filtering `_d_wasm32_emscripten.c.v` and
  `_notd_wasm32_emscripten.c.v` files. (#23797)
- v.builder: show the last line of the C compiler output, in case of errors, in addition to the
  truncated first lines (the last line is useful, since it usually has an error counter)
- os,v.transformer: fix warnings for
  `./v -os cross -o vc/v.c cmd/v && clang-18 -o v_from_vc vc/v.c -lpthread`
- util: fix stack overflow during parsing of `#flag -DName=$d(...)` (#23895)
- builder: extract Builder.show_parsed_files/0 to make it easier to debug import/parsing issues
- builder: remove forgotten b.show_parsed_files/0 call
- util.version: centralise the use of `@VCURRENTHASH`, to minimise the vlang/vc diffs for each
  commit
- builder: support `-d trace_parsed_files`
- util: shorten the V paths used in the C `#line` directives with tcc (the ../../../.. etc is no
  longer needed with newer tcc) (#23974)

#### Standard library

- json: fix default struct field initialization with long array (#23355)
- markused,builtin,strconv,vlib: reduce generated C sizes for compilers != tcc, for short programs,
  by simplifying the generation of backtraces, and reducing string interpolations in panics (#23380)
- thirdparty/sokol: allow `-cflags -D_SGL_DEFAULT_MAX_VERTICES=4194304` to customize how many
  vertices you can send through gg/sokol in a frame
- crypto.ecdsa: expand ecdsa module, to support other curves like secp384r1, secp521r1, secp256k1 (
  #23407)
- crypto.ecdsa: fix memleaks, reported by the CI sanitizer jobs (#23450)
- ci: force the checking of changed vlib/crypto/ecdsa files with the sanitizer jobs
- builtin: add a `@[markused]` tag to `isnil()`, because cgen generates calls to it in some cases (
  #23462)
- builtin: reduce a bit the generated #if defined checks for small programs (#23484)
- crypto.ecdsa: improve safety checking, unify signing (and verifying) api to accept options (
  #23463)
- regex: fix misspelled word "firts" in replace_n description (#23514)
- os: add split_path/1: `os.split_path('/usr/lib/test.so') -> ('/usr/lib','test','.so')`; fix
  platform dependent behaviour of os.dir/1, os.base/1, os.file_name/1 (#23532)
- breaking,log: set stderr as default log output, add .set_output_stream() to allow for opting in
  the old default of stdout (#23444)
- builtin: add `-prealloc -d prealloc_memset -d prealloc_memset_value=65 -d prealloc_dump`, to
  better analyze the memory patterns of running V programs
- builtin: change the default builder size used for string interpolations, from 256 bytes to 64
  bytes
- gg: mark create_image_with_size as deprecated (image resizing is done by `stbi.resize_uint8/3`,
  with a different fn signature) (#23580)
- crypto.ecdsa: split out the C wrapper to a new .c.v file (#23595)
- builtin: add &u8.free() (fix #23592) (#23598)
- crypto.ecdsa: fix bug in .with_no_hash handling (#23612)
- crypto.ecdsa: fix handling of sign() with custom_hash (#23619)
- runtime: add note for the availability of the free_memory/0 implementation (#23620)
- builtin: make public the `FnGC_WarnCB` alias (#23633)
- os: add disk_usage/1 (#23634)
- builtin: add string.split_by_space() (#23651)
- crypto.ecdsa: migrate `ecdsa.PrivateKey.new()` to use a high level API (#23640)
- gg: fix incorrect Event.mouse_x and Event.mouse_y on gg.Context.event_fn and gg.Context.on_event
  on HiDPI displays (#23668)
- crypto.ecdsa: migrate generate_key and simplify it (part 3) (#23662)
- encoding.csv: add support for multithreading to `encoding.csv.RandomAccessReader` (#23677)
- v.builder: add` os.quoted_path()` to os.system calls using v.pref.out_name, for the compress
  flag (fix #23685) (#23686)
- time: reduce chances of failures on the CI, by time_test.c.v; make the failure diagnostic easier
- time: improve the robustness of time_test.c.v (check if the diff is within ±1 second of the
  current timezone difference)
- crypto.ecdsa: migrate core routines for signing (and verifying), it now requires using OpenSSL 3 (
  #23705)
- all: use arguments() instead of os.args in some files
- math.big: fix 1/115792089237316195423570985008687907853269984665640564039457584007908834671663
  leading to panic (fix #23771)
- v.cflag: support `#flag $when_first_existing(libABC.a, /some/path/libABC.a, ...)`, without
  panicing (unlike `#flag $first_existing(...)`) (#23780)
- term: add more comments in vlib/term/README.md
- log: fix panic on mutex destroy, when exiting a program, while a thread is still logging
- log: fix valgrind_test.v failure
- math.vec: add `rotate_around_*` (cw/ccw) functions to `vec.Vec2[T]` (#23807)
- math.big: bump newton_division_limit to 1_000_000 (workaround issue #23806)
- math.big: add vlib/math/big/big_division_test.v (follow-up to 270941a)
- strconv: fix strconv.atof64() inconsistency with the other .ato functions; make it return an error
  by default, when it detects an extra non number character after a number (#23815)
- os: add File.write_u8/1 and File.read_u8/0 helper methods
- ci,os: fix bootstrapping with `-os cross -o vc/v.c` (avoid the generic calls in the new write_u8
  and read_u8)
- log: remove the notice about the stdout -> stderr migration (#23837)
- veb: fix "error parsing request: io.Eof" when expecting a request body, but the data is not ready
  yet (fix #22464) (#23842)
- json: fix json.decode autofree codegen (fix #23834) (#23839)
- time: add .week_of_year() method for time.Time instances (#23838)
- time: add documentation for remaining time-related functions and ISO 8601 parsing (#23867)
- crypto: add missing doc comments for public methods (#23864)
- builtin,os: fix warnings for `./v -os cross -o vc/v.c cmd/v && cc -o v_from_vc vc/v.c -lpthread`
- crypto.ecdsa: migrate new_key_from_seed to use high opaque, simplify the logic (#23876)
- math: fix `./v -prod -cstrict -cc gcc-11 vlib/math/math_bench_test.v` (use unions to implement
  f64_bits/1 and f64_from_bits/1 for compilers != tcc)
- crypto.ecdsa: complete the migration to the newer OpenSSL APIs (follow up to #23876) (#23877)
- x.json2: add a convenience Any.as_map_of_strings/0 method
- cli: add missing struct members to str() method and fix some comments (#23893)
- crypto.ecda: improvement the performance of `PrivateKey.new` by avoiding match+assignments (
  #23899)
- crypto.ecdsa: improves internal function of `calc_digest_with_evpkey` (#23901)
- crypto.aes: fix notices about order of operations (fix #23898) (#23902)
- Revert "math.bits: port changes from e66e996, so that `-cstrict -cc gcc-11` passes for `markdown`
  as well"
- crypto.ecdsa: improve the performance of the `.public_key` method of `PrivateKey` (#23920)
- gg: add is_key_down/1 helper method
- datatypes: optimize linkedlist (fix #23928) (#23934)
- x.json2: fix "\\" scanner bug, disallow (ch < 0x20) unescaped control characters (#23954)
- crypto.ecdsa: improve internal `sign_digest` routine (#23960)

#### Web

- veb: add `ctx.no_content()` + prevent content-type being set if the mime type is empty (#23425)
- net.ftp: use unsafe { nil }
- net.smtp: make public the Attachment fields (to be used as plain structs in initialisation) (
  #23477)
- x.vweb: remove the entire module (it's now veb)
- ci: fix failure of the docker-ubuntu-musl job (keep vlib/vweb/vweb_app_test.v in the skip_files)
- picoev: enable running veb services on Termux
- thirdparty: improve `-cstrict -cc clang-18 -prod` compatibility for programs that do
  `import net.mbedtls`
- net.http.file: use urllib decode uri, to handle urls to files that have unicode characters in
  their name (fix #23683) (#23684)
- veb.csrf: do not print anything by default, add an `verbose: true` option, to restore the old
  behavior if needed (#23725)
- net.unix: make unix_socket_test.v trace its actions more thoroughly
- veb.request_id: new middleware that implements request ID tracking (#23727)
- veb: update the blog tutorial
- net.openssl: use proper library search path for local installations of OpenSSL 3, use
  `SSL_get1_peer_certificate` instead of the deprecated `SSL_get_peer_certificate` .
- ci: fix vweb_run_at.run.out and vweb_run_at.skip_unused.run.out, ensure stable ordering of
  stdout/stderr for `v run file.v`, in case of compiling a program with warnings/notices.
- veb: handle sendfile errors, when the connection is canceled, before the file is completely
  transferred (#23891)

#### ORM

- orm: fix codegen for option fk (fix #23383) (#23400)

#### Database drivers

- db.sqlite: add tracing for more calls, when using `-d trace_sqlite`, not just for the ORM
- db.pg: add support for prepared statement, with db.prepare/3 and db.exec_prepared/2 (#23442)
- db.mysql: add SSL support; turn ConnectionFlag into `@[flag]` (#23975)

#### Native backend

- native: fix convert_int_to_string, add comments in the verbose (-v) mode (#23743)
- native: fix int prints (#23747)
- native: for statement : add support for all expressions handled by g.condition (#23752)
- native: fix inc and improve support for i32 (#23753)
- native: support negative integer literals (#23755)
- native: fix missing symbols CaptureStackBackTrace and __debugbreak (#23765)
- native: fibonacci test
- native: add support for enums of different types (#23786)
- native: fix unsigned and signed int comparison (#23808)

#### C backend

- Fix type_default for option type, when the default expr is `none` (fix #23318) (#23320)
- Remove double string cloning (#23331)
- Fix type_default for array init >= 8 items (spotted while building the vhamll project) (#23334)
- Fix codegen for alias struct embed (fix #23347) (#23353)
- Fix codegen for sumtype casting on selector on as cast with non pointer field (fix #23387) (
  #23391)
- Fix generic alias option assigning (fix #23382) (#23393)
- Fix codegen for selector on shared var with embed (fix #23378) (#23394)
- Fix codegen for nested selectorexpr on unwrapped option (fix #23406) (#23409)
- Cache return_stmt()'s node.exprs[0] and node.types[0] (#23408)
- Fix codegen for indexing generic map (fix #23376) (#23402)
- Support `-d trace_unused_by_main` and `-d trace_skip_unused_just_unused_fns`, to find out
  potentially obsolete functions that are not used at all in a project
- Fix shared array indexing (fix #23410) (#23413)
- Fix shared array fixed initializing with `-cstrict` (fix build of chip8-v project) (#23414)
- Fix codegen for array fixed comparison on MatchExpr (fix #23403) (#23415)
- Fix struct init for anon struct field on C structs (fix #23421) (#23422)
- Fix shared array slice (fix #23426) (#23427)
- Fix array of sumtype initialization with var string (fix #23429) (#23432)
- Fix codegen for ifguard indexing array of option (fix #23438) (#23439)
- Fix assigning option of array index (fix #23451) (#23455)
- Fix compilation for a project using a lot of json, threads, embeds + parallel-cc (#23467)
- Fix cgen error for `instance.t.wait()` on default 0 initialized thread field `t` (fix #23390)
  #23392
- Fix array decomposing on variadic call (found while working on solving #23474) (#23476)
- Fix option var nested unwrapping from sumtype (fix #23478) (#23485)
- Fix option unwrapping on heap var (#23489)
- Fix codegen for indexing anon_fn (fix #23493) (#23495)
- Fix nested option selector unwrapping (fix #23500) (#23497)
- Fix interface casting in anon fn (fix #23530) (#23533)
- Fix codegen for spawn with interface on submodule (fix #23471) (#23517)
- Parser,ast,cgen: support nested unions with `field union {`, to improve interoperability with C (
  similar to `field struct {`) (#23539)
- Fix unwrapping option interface field (fix #23540) (#23541)
- Fix codegen for assign from unsafe fn returning fixed array (fix #23546) (#23548)
- Fix codegen for a fixed array init with different node types (fix #23545) (#23547)
- Fix return on last statement of return IfExpr (fix #23550) (#23551)
- Fix auto str which expects ptr for ptr type (fix #23552) (#23553)
- Fix codegen for assigning from infixexpr with generic operand (fix #23560) (#23561)
- Fix codegen for array's .grow_cap and .grow_len methods for generic arrays (fix #23566) (#23568)
- Fix codegen for const fixed array initialization with another const as item (fix #23565) (#23572)
- Fix codegen for unwrapping option comptime var (fix #23590) (#23591)
- Fix hash functions for `map[Enum]Value`, and `enum Enum as u64 {` (fix #23630) (#23632)
- Fix unwrap option ptr selector (fix #23631) (#23638)
- Fix codegen for `for` or-block (fix #23625) (#23644)
- Fix codegen for option value on `map_set` (fix #23650) (#23652)
- Fix codegen for option sumtype with option variant (fix #23653) (#23656)
- Remove commented code blocks using `if true {`
- Reduce interpolations when a method is not found in Table.find_method/2; merge rand.constants back
  to rand.v (#23660)
- Fix `$if typeof[T]().idx`, `$if typeof[T]().unaliased_typ` checking (#23665)
- Fix codegen for sumtype cast from option variants on map_set (fix #23654) (#23669)
- Fix codegen for a const assigned a fixed array, initialized with unsafe exprs (fix #23674) (
  #23676)
- Fix `@[sql: serial]` and `@[serial]` are not the same (fix #23346) (#23678)
- Improve support for `v -path bootstrap_alternative_backend/ run simple.v` (#23679)
- Fix codegen for array fixed on if and match expr (fix #23577, fix #23589) (#23682)
- Add support for a `#postinclude` directive
- Fix #preinclude, add test case for #postinclude too
- Fix codegen for returning an initialised fixed array (fix #23693) (#23700)
- Use `global_g.out << g.out` instead of `global_g.out.write(g.out) or { panic(err) }`
- Fix issues found with the stricter sanitizers in clang-18 on Ubuntu 24.04 (#23710)
- Fix codegen for nested if on return (fix #23723) (#23729)
- Fix sumtype smartcasted var as inherited var (fix #23716) (#23731)
- Fix map with an Enum as key type, with size < 4 bytes on tcc (fix #23714) (#23738)
- Fix codegen for match with sumtype ptrptr (fix #23776) (#23785)
- Fix aggregate var handling on match branch (fix #23768) (#23787)
- Fix gowrapper codegen for receiver ptrptr (fix #23798) (#23800)
- Fix regression, preventing the use of `-gc none -d no_main -no-builtin -no-preludes` to compile C
  style V programs
- Fix array fixed assignment for `@[keep_args_alive]` (partial fix for #23804) (#23805)
- Fix nested option fixed array (fix #23708) (#23845)
- Fix codegen for match on return (fix #23661) (#23851)
- Fix casting primitive type to alias, where option alias is expected (fix #23859) (#23860)
- Fix interface method list ordering to make test buildable with `g++` (fix #23701) (#23870)
- Make `./v -prod -cstrict -cc gcc-11 test vlib/math/` pass cleanly (workaround a problem in V's
  cgen, that -cstrict discovered)
- Fix codegen for global array passed as mut (fix #23873) (#23881)
- Fix msvc build filename, remove temp files (#23890)
- Improve the stability of generated code for auto string methods
- Fix codegen for array of anon struct (fix #23896) (#23907)
- Make sure to call the overridden `pub fn (mut a []string) free() {` method, NOT the generic
  `fn (a &array) free() {` one. (#23911)
- Fix generic container init (fix #23910) (#23912)
- Fix codegen for generic structinit and generic array return (fix #23916) (#23943)
- Implement alias operator overloading for generic struct parent type (fix #23965) (#23967)
- Add `T.key_type`, `typeof(expr).key_type`, `T.value_type`, `typeof(expr).value_type`,
  `T.element_type`, `typeof(expr).element_type` for getting `Map[K]V` and `[]T` types (fix #23914) (
  #23962)
- Builtin,markused,pref,cgen: improve markused for small programs

#### vfmt

- Fix formatting for an option array of anon structs (fix #23841) (#23844)
- Fix comment handling on ending of struct decl (fix #23947) (#23948)

#### Tools

- ci, vc: use the full V repo commit hash, when generating vlang/vc commit messages
- Support `v should-compile-all folder/`, where `folder/` contains project subfolders (containing
  v.mod files and multiple top level .v files)
- Improve `v should-compile-all .` with support for compiling .wasm.v and .js.v files; skip
  `module name` files, compile projects that have .glsl files
- Improve `v bug` report wording
- v.help: improve message formatting (#23363)
- Restore `emcc --version` diagnostic in `v doctor`, when emcc is present
- ci: fix `v -W build-tools` (#23368)
- ci: force all tools to build without warnings/notices in tools_ci.yml (#23371)
- Fix `v buf file.v`, when run in a folder != vroot
- Improve output of `v bug file.v`, fix `v bug /long/abs/path/file.v` too
- ci: make show_manual_release_cmd.vsh use a fixed weekly.YYY.WW format for the weekly release tags
- ci: make easier the debugging of the `docker-alpine-musl-gcc` job (#23399)
- vvet: fix for `v vet folder/` + new features (track long fns, empty fns and repeated code),
  enabled by the new -F and -r flags (#23405)
- v.help: add a message for `v help crun` (#23431)
- Make cmd/tools/vretry_test.v independent from the presence of git (fix issue #23398)
- ci: add compile_herolib.sh, use it to make sure it keeps working (related #23467) (#23469)
- ci: fix toml-module-pass-external-test-suites after the CI image runner upgraded jq to version
  1.7, by downloading and using the release version of jq-1.6
- ci: fix failure of the check-markdown job
- vet: add an `-I` option to notice fns, with the potential to be inlined (#23534)
- ci: update last known good commit hash for herolib to ca8799af39228a5678a7be81128c5b0c342c9efc
- Make `v check-md .` print the actual length of lines too, when reporting errors/warnings about
  them (#23606)
- Restore previous behavior of `v download` (show progress on stdout, when it is connected to an
  interactive terminal; hide log stdout->stderr notice)
- ci: fix `CI=name ./v -d network test cmd/tools/vpm/` ; update the image runners in vpm_ci.yml (
  #23628)
- Add `v reduce program.v`, in order to make smaller reproductions (`rpdc.v` files), before filing
  cgen bugs (#23636)
- Add a small utility script `cmd/tools/vrun`, to make it easier to use .vsh scripts on systems,
  with `/usr/bin/env` still not supporting `-S`
- Describe a more direct way to use a `v run` shebang in cmd/tools/vrun
- Fix show_manual_release_cmd.vsh, use .strftime(%V) for calculating the proper default week number
- Improve the `v reduce` parser for functions, and add more loops to reduce more (#23694)
- Improve `v reduce` output; bump version, warn on failed string_reproduces/3, but continue to run (
  #23697)
- Fix warnings in `v reduce` (#23709)
- Move `cmd/tools/vdoc/doc` to `cmd/tools/vdoc/document`, so that it can be imported from other
  programs through `-path`, without conflicting with the top level `doc/` folder in the main repo (
  #23733)
- ci: avoid duplicating work by removing the remaining `-skip-unused` tasks, since that is the new
  default (#23746)
- ci: use distinct names for the jobs, for easier filtering/searching in the Github's UI
- ci: fix job names in cmd/tools/modules/testing/common.v as well
- ci: fix github job names in cmd/tools/vtest-self.v
- ci: update the remaining runners from ubuntu-20.04 to ubuntu-22.04 and ubuntu-24.04 (#23754)
- ci: rebuild V with `v -g self` in .github/workflows/native_backend_ci.yml, to improve remote
  diagnosis of panics in PRs
- ci: use `-silent` for the longer test runs (suppress most OK lines, to reduce scrolling on
  failure)
- .gitignore: ignore the project settings file for gf2 (a very nice GUI gdb frontend)
- vrepl: fix slow response for empty line input (after just pressing 'enter/return') (fix #23856) (
  #23858)
- Make `v repeat failing_cmd` show the error output *just once*, but also still measure the time it
  took to execute
- Add --check flag to `v ast` (#23938)
- Add `v timeout` to be able to later use `v timeout 5.1 git -C . fetch V_REPO` in `v doctor` and
  other tools.
- Add a custom timeout of 5s for the network using command `git -C . fetch V_REPO` in `v doctor` (it
  normally takes <1s) (fix #23955)
- Support `v doctor -skip-github` to fully skip the fetching step, in places that have limited
  connectivity (alternative fix/workaround for #23955)
- ci: use -silent in more jobs that produce a lot of OK lines normally (for test-cleancode,
  test-self, build-examples, build-tools)

#### Operating System support

- Avoid os.glob, in favour of os.walk_ext (which works consistently even on windows)
- gg: add linux support for `fn screen_size() Size` (fix #23146) (#23326)
- Define _GNU_SOURCE on Linux (#23364)
- Fix `v doctor` format, fixes for windows, tcc and others (#23361)
- picoev: fix for windows apps with veb in a thread, parallel to a webview, that opens a lot of file
  descriptors (#23492)
- v.pref: set `DYLD_FALLBACK_LIBRARY_PATH` on macos, when `-use-coroutines` is used, so that `v run`
  can work, and the executable can find the downloaded photonwrapper shared library (#23516)
- encoding.iconv: add flag for OpenBSD to find iconv include and library (fix #23573) (#23575)
- runtime: add free_memory/0 implementation for OpenBSD (fix #23579) (#23583)
- Fix `v doctor` output on OpenBSD: get gcc version from egcc; do not run ldd to get the glibc
  version (fix #23576) (#23578)
- makev.bat: add note about antivirus programs on windows and compilation slowdowns (#23586)
- runtime: add free_memory/0 implementation for FreeBSD too (fix #23581) (#23594)
- log,sync: fix macos CI failure when log.ThreadSafeLog is used explicitly in `v download` (#23613)
- Let `v test .` show the running _test.v files each minute (set by
  `VTEST_REPORT_RUNNING_PERIOD_MS`); diagnose stuck windows gcc CI jobs (#23649)
- ci: run FreeBSD on a VM in github ci, instead of on the Cirrus service (which stopped working
  today) (#23692)
- cgen,builder: fix windows 32bit dll function name mangle (fix #23689) (#23690)
- ci: update linux image runners from `ubuntu-20.04` to `ubuntu-24.04` (#23706)
- ci: do not use `VJOBS: 1` in the windows tcc job anymore
- make: use .exe only on Windows
- ci: reduce the timeouts in windows_ci.yml to 60 minutes (V is now faster, and the runners use
  faster hardware as well)
- native: allow for searching for wine system32/ .dlls, and for adding more paths for .dll lookups,
  by setting `VNATIVE_PE_DLL_PATH`, to make it easier to diagnose problems with PE generation on non
  windows platforms (#23756)
- ci: skip fibonacci_native.vv on windows for now
- sync: support x86_64-alt-linux gcc paths too when tcc is used (needed for ALT Linux)
- ci: make freebsd_ci.yml runnable on personal forked repos, that are not named `v` (#23779)
- ci: remove the VJOBS=1 restriction for test-cleancode on linux (#23801)
- os: fix buffer overflow in os.get_raw_line under Windows (#23816)
- ci: move test in pe_test.v to native_test.v (both used `-b native`, competing the creation of the
  backend executable => CI failures on the gcc-windows job)
- Make `v install` avoid using `--filter=blob:none --shallow-submodules --also-filter-submodules` on
  windows (#23840)
- os: fix get_raw_line() on windows (fix #23843) (#23846)
- ci: add a limit of 20 minutes to the test-on-freebsd-14-2-x86 CI job
- Support `// vtest build: !do_not_test ?`, `// vtest build: !windows && tinyc` to skip files during
  testing on specific platforms, without having to keep centralised skip lists (#23900)
- cgen,dl: remove workaround in `dl`, generate a DllMain() in cgen instead for `-shared` on
  windows (#23961)

#### Examples

- Allow for passing arbitrary compiler flags to `v bug`, for example: `v bug -cg -autofree file.v` (
  #23335)
- examples,builtin,cgen,live: fix windows hot reload with `-cc tcc`, improve the infrastructure, use
  a V global instead of a C one (fix #23214) (#23350)
- Fix unused db.pg import warning for examples/database/psql/customer.v
- gg,sokol,examples: add example of overriding _SGL_DEFAULT_MAX_VERTICES in code
- Mention also the RAM usage increase in many_thousands_of_circles_overriding_max_vertices.v
- gg: enable clean compilation without notices for `./v -check-unused-fn-args examples/tetris/`
- Add vascii.v showing a table of the first 128 ASCII characters with their names and codes in dec,
  oct, hex, bin formats (#23466)
- Add a solution to the "1 Billion Row Challenge" (#23458)
- examples,io: add sha256sum_with_io_cp.v, make the size of the buffer used by io.cp
  parametrisable (#23585)
- log: add `log.use_stdout()`, use it to silence the transition note for the most commonly used V
  tools/examples (#23642)
- Implement an -s option for `v ast`, to skip all nodes with default values like [], {}, 0, false;
  with it `v ast -pts examples/hello_world.v | wc -l` is 36 lines
- gg: fix `./v -gc none -autofree run examples/tetris/` (avoid `return s1 + s2 + s3`, clone the
  arrays, passed to the fontstash wrapper)
- examples,gg: modify all remaining calls to fons.add_font_mem/3 to use an array.clone()
- Add examples/hot_reload/tunnel.v
- Add minimal_c_like_program_using_puts.v showing how to produce a much smaller executable on Linux,
  using clang, mold and sstrip.
- Build examples, that start with `module no_main` as well
- ci: fix `v build-examples` failure on gcc-windows
- Support `module no_main` based examples in `v should-compile-all`
- term: make the second example in the README.md compilable as well
- Show how to use a v file server for the wasm version of 2048, instead of emrun
- sokol: allow for `v -os wasm32_emscripten -o examples/tetris/tetris.html examples/tetris/` (avoid
  using `-sMODULARIZE`) (#23814)
- Fix poll_coindesk_bitcoin_vs_usd_rate.v, use the new v2 API endpoint
- math,examples: add examples/sokol/sounds/simple_sin_tone_using_audio_push.v, cleanup math
- Add a small breakout game, supporting keyboard and touch controls (#23861)
- Cleanup snek.v, by using `math.vec`, the builtin array support, instead of `datatypes`, and by
  removing casts that are no longer needed
- Fix `v -cstrict -cc gcc-11 examples/sokol/particles` and the same but with clang-18 too
- Fix more compilation errors with `-cstrict -cc clang-18` for the sokol examples
- Fix `VFLAGS='-no-skip-unused -cstrict -cc clang-18' v should-compile-all examples/sokol/` too
- Add a small minesweeper game in examples/gg/minesweeper.v
- Add a small Sokoban puzzle game with levels (see https://en.wikipedia.org/wiki/Sokoban)
- Use textures in the sokoban game, instead of colors
- Shorten the periodic output of examples/hot_reload/message.v
- Fix (ball->side edge of brick) collision detection in breakout.v
- Add subtle light and shadow effects to the breakout game, to give it a little depth (#23885)
- Run the update method of breakout on its own frame independent rate
- gg,examples: use a timer to limit the rate of updates in breakout, instead of a separate thread,
  restore ability to run in a browser through emscripten
- Make the tetris update rate, independent from the frame rate too
- Make the 2048 game update rate, independent from the frame rate as well
- Fix panic, discovered by fuzzing examples/2048/2048.v with zzuf on the CI
- Add `vanilla_http_server` - a fast, multi-threaded, non-blocking, port and host reuse,
  thread-safe, epoll server (#23094)
- v.build_constraint: support comments too, for example `linux&&gcc // some comment`
- Make `v repeat -R 5 -r 10 "v run examples/hello_world.v"` also show the time it took for all runs
  in each repeat
- Add an asteroids game (it is currently < 400 lines of V, using gg)
- Remove the generic alias type overloaded operator workaround, after 29e60da
- Fix `v should-compile-all examples/`

## V 0.4.9

*22 Dec 2024*

#### Improvements in the language

- `-skip-unused` is now on by default resulting in much smaller cgen and binaries. 70% reduction for
  hello world.
- `-parallel-cc` for speeding up `-prod` and `-cc clang/gcc` compilation by up to 14 times!
- C functions no longer need to be manually defined. An `#include "foo.c"` is enough (behind
  `-experimental` for now).
- Fixed arrays now have `.index .any .all .map .sort .sorted` methods
- Remove inline sum types completely
- Support `in` expr with number ranges: `if var in 1..4 {` (fix #20352) (#22754)
- Optimize literal string comparison (`match`, `in` and `==`) (#22643)
- Allow `map[k]()?` and `map[k]()()` (#22740)
- Add selector option unwrapping inside `if tree.root != none {` (#22895)
- Add `array.count` as a method that accepts a predicate, similar to filter, but returning just the
  number of matches (#23054)
- Allow option array element comparison `==` and `!=` (fix #23108) (#23113)

#### Breaking changes

- time: rewrite parse_rfc3339/1 to improve performance, reject partial timestamps, that miss date
  info like `22:47:08Z` (#22585)

#### Checker improvements/fixes

- Optimize identical type checking (#22596)
- Fix `T.unaliased_typ` if branch evaluation (fix #22587) (#22598)
- Fix lambda expr with fntype params and restore fixed_array_any_all_test.v (#22625)
- Check fixed array builtin method args mismatch (#22626)
- Fix generic fn call return type resolve on var assignment (fix #22612) (#22627)
- Improve checking parameter mismatches for fixed array builtin methods (#22630)
- Add tests for checking the new errors for fixed arrays .sort() calls (#22656)
- Fix index expr that left is if expr (fix #22654) (#22661)
- Fix return type checks, when returning struct values, implementing IError in non-result fn (fix
  #22659) (fix #22658) (#22660)
- `App.method` field initialisation, for fn fields, initialised with generic methods (#22665)
- Allow for `f() or { T{} }` in a generic method, for `fn f() ?T {`, being called with `T`, being a
  container like []int etc, not just a primitive type like int (#22672)
- Allow for `f() or { T{} }` part 2, see also cc55aa5 (handle the case of an ignored result as
  well) (#22687)
- Fix selector with prefixed `&` structinit (#22689)
- Fix missing check for fn var with generic return inherited to anon fn (fix #19045) (#22683)
- Check for receiver name clashing with global var (fix #22698) (#22708)
- Fix none check for match expr with option (fix #22728) (#22732)
- Fix option map fn type and missing check for result param type (fix #22736) (#22738)
- Fix missing info about generic fn var usage without concrete types (fix #22733, #22734) (#22743)
- Fix missing check for stack pointer return (fix #22726) (#22756)
- Improve static method call resolution (fix #22773) (#22787)
- Skip redundant message for int overflows, while casting integer literals (fix #22761) (#22788)
- Fix callexpr after auto C func identification (fix #22800) (#22809)
- Fix missing auto `from_string` type restriction (related to #22783) (#22803)
- Fix match expr with empty array init expression (#22832)
- Disallow `foo[T]` as a value  (#22820)
- Fix if expr with empty array init expression (related #22832) (#22841)
- Improve the position underlining, for last statements in branches of `if` expressions  (#22845)
- Fix generic fn call with empty array argument (fix #22843) (#22846)
- Fix missing or-block check for callexpr (fix #22835) (#22840)
- Check array builtin method calls, that do need a mutable receiver, but are called on an immutable
  one (fix #22850) (#22853)
- Check alias of array op overloading and fix op overloading (fix #22851) (#22854)
- Disallow struct init with `mutable_field: const_array` (fix #22862) (#22863)
- Check struct aliased field unsign type assigning negative value (fix #22868) (#22871)
- Fix alias to struct generic type (fix #22866) (#22872)
- Fix `json.encode_pretty` with a struct init expression argument (#22897)
- Fix codegen for fixed array initialization with a fn call (fix #22887) (#22891)
- Fix or-expr check on invalid method call (fix #22949) (#22950)
- Fix mut var option unwrap with `!= none`, support `if mut x != none {` too (fix #22936) (#22943)
- Prevent a compiler panic, while running `v -check file.v` on files with parser errors (fix
  #22981) (#22982)
- Allow array sort with callexpr (#22989)
- Fix `$res()` used in `defer {}` blocks with more statements, add a test (#22998)
- Fix generec fn returning generic closure (#23047)
- Fix generic fn returning generic closure (related #23047) (#23055)
- Fix missing checker for cast from mut var to non-ptr type (fix #23017) (#23056)
- Check fn call argument mismatch (fix #23016) (#23061)
- Fix empty array append multi dims (fix #23092) (#23096)
- Fix selector generic or block (fix #23088) (#23102)
- Fix veb route method param with non ctx name (fix #23105) (#23107)
- Allow fixed array where voidptr is expected (fix #23090) (#23100)
- Fix immutable to mutable reference (fix #22653) (#22663)
- Fix missing check on range expr when high var is same iteration value var (#23130)
- Allow `[]Enum{len: 10, init: .thing}` (fix #23077) (#23165)
- Fix option unwrapping and call from option struct field (#23182)
- Add a notice for global variable redeclarations (#23162)
- Fix assign check, when rechecking for another concrete type (#23212)

#### Parser improvements

- Fix generic struct init detection `T{}` (#22682)
- Improve the assert informations (related #22668) (#22679)
- Make C struct fields public and mutable by default (fix #22695) (#22706)
- Fix enum redeclaration error (fix #22759) (#22766)
- Fix struct field name using keyword (fix #22826) (#22829)
- Optimise mark_var_as_used calls, by moving it to an ast.Scope method (#22842)
- Optimize method parameter detection in used check (#22915)
- Fix block position's last line (#22913)
- Support `@[must_use]` tag for fns/methods, and an experimental `-check-result` option (#22983)
- Allow `type` as field type on params struct construction (fix #23091) (#23098)
- Allow `type` and other keywords as plain attr value (fix #23150) (#23154)
- Support `@[tag]` for hash statements, like `#define` and `#flag` (#23210)

#### Compiler internals

- Add `:parse_text` to the paths of .v files, printed by `-print-v-files`, for parse time generated
  snippets
- v.pref: support a `_wasm32_emscripten.c.v` suffix for platform files too
- builder: fix msvc build thirdparty obj file from .cpp (fix #22772) (#22789)
- v.util: use temporary workaround for the vinix build problem (when VFLAGS is set, and `-ldflags `
  is passed at the same time)
- Allow getting notified about unused function params (#22879)
- v.scanner: remove `Scanner.is_started` field (#22918)
- v.scanner: fix string interpolation for float e format (fix #22429) (#23147)
- cbuilder: remove flto with parallel-cc, it slowed down linking 10x
- cbuilder: store split up C files in vtmp
- v.builder: integrate more compile/linker options into parallel_cc.v (#23190)
- v.builder: prevent passing `-x objective-c` with `-parallel-cc` for now
- v.builder: move filtering logic for `-parallel-cc` to parallel_cc.v
- v.pref: support `-debug` and `-cdebug`, as more explicit alternative names for `-g` and `-cg` (
  #23208)
- v.builder: fail the whole v compilation, if linking or compiling during `-parallel-cc` fails (
  #23211)
- v.pref: implement `-no-prod-options` to turn off passing `-O3 -flto`, while still keeping the
  `$if prod {` branches (passing custom flags with `-cflags -Os` already works)
- v.builder: support `-no-prod-options` with `-cc msvc` as well

#### Standard library

- builtin: improve performance of `string.starts_with/1` and `string.ends_with/1`, when compiled
  with tcc (#22620)
- builtin: improve `fixed_array_any_all_test.v` (related #22609) (#22621)
- builtin: temporary fix fixed_array_any_all_test.v (#22624)
- builtin: support `-d no_gc_threads` for turning off passing `-DGC_THREADS=1` while compiling the
  GC library
- encoding.utf8: fix is_punct func (fix #22646) (#22647)
- log,time: improve performance for writing a line to a log, add Time.format_rfc3339_micro/0 (
  #22662)
- flag: add missing short flag match in `flag.to_struct`, add test (#22696)
- bitfield: add `shift_left/1` and `shift_right/1` methods to `BitField` (#22700)
- x.json2: pre-arranging the replacement of the decoder, to
  match https://github.com/enghitalo/v/tree/decoder2_to_json2 (#22729)
- builtin: improve fixed_array_any_all_test.v (#22746)
- builtin: add `string.is_pure_ascii()` (#22748)
- os: document the various enum values in os.Signal (#22770)
- builtin: fix runes.to_upper() (fix #22742) (#22755)
- ci: use os.system to redirect output
- vlib: initial addition of `x.encoding.asn1` (#22783)
- os: work towards being able to again use `-autofree` while recompiling the V compiler several
  times
- x.encoding.asn1: fix time creation to also accommodate negative timezone offsets (#22861)
- vlib: remove modules/functions/fields, deprecated in 2023 (#22750)
- term: improve performance of repeated can_show_color_on_stdout and can_show_color_on_stderr calls,
  by caching their results (#22893)
- builtin: make int_min/2 and int_max/2 public
- json: mark json_print_pretty/1 with `@[markused]` (used by cgen)
- math.big: use `@[manualfree]` to workaround -autofree compilation issues with gitly, and other
  projects using `crypto.rand` and `math.big`
- x.encoding.asn1: improve performance (#22948)
- gg: use a larger fontstash text atlas by default (2048x2048, and customizable), instead of
  512x512 (fix #21610) (#22959)
- Revert "os: deprecate `os.getwd` in favor of `os.get_current_dir` (part 1) (#22966)"
- log: tag log.fatal with @[noreturn] (#22986)
- runtime: force runtime.nr_jobs() to return 1, while V is bootstrapping itself, from vc/ source,
  that was compiled with `-os cross` (fix #22991)
- json: fix decode codegen for []&type (fix #23007) (#23010)
- os: add os.get_trimmed_lines() too
- crypto.sha3: add support for Keccak-256 and Keccak-512 (#23058)
- rand: add missing i32 APIs, corresponding to the int ones
- math.big: fix `assert big.integer_from_int(1) == big.integer_from_bytes([u8(0), 0, 0, 0, 1])` (fix
  #23115) (#23124)
- math: use libc wrappers for math.log2/1, math.log10/1, math.log1p/1 and math.log_b/1; make
  `assert math.log10(10) == 1.0` pass in the common case (#23129)
- gg: add `icon` field to gg.Config, for easier access (fix #23135) (#23138)
- math: fix math.log10() for `-exclude @vlib/math/*.c.v` (fix #23136) (#23140)
- json: add primitive type validation (fix #23021) (#23142)
- json: fix memory leak on result messages (checked with `json_option_raw_test.v`, compiled with
  `-fsanitize=address,pointer-compare,pointer-subtract`) (#23172)
- vlib: add new `rand.cuid2` module (#23181)
- json: fix memleak on sumtype decoding (#23197)
- vlib: enable more satnitized memleak detection runs without false positives on the CI (#23200)
- json: fix argument freeing for json.encode and json.encode_pretty calls (#22781)

#### Web

- veb: translations via %translation_key
- picoev,net.http: use Time.http_header_string method, to improve performance (#22619)
- Do `import veb`, only for templates that do use functions defined in `veb`
- picoev: support `-d picoev_verbose_errors`, do not use any naked `eprintln` by default, since that
  is a low level module
- picoev: fix the incompatible pointer type cast error in the C.epoll_wait call (#22785)
- net.mbedtls: define MBEDTLS_THREADING_PTHREAD, in mbedtls_config.h; call
  C.mbedtls_ssl_conf_read_timeout explicitly in the wrapper, with a shorter timeout value of 317ms (
  determined experimentally)
- veb: fix large file transfer timeout (fix #22489) (#22924)
- net.http: send Host headers with port (when the port is != 80 or 443) (fix #22941) (#22942)
- net.mbedtls: support compiling with `-d mbedtls_client_read_timeout_ms=7000`,
  `-d mbedtls_server_read_timeout_ms=60000`, and `-d trace_mbedtls_timeouts`
- net.urllib: fix parse of url relative address (fix #21061) (#23180)
- veb: fix key value and translation file name (#23203)

#### ORM

- Fix orm.Connection only allowing immutable Connections (#22684)
- Fix order by with custom column name (#22813)
- Support plain `@[serial]` attribute for marking struct fields (#22814)
- Fix crash when working with array field (fix #22822) (#22824)
- Fix list generation and escape loose backtick (#23039)
- Fix mark as used var on insert statement (fix #23032) (#23038)
- Fix update stmt with enum value (fix #23031) (#23037)

#### C backend

- Fix codegen for fixed array contains - `[1,2]! in a` (fix #22559) (#22579)
- Improve fixed array literal in operation and index calls (#22590)
- Add codegen for auto free methods for interface type (#22555)
- Add test for #22586 (#22600)
- Parser,ast,cgen: do is_builtin sym marking during parse time just *once*, to save multiple checks
  later (#22580)
- Cache the results of g.base_type/1 (#22613)
- Add caching to contains_ptr return (#22605)
- Add .write2/2 and .writeln2/2 methods to reduce consecutive write calls (#22610)
- Optimise the generated code for returning literal values and option/result values (#22622)
- Optimize literal string comparison (string__eq -> vmemcmp) (#22614)
- Fix selector indexexpr with fntype on assignment (fix #22635) (#22637)
- Fix anon fn with `&` prefix (fix #22628) (#22638)
- Fix struct field init with fixed array using index (fix #22616) (#22641)
- Fix interface conversion codegen race issue (fix #22640, #17943) (#22655)
- Fix waiter funcs declarations (fix #22640) (#22649)
- Improve the assert informations (fix #22666) (#22668)
- Fix dump of alias to option fn type (fix #22670) (#22676)
- Fix array append map value with or expr (fix #22674) (#22678)
- Ensure proper saving/restoring of cgen `map[k] := fn ()` state, when assigning anonymous fns (fix
  #22705) (#22707)
- Implement methods sort_with_compare()/sorted_with_compare() for fixed arrays (#22702)
- Implement methods reverse()/reverse_in_place() for fixed arrays (#22712)
- Fix ptr field encoding for `json` (fix #22717) (#22720)
- Fix `[1, 2, 3]!.map(it * 2)` (#22722)
- Fix `assert [1, 2, 3]!.contains(2)` (#22725)
- Fix `assert [1, 2, 3]!.index(2) == 1` (#22727)
- Fix spawn with non-pointer receiver (fix #22718) (#22719)
- Fix `assert [1, 2, 3]!.reverse() == [3, 2, 1]!` (#22745)
- Fix codegen for `-no-builtin` flag (when used separately from `-d no_main`) (#22765)
- Apply the `a in [x,y,z]` optimisation for `ast.IndexExpr` and `ast.SelectorExpr` again (#22767)
- Fix codegen to emit callexpr one time for `in` expr optimization (#22764)
- Fix c codegen formatting for return match (#22768)
- Avoid generation of empty `or` blocks for `f() or {}` (#22775)
- Fix struct field name using c keyword `typeof` (fix #22779) (#22782)
- Remove unused code generated for unwrapping temp var from callexpr (detect unused return value
  from CallExpr), fix parser bugs (#22769)
- Enable if guard to add `err` var on else branch, after last `else if` (fix #22784) (#22786)
- Fix option struct default value init with `-cstrict` (spotted in #22783) (#22802)
- Fix codegen for fn fixed array param w/ size defined by const (fix #22811) (#22812)
- Fix wrong type resolution on infix (#22804)
- Fix default `T{}` when `T` is ref type + dereferencing issue when comparing int alias to int (fix
  #22795) (#22807)
- Fix generation of a missing return in `return if cond { x } else { return missing }` (fix
  #22838) (#22839)
- Fix generic static method call return type resolution (#22865)
- Fix array fixed code generation for more than 1 dimension (fix #22866) (#22876)
- Fix codegen for `$if` in an if expression, when compiled with `-g` (fix #22873) (#22888)
- Make errors more informative (resolve empty panics) (related: #21184) (#22898)
- Generate json array line on uniform indent lvl (#22899)
- Fix codegen for returning a fixed array as a result (fix #22894) (#22896)
- Fix codegen for alias type interface methods (fix #22901) (#22902)
- Fix codegen for assigning aliased fixed array (fix #22907) (#22909)
- Fix codegen for returning option aliased fixed array (fix #22910, fix #22911) (#22912)
- Fix aliases of fixed array infix expression (fix #22925) (#22928)
- Fix aliases of fixed array append to array (fix #22926) (#22929)
- Fix option unwrap for fields of interface type (fixes #22930) (#22931)
- Fix aliased fixed array option fn call (fix #22927) (#22934)
- Move the `msvc compiler does not support inline assembly` to cgen (so it will only get triggered,
  when ASM blocks are still present, in what is passed to cgen)
- Fix dump fixed array on array append (fix #22935) (#22940)
- Fix enum value string interpolation, like its declared enum underlying type (fix #22938) (#22945)
- Allow unwrapping of `x as string` expr, when `x` is a `?string` value (#22953)
- Fix codegen for result/option propagation out of fn context (fix #22961) (#22963)
- Fix codegen for option on concatexpr (fix #22951) (#22964)
- Reduce code for returning and extra whitespaces on `return` (#22967)
- Allow unwrapping of `foo.bar as string`, where `foo.bar` is `?string` (fix #22960) (#22973)
- Add thread timing stats too, on `-show-timings -stats` (#22990)
- Patch missing `gettid()` on glibc < 2.30 (#22987)
- Fix array fixed on update expr and alias type to multi dimension of fixed array (fix #22971) (
  #22972)
- Fix sumtype with embedded struct of option field (fix #22984) (#22996)
- Fix autostr for interface with circular type (fix #23022) (#23026)
- Fix array.delete_many() codegen (fix #23024) (#23025)
- Fix callexpr or-expr codegen on const decl (fix #23029) (#23043)
- Fix struct update embed expr for fixed arrays (fix #22999) (#23040)
- Fix update expr with embed fixed array with multiple dimensions (fix #23048) (#23049)
- Fix cast interface value in match expr (#23068)
- Prevent too long lines in array initialisations (#23074)
- Fix smartcast codegen for msvc (#23084)
- Fix option codegen for accept IError value (fix #23076) (#23085)
- Fixed for in loop with generic fixed array (fix #23075) (#23101)
- Fix printing fn call of returning c struct value (fix #23104) (#23106)
- Fix array fixed comparison from fn return (fix #23071) (#23114)
- Fix array map to fixed array (fix #23116) (#23118)
- Fix codegen for returning different option alias type (fix #23087) (#23125)
- Fix for in for interface type (fix #23119) (#23127)
- Fix codegen for generic selector expr (fix #22974) (#23132)
- Fix different option alias type as fn arg (fix #23086) (#23131)
- Fix codegen for returning option reference from indexexpr (fix #23133) (#23139)
- Fix array fixed auto str on `-cstrict` (#23144)
- Fix codegen for array append on indexexpr (fix #23156) (#23160)
- Fix assert for alias to fixed array (fix #23149) (#23161)"
- Fix auto eq for fixed array (fix #23149) (#23169)
- Fix fixed array option cast with `none` (fix #23164) (#23168)
- Fix selector call with reserved c name (fix #23170) (#23175)
- Parser,checker,cgen,fmt: fix array fixed option initialization (`none`) (complete #23164) (#23176)
- Fix option fn with voidptr arg (fix #23170 for !=tcc too) (#23179)
- Fix missing validation for selector unwrapping + fix default `return none` for unwrapping (#23183)
- Fix assign optional aliases of fixed array (fix #23185) (#23188)
- Fix struct field init with optional fixed array (fix #23193, fix #23195) (#23199)
- Reduce RAM usage, by avoiding a .str() call, for the final string builder, containing the final C
  program, used to write it to a file (#23226)

#### vfmt

- Add support for comments inside `sql db { ... }` blocks (fix #22601) (#22602)
- Fix formatting fixed array size of struct member (#22815)
- Fix formating non-unsafe blocks with break line (fix #22900) (#22903)
- Fix shared receiver formatting (fix #23151) (#23153)

#### Tools

- ci: add benchmark_footprint_json_decode.yml and benchmark_footprint_json_encode.yml (#22592)
- Use a `~same~` label, when the results in `v repeat` are not different enough
- Allow for fast exiting in compare_pr_to_master.v through Ctrl-C (or any failed command)
- ci: fix failing jobs after 4ed9d13 (#22606)
- Discard the top 7 results for each 10 runs, from `v repeat` runs, done by compare_pr_to_master.v,
  to reduce σ on machines with more varied load
- Allow for `v repeat -N ./cmd/tools/vtest_test`, by adding a -N/--no_vexe_reset option to
  `v repeat`
- Show more details in compare_pr_to_master.v
- ci: fix failing musl jobs after 2684ef9 (#22667)
- ci: run `zizmor .github/workflows/paths_ci.yml` and fix reported issues (#22681)
- Show the full test output, on known flaky test failure with `v test folder/` (#22716)
- Change `v test` to allow for `// vtest hide_retries` so that retry_test.v can hide its own (
  deliberate) retries
- ci: rename one of the duplicate `main_test.v` files, to reduce false positives (workaround)
- Fix `v doctor` output for missing `cc`. Add a diagnostic line checking for `emcc --version` too
- ci: run `v fmt -w vlib/v/pref/should_compile.v`
- ci: reduce flakyness of cmd/tools/vcover/cover_test.v (workaround for a race condition while
  updating the OK tasks counter in `v test`)
- Improve the diagnostic output of compare_pr_to_master.v
- ci: add a problem matcher support, to get error/warning/notice annotations in V CI jobs (#22790)
- Bump default `v retry` timeout to 10 minutes, clarify the usage of its `--timeout` option.
- ci: fix Build V
- ci: silence compilation warning for bench_string_key_in_map_vs_string_value_in_array.v
- ci: fix vinix_ci.yml for latest Vinix commits (#22818)
- Improve output of compare_pr_to_master.v
- Use `v retry` in more places, that do network operations that can fail temporarily (#22836)
- Allow for `v download -RD URL/script.vsh`, to download `script.vsh`, then run it locally, then
  remove it, in a single command
- v.help: add topic for `v help retry`
- v.help: add help topic for `v help repeat`
- ci,v.help: work around -autofree bugs, fix `./v -autofree -o v2 cmd/v`
- ci: add .yml file for testing compilation of Larpon's Shy library and the Puzzle Vibes game (
  #22874)
- ci: check more compile flag combinations in puzzle_vibes_ci.yml
- Fix compilation of hw with vnew -> vold, in compare_pr_to_master.v
- ci: fix for `v build-tools`
- ci: check that more apps/modules do compile with -skip-unused (#22904)
- vet: make `v vet` produce a nicer note, including the offending files, instead of `file.v` (
  #22957)
- ci: extract the VTL&VSL jobs from v_apps_and_modules_compile_ci.yml to vsl_and_vtl_compile_ci.yml
- Make oldv aware of when to pass -no-parallel when bootstrapping V from v.c (fix #22990, part 2)
- markused: only add .vtest_ functions, *when* compiling _test.v files (#23003)
- Improve oldv compatibility for using new stricter C compilers like clang-18, to compile older V
  versions from 2020 and 2019
- Use -Wno-error=incompatible-pointer-types in oldv, which is more permissive than just
  -Wno-error=incompatible-function-pointer-types, and works with gcc too, not just clang
- Describe more precisely what commands are used by `oldv`, so it can fail early, with a meaningful
  error message, if they are not present.
- ci: fix ROADMAP.md checks (#23059)
- vrepl: shrink .repl inputs, so repl_test.v runs faster
- ci: update compile_v_with_vtcc.sh, enable its CI task again (#23063)
- ci: extract .github/workflows/compile_discordv.sh, enable its CI step again
- json2.decoder2: prepare decoder in json2 to be replaced by json2.decode2 (#23078)
- Let oldv fail early, when git fails to do network operations or checkouts
- ci: fix for `-cc tcc -no-retry-compilation`, do not use more complex constants, but functions in
  vlib/math/vec/vec2_test.v
- ci: fix option_fn_voidptr_test.v after a200c45
- ci: make the CI more robust, by retrying commands and `v download` instead of wget (#23196)
- ci: use `v retry -- v setup-freetype` to make the CI more robust against random network failures
- ci: change exec name for parallel cc
- ci: speed up again sanitizer runs (#23222)

#### Operating System support

- builder: change linuxroot repo URL to https://github.com/vlang/linuxroot
- ci: test -os linux cross compilation on macOS
- ci: test the cross compilation from macos to linux sooner, show more information
- ci: move the macos->linux check even higher, to make easier testing and diagnosing linuxroot
  update failures
- orm: cross compile pg to linux; openssl: make cross compile work
- ci: use `macos-14` instead of `macos-12` because
  of https://github.com/actions/runner-images/issues/10721
- ci: macos_ci.vsh
- ci: fmt macos_ci.vsh
- ci: use thew new macos_ci.vsh (github)
- ci: improve output of macos_ci.vsh
- ci: extract `ci/common/runner.v`, use it to simplify ci/macos_ci.vsh even more
- ci: fix spurious failures for printing_struct_with_thread_field.vv on windows
- net.http: ensure that http.download_file_with_progress/3 works (in a degraded mode), on windows,
  even without passing `-d no_vschannel`
- builder: fix cross compiling from linux to windows, when passing -g/-cg
- docs: update the documentation of the @[console] tag, add advice to use `-subsystem windows`
  instead
- Make compare_pr_to_master.v use /opt/homebrew/bin/gtime on macos, and a pure V fallback, not just
  for windows
- ci,thirdparty: enable MBEDTLS_THREADING_PTHREAD and MBEDTLS_THREADING_C only on Linux for now (fix
  windows CI)
- thirdparty: enable MBEDTLS_THREADING_C and MBEDTLS_THREADING_PTHREAD on FreeBSD too
- os: use _wputenv instead of _putenv to stay in sync with _wgetenv (fix changing env variables with
  non ASCII content on windows) (#22920)
- ci: avoid false positives for the existing PRs, by comment out the task
  `V self compilation with -usecache` on macos for now (#23145)
- ci: linux_ci.vsh; cgen: parallel-cc fixes
- ci: remove extra EOL from linux_ci.yml (#23187)
- Fix profile time on windows  (#23227)

#### Comptime

- Add `typeof(var).indirections` and `T.indirections` (#22805)
- Add `typeof(expr).unaliased_typ` (#22806)
- Allow sumtype init by variant comptime var `T(v)` / `SumType(v)` (#22664)
- Fix missing bool AttributeKind.kind (#23159)
- Fix comptime `T.methods`  with generic types and interface checking with `is` operator (fix
  #22721) (#22724)

#### Examples

- Fix some of the instructions in `examples/thread_safety/` (#22571)
- builder,pref: fix `./v -os linux examples/json.v` on macos (#22651)
- Add examples/assets/v.svg and examples/assets/v_16x16.svg
- v.comptime: fix compilation of `examples/veb/veb_example.v` with V compiled with tcc on macos
- ci: ensure that all examples can still be compiled, by `v` compiled with tcc on macos
- Add poll_coindesk_bitcoin_vs_usd_rate.v
- Simplify and reorder output of poll_coindesk_bitcoin_vs_usd_rate.v
- builtin: fix `v -skip-unused -cc tcc examples/hello_world.v` on *BSD
- net.mbedtls: bump mbedtls_ssl_conf_read_timeout value to 550ms (tested with
  `v run examples/net_t.v`)
- Add a cpu_features/ folder, with several examples, using SSE and MMX assembly instructions (
  #22645)
- v.builder: fix `./v -check -stats examples/hello_world.v`
- docs: add a small sumtype match example in the Match section too
- Add TextScanner .skip_whitespace/0, .peek_u8/0, .peek_n_u8/0, add
  examples/mini_calculator_recursive_descent.v (#23001)
- Reduce completion friction, when doing the very common `v run examples/hello_world.v` in a shell

## V 0.4.8

*28 Sep 2024*

#### Improvements in the language

- A new `implements` keyword for explicit interface implementation
- Allow multi return as fn argument (#21991)
- Define a default sumtype value (based on the first variant type) (#22039)
- Remove the obsolete .code and .msg fields of IError (#22066)
- Fix generic lambda type binding and resolution (#22083)
- Comptime support for traversing the method parameters with `$for param in method.params {` (
  #22229)
- Show missing variants in the sum type error
- A much better and detailed unmatched fn arg error
- Add support for `@BUILD_DATE`, `@BUILD_TIME` and `@BUILD_TIMESTAMP`, all using
  v.util.get_build_time(), and overridable through SOURCE_DATE_EPOCH (#22213)

#### Breaking changes

- Deprecate `x.vweb` and `vweb` in favor of `veb`, a faster, easier, and more stable framework.

#### Checker improvements/fixes

- Disallow static fn call when receiver type is unknown  (#21970)
- Fix sumtype checking for voidptr variant (#21955)
- Check comptime veb.html('index.html') (#21961)
- Check if a parent generic struct has concrete types or not  (#21962)
- Add support for static methods in `@FN` and `@METHOD`  (#21990)
- Add a deprecation warning for `const ()` groups (an error after 2025-01-01) (#22019)
- Improve `-d trace_checker` and error diagnostic information on compiler panics
- Add error when initializing sumtype with struct as first type (#22067)
- Add infix checks for nil  (#22045)
- Fix map generic fn arg passing (#22071)
- Disallow using a preexisting const name in a for loop, as either a key or value ident (#22108)
- Fix generic lambda type binding resolution (fix #22109) (#22115)
- Fix array alias (#22175)
- Restrict multiple union fields initialised at once with a nicer checker error, instead of
  producing an enigmatic error at cgen time (#22196)
- Fix compilation of vlib/v/slow_tests/assembly/asm_test.amd64.v (regression after dfc0c91)
- Add missing check for ref passing to non-ref (#22194)
- Check struct implements non interface type (fix #22200) (#22218)
- Suggest using the `@[_allow_multiple_values]` attribute, when declaring enums that have duplicate
  values (#22224)
- Check for duplicate interface names in the `implements` parts of struct declarations (#22230)
- Fix missing struct field type checking for type mismatch (ref vs non-ref in
  `mt sync.Mutex = sync.new_mutex()`) (fix #18088) (#21949)
- Fix fntype var marked as auto heap (#22290)
- Check array.delete() argument mismatch (#22307)
- Add missing check for duplicated items on in expr (fix #22305) (#22308)
- Disallow infix expr on left side of assign  (#22322)
- Fix array fixed return type for interface methods (#22320)
- Check arguments mismatch of array.sorted_with_compare() (fix #22327) (#22328)
- Add an error for returning an `any` value in pure V code (prevents invalid cgen) (fix #12623) (
  #22334)
- Cleanup the checking of array method calls (#22338)
- Fix voidptr type checking  (#21923)

#### Parser improvements

- Fix lots of parser panics, discovered through fuzzing with radamsa
- Improve the error for keyword `lock`, used as a variable name (#21937)
- Improve the error message position for invalid array attr keys (#21944)
- Fix const field str() (#21998)
- Update `@include` in templates, to work with relative paths & prevent recursive calls (#21943)
- Check fn call args without comma between them (related #22021) (#22075)
- parser,scanner,ast: make the scanner and parser more robust, by implementing more limits (
  preventing panics, discovered by fuzzing)
- Protect against too deep recursion in Expr.pos() calls
- Check too many layers embedded generic type (fix #22089) (#22091)
- Cache ident lookups for consts in ast Expr str (#22101)
- Improve Type and TypeFlag related operations (#22107)
- Fix parsing map value inside or expr (fix #12164) (#22180)
- Fix const field str() (#22192)
- Fix `.${var}` used in a template, compiled by `$tmpl()` (fix #22231) (#22270)
- Check enum method duplicated (fix #20924) (#22294)

#### Compiler internals

- scanner: guard against scanner panic, discovered by fuzzing in PR#22016
- v.builder: show the thirdparty object compilation commands too, when using `-showcc` (when the
  cache is empty)
- builder: allow for `v -dump-defines - -check cmd/v`, which is faster, because it can skip code
  generation
- Reduce allocations for the most common cases (#22142)
- transformer: add support for instrumenting the V compiler with `-d trace_transformer`

#### Standard library

- encoding.base58: fix notice for slice creation (#21935)
- gg: reset ctx.mouse_d? and ctx.scroll_? at the end of each frame (fix #21945) (#21946)
- builtin: v_segmentation_fault_handler signal_number i32
- builtin: fix 'aaaa'.split('aa') (fix #21936) (#21951)
- builtin: panic on trying to grow arrays with capacity bigger than 2^31, instead of overflowing
  a.cap (partial fix for #21918) (#21947)
- gg: add a note that Context.new_streaming_image has to be called after Sokol's setup
- gg: add more documentation comments for gg.Config (the parameters of gg.start and gg.new_context)
- regex: fix regex.split() (fix #16876) (#21953)
- json: increase test cases before enabling sumtype decode in all json libraries (#21958)
- gg: change the type of gg.DrawImageConfig.rotate from `int` to `f32`
- gg: deprecate gg.DrawImageConfig.rotate, in favor of gg.DrawImageConfig.rotation, improve the
  documentation comments (#21963)
- x.crypto.chacha20: make Cipher struct public (fix #21967) (#21968)
- tmpl: fix an extra newline in @for; builtin: some i64 fixes
- gg: add an optional size: parameter to the .draw_pixels and .draw_pixel methods (defaults to 1.0)
- sokol: update to match upstream at c0e0563 (#21971)
- Add support for `Any` in `decode_struct`, `encode_struct` and `to_any` (#21972)
- crypto.cipher: make Stream.xor_key_stream implementers require a mutable receiver (#21974)
- sokol.audio: fix `./v -cc clang-18 -gc none simple_bytebeat.v` (the audio depends on threads)
- time: `d`,`c`,`dd`,`ddd`,`dddd` pattern support for parse_format() (#22003)
- flag: add optional value description to string parameters (#22024)
- flag: add custom value descriptions for bool, int, and float flags too (#22032)
- flag: fix assigning to `@[tail]` field when no fields has been matched yet in `flag.parse[T]()` (
  #22043)
- crypto: add a crypto.pbkdf2 module (#22047)
- hash: add more methods to the hash.Hash interface, to match the ones in Go (#22001)
- arrays: simplify arrays.sum and arrays.reduce (#22076)
- x.json2: support @[skip] as well (#22077)
- builtin,thirdparty: fix compilation of libgc with `-cc msvc -gc boehm` (thanks to @Ekopalypse)
- stbi: change Image.data from voidptr to &u8, to reduce casts (#21977)
- time: update parse_format comment description in parse.c.v (#22104)
- vlib: add an `arrays.parallel` module, containing `parallel.run/3` and `parallel.amap/3`
  implementations (#22090)
- builtin: support `-d builtin_print_use_fprintf`, make the C fn declarations stricter (#22137)
- builtin: fix map.clear() not resetting map's metas and keys blocks (fix #22139) (#22140)
- builtin: fix incomplete m.clear(), allowing the map to have a duplicated entry for its first key (
  fix #22143) (#22144)
- builtin: fix m.clear() having different observable behavior to `m = {}`, after multiple iterations
  of setting keys and clearing (fix #22145) (#22146)
- builtin: fix bug in .clear() caused by sizeof(u32) being 4, not 2 (fix #22148)
- flag: add support for parsing `flag.FlagParser` style flags in `to_struct[T]` (#22152)
- flag: fix parse_bool_value() (#22160)
- flag: correct bool logic, add test (#22162)
- flag: fix parsing `flag.FlagParser` style short flags in `to_struct[T]` (#22172)
- gg: change the type of PenConfig.thickness to f32
- builtin: remove remaining references to v_calloc in function comments (#22179)
- builtin: remove string interpolation from panic/1, to be able to use tools like cbmc in more
  cases (#22182)
- flag: add a relaxed parsing mode, that turn flag match errors into `no_match` entries instead (
  #22191)
- encoding.binary: add `u16`/`u32`/`u64` -> `[]u8` conversion functions  (#22193)
- crypto.sha1, crypto.sha256, crypto.sha3, crypto.sha512: improve performance for non prod builds,
  by tagging the block_generic functions with `@[direct_array_access]`
- builtin: fix string.trim() (fix #13021) (#22205)
- crypto.bcrypt: reduce runtime cost for running bcrypt_test.v, by reducing the iteration count
- crypto.scrypt: add a new `scrypt` module to vlib/crypto (#22216)
- sync.stdatomic: add OpenSUSE paths for libatomic
- crypto.scrypt: add missing comment of source for test vector (#22222)
- json: allow passing an anon struct as a decode type (#22228)
- flag: fix parse_bool_value() with different order short args (fix #22176) (#22242)
- builtin: drop C in int.v (#22245)
- strconv: fix format_fl()/format_es() (fix #13210) (#22244)
- json: fix decoding of structs with embeds (#22264)
- crypto.rand: add support for convenient generation of a random big integer in the interval
  `[0, n)` (#22266)
- json: fix json encode/decode with embed support (#22277)
- io: add a BufferedWriter and supporting methods (#22265)
- vlib: add a go like `x.benchmark` module, that estimates automatically how many iterations are
  needed, to get a statistically significant result (#22215)
- math: document q_rsqrt
- io: make buffered_writer_test.v more robust
- builtin: enable GC lib on rv64 build (#22319)
- json: support null sum types in decode()
- crypto: ecdsa module (on top of openssl)
- bench: crypto/ecdsa.v
- math.big: fix `a + b` and `a - b`, when the signs are different, add more test cases (#22330)

#### Web

- Check for using comptime $veb.html()/$vweb.html(), without importing veb or vweb (#21957)
- net: add net.Dialer and net.Connection interfaces, abstracting the different types of connections,
  already supported by the V network stack (#21657)
- net.mbedtls: support Server Name Indication (SNI) (#22012)
- veb: extract constants into consts.v (#22132)
- vweb: mark vweb as deprecated in its README, recommending using veb instead (#22131)
- veb: fix `vweb_livereload` reference to `veb_livereload` (#22171)
- veb: fix a few minor errors in the README.md (#22177)
- net.mbedtls: store the client ip (for ipv4), shutdown on handshake failure, in .accept() (#22184)
- veb: implicit context
- veb: make implicit context work with custom user types
- net.websocket: use retrying on EINTR in Client.listen() (#22279)
- net: allow ipv6 address with brackets (fix #22313) (#22316)

#### Database drivers

- db.sqlite: add instructions for installing SQLite's amalgamation or development package, if it is
  missing

#### C backend

- Fix struct ref field with no ref structinit (#21932)
- Define a flexible vint_t type (32 bit int on 32 bit systems, 64 bit otherwise)
- Fix generic sumtype with repeated concrete type (#21948)
- Fix array.map with closure var fn (#22002)
- Fix generation of closures from methods on aliases (#22004)
- Reduce indentation level for generated defer statements
- Fix selector with interface var (#22006)
- Fix free method generation for option struct (#22060)
- Fix fixed array with default init (#22059)
- Fix for loop with array fixed returned from fn (#22069)
- Fix free method for option fields (#22070)
- Fix auto free method for option map (fix #22081) (#22094)
- Return early from autofree related functions, when -autofree is not used
- Fix shared object method call (fix #22121) (#22125)
- Fix array fixed initialization from map indexing (fix #22133) (#22149)
- Fix generic options with reserved ident (#22164)
- Fix struct field with default optional value (fix #11119) (#22167)
- Fix array of fns index call with embeded array index (fix #17381) (#22198)
- Fix match with mut cond variable (#22207)
- Fix code generated for indexexpr with complex assigning (#22203)
- Fix interface type generation for generic struct (fix #22186) (#22189)
- Fix wrong type of vint_t and const riscv64 (#22251)
- Fix code for C ident when ptr is expected (#22259)
- Fix C name mangling with inherited closure vars (fix #22262) (#22263)
- Fix codegen for alias to charptr passed as ptr (fix #9679) (#22271)
- Fix codegen for option fntype used in a match (fix #22278) (#22280)
- Fix option cast from fntype (fix #22283, #22284) (#22285)
- Fix codegen for method call on rangeexpr (fix #12610) (#22291)
- Fix operation overload for type aliases of fixed arrays (fix #22297) (#22304)
- Fix codegen for assign from unsafeexpr resulting fixed array (fix #22301) (#22309)
- Fix variadic arg var passed to another call which expects variadic (fix #22315) (#22317)
- Fix aliases of array insert(...)/prepend(...) (fix #22323) (#22324)
- Fix codegen for interface method call which returns a fixed array (fix #22326) (#22331)
- Add `asm` to c_reserved, fixes compilation of `struct Abc { @asm int }` (#22340)
- Fix interface method call after smartcast (fix #17056) (#22335)
- Fix codegen for address of range (fix #18528) (#22336)

#### vfmt

- Allow align threshold to be parametrized in calls to add_new_info (#21942)
- Fix and simplify align of struct fields (#21995)
- Fix alignment of enumeration types (#21999)
- Fix enum fields with one empty line (#22007)
- Fix fmt of enum fields with empty line (#22015)
- Fix alignment of struct init fields (#22025)
- Keep empty newlines in between interface fields/methods (#22040)
- Fix interface fields or methods with empty newlines (#22046)
- Fix enum/struct_decl/struct_init fields with empty newlines (#22051)
- Fix interface fields/methods alignment (#22055)
- Remove the prefixed module name of const names, that are in the same module (related #22183) (
  #22185)
- Fix import selective with interface implements (fix formatting part of #22200) (#22209)
- Add a test for fn with c binding type args (#22212)
- Fix formating a file in an oscillating manner (fix #22223, fix #22026) (#22232)

#### Tools

- Implement a `-repeats/-R N` option to `v repeat`, to eliminate another need for platform dependent
  scripting
- ci: add hub_docker_ci.yml, for building docker images (triggered manually for now) (#22302)
- ci: use `docker compose` instead of `docker-compose` (
  see https://github.com/orgs/community/discussions/116610) (#21992)
- vrepl: suppress the welcome message, if VQUIET is set (#21941)
- Make `v where` ignore .git/ folders (they contain binary files); let `-dir .` work recursively, so
  that `-dir vlib` works
- Sort the match results in the vwhere test, to make it less flaky (#22033)
- Add an amalgamate tool and description of usage (#22034)
- Add a few missing v command entries and their flags in `v complete` (#22041)
- Colorise the output of cmd/tools/show_ancient_deprecations.v, reduce false positives (#22048)
- docs: clarify the .precision specification section for string interpolation of floats (#22061)
- docs: add a copy code function (top/right copy icon) on doc examples (#22114)
- Allow passing parameters to fuzz_v_parser_with_radamsa.sh, so that it could be run in several
  processes from the same folder
- Use separate .autofuzz.log files too for the separate invocations of fuzz_v_parser_with_radamsa.sh
- Extract .github/workflows/run_sanitizers.sh to ease local testing with different options
- parser,ast: protect against more overflows/panics, by forcing early returns on deeply nested
  expressions and scopes (#22098)
- Improve the output of `v repeat command`, by coloring the `faster/slower` label
- Add diagnostic in `v repeat` for invalid combinations of -r, -i and -a flags
- Fix `v doc` truncating code blocks, that lack a specific language (fix #22017)
- v.util: add get_build_time/0, supporting https://reproducible-builds.org/docs/source-date-epoch/
- Fix `v doc` not converting `<s>` in plain code blocks into encoded html entities in its .html
  output
- ci: run `npx prettier --write **.yml`; ensure it is run on all .yml files, not just the ones in
  the .github/workflows/ folder
- docs: add implements keyword for explicit interface implementations (#22214)
- Make fast_job.v more robust (setup a custom PATH) and informative on fast.v failures (compile it
  with -g)
- Make fast.v and fast_job.v more self sufficient
- ci: add cache and trigger for pushes, in the Hub docker action (#22314)

#### Operating System support

- docs: streamline the installation instructions and notes for Windows and Ubuntu
- v.builder: fix errors in cstrict mode on OpenBSD with clang (#22154)
- thirdparty: fix compilation of programs using miniz.h on macos
- crypto.rand: fix compilation on macos with `-cc tcc -no-retry-compilation -gc none`
- thirdparty: fix compilation of thirdparty/mbedtls with tcc on macos m1
- v.pkgconfig: fix parser, when `includedir=` lines, had trailing spaces (fix `-d use_openssl` for
  openssl 3.3.2 installed through brew on macos)
- builtin: fix compilation with tcc on OpenBSD using libgc (#22234)
- docs: add FreeBSD in cross compilation section (#22249)
- v.builder: enable LTO for clang on OpenBSD (#22247)
- thirdparty: fix compilation of programs using miniz.h on OpenBSD (#22254)
- net: fix compilation on windows (use casts to int for net.error_eintr etc)
- net: use explicit int casts for net.error_eintr etc in the unix implementation too for consistency
  with the windows one

#### Examples

- Remove drag_n_drop.v from the list of examples, that are checked for visual differences with
  vgret, since it now uses the default gg font
- docs: add more C interop notes and examples (#21965)
- cleanup obsolete unsafe{} usages in examples/sokol/sounds
- cleanup & fix the sound produced by melody.v
- add a simplified bytebeat player to show how to use sokol.audio, and that does not depend on gg
- make `rotating_textured_quad.v` compile and run on Android (#21987)
- veb: change example description, to avoid repetitive wording (ease debugging of issue#22017)
- eval: fix `./v interpret examples/hanoi.v`
- add examples/ttf_font/draw_static_text.v, to make it easier to test x.ttf with different fonts,
  and texts
- make draw_static_text.v show the font name too, for easier comparisons
- prevent cliping of long font names in draw_static_text.v
- docs: add an example on how to use Options/Results, when returning multiple values from a
  function (#22099)
- add examples/gg/draw_unicode_text_with_gg.v, for easy comparison of how different fonts and
  unicode texts will look, when rendered by gg
- add examples/veb/websocket, to show how to use http connection upgrade to a websocket, from a
  `veb` route (#22128)
- migrate vweb examples to veb
- fix type in veb_example.v
- add `gc_is_enabled()` check to `2048` to prevent crash in Android emulator (#22274)
- make `gg/rectangles.v` Android friendly (#22275)
- make `gg/stars.v` run on android (#22276)
- examples,os: add an os.asset module, use it to simplify code in examples/, by removing
  `$if android {` checks (#22281)
- add a consistent background to flappylearning, shown when the height of the view is very high (on
  Android)

## V 0.4.7

*26 Jul 2024*

#### Improvements in the language

- Add support for `-d ident=value` and retrieval in code via `$d('ident', <default value>)`
- `-warn-about-allocs` for debugging allocations when using manual memory management
- `@[freed]` attribute for assign statements (for the above mode)
- Implement `&&=` and `||=` operators  (#21678)
- Improve C var args interop, allow for `fn f(some int, ...) {` (#21812)
- A new flag `-n` for skipping notes (similar to `-w` for skipping warnings)
- Cross compilation to FreeBSD

#### Breaking changes

**none**

#### Checker improvements/fixes

- Fix unknown fixed array size for `const n = int(sizeof(u64)); _ = [n]int{}` (fix #21544) (#21548)
- Fix checking of default field initialisations, that are part of unions of structs tagged with
  `@[noinit]` (#21587)
- Disallow sum type with `Result` variants (#21620)
- Add error for `field map` (i.e. a plain untyped map), used inside a struct (#21625)
- Fix missing concrete type checking on a generic type specifier (#21614)
- Fix missing option and result wrong type return type definition (#21626)
- Turn warnings for private fields into errors (#21296)
- Support nested labeled for statements (#21658)
- Fix the return type of overloaded operators, defined on aliases of primitive types (fix #21654) (
  #21663)
- Fix match expr with auto promote number (#21696)
- Fix sorting compare fn with mut reference parameter (fix #21662) (#21706)
- Fix `$if x {` condition, using `const x = $d('ident', false)` (fix #21709) (#21713)
- Fix generic variable resolution on generic func return assignment (#21712)
- Fix result call or_block with multi-statements (fix #21504) (#21717)
- Allow `\uxxxxx` in raw strings (#21724)
- Limit recursion in Checker.ensure_type_exists/2 to 40 levels (it is usually 4 or less) (#21734)
- Add error for `field [$d('x', 2)]int = [1, 2]!` (#21741)
- Fix nested if expr method call (#21773)
- Fix generic inference in if expressions used in assignments (#21781)
- Disallow nil in non-nil arrays and vice versa  (#21786)
- Check expr evaluated but not used (fix #21436) (#21816)
- Fix wrong receiver generic resolution with embed types (#21833)
- Check mismatch of fn call mut argument (fix #21857) (#21873)
- Fix global fixed array key resolution when it is a constant ident (#21900)
- Improve checks for embed in anon struct  (#21877)
- Fix builtin fn var resolving (#21899)
- Fix spawn when calling undefined function (#21906)
- Require enum values to be declared, before using them in other enum values (#21913)
- Check enum field value duplicate (#21920)
- Allow embed of type alias anon struct  (#21928)

#### Parser improvements

- Register selective import aliases as used (#21613)
- Allow multiple flag values in enum.from() for flag enums (fix #21569) (#21615)
- Disallow duplicate operator overload  (#21675)
- Support `[$d('s', 4)]int{}`, move resolving to method on `ComptimeCall` (#21701)
- Support `$d()` in fixed size array `struct` fields (#21731)
- Suggest using type alias when defining methods on non-local types (#21803)
- Sugggest map initialization with the correct syntax  (#21817)
- Fix parameter collision for generated `@[flag]` enum methods, with modules named `flag` (#21844)
- Fix high order generic fn resolution (#21871)
- Fix recognition of `mod.Enum.val` inside fn args (#21908)

#### Compiler internals

- tools,cgen,pref: add `-coverage` support + `vcover`  tool (#21154)
- v.utils: allow to set the names of the compared items, when diffing strings (#21650)
- v.pref: fix regression of command flags not working, when there is a subfolder, named after the
  command, in the current working folder (#21647)
- transformer: handle `enum_variant = some_const + 10` (fix #21777) (#21779)
- v.builder: print the suggestion for using `v xyz` instead of `v xyz.v` just once (#21801)
- v.builder: improve the C compilation output on cgen errors (#21885)
- v.scanner: use table lookups for very frequently done character checks (#21931)
- markused: mark explicitly all used array and map methods with `-skip-unused` (fix #21907) (#21914)

#### Standard library

- builtin,v: reduce overhead and memory usage for very frequently called methods (#21540)
- builtin: reduce allocations in s.index_kmp/1 and s.replace/2 (#21561)
- os: remove mut declarions for unchanged vars in `os_nix.c.v` (#21564)
- os: make minior improvement to C function semantics and related code (#21565)
- builtin: simplify splint_nth methods (#21563)
- toml: fix `@[toml: ]`, support `@[skip]` (#21571)
- builtin:  update `last_index_u8`, deprecate `index_u8_last` string methods, make consistent with
  `last_index` (#21604)
- builtin: implement a JS version of `string.split_any` (#21612)
- crypto: add a `crypto.sha3` hash and extended output functions (#21664)
- crypto.sha3: remove unnecessary return at the end of the write function (#21669)
- builtin: fix string.find_between(), when not found end string return '' (#21670)
- builtin: add string.camel_to_snake/0 and string.snake_to_camel/0 methods (#21679)
- cgen,x.json2: fix generic map decoding (#21704)
- encoding.base32: fix warning of implicit clone of array, by using an explicit unsafe block (
  #21728)
- vlib: simplify byte character conditions by using methods like is_capital, is_lower, is_letter
  etc (#21725)
- gg: add Context.draw_cubic_bezier_recursive/2 and Context.draw_cubic_bezier_recursive_scalar/9 (
  #21749)
- ci: fix deprecations_consts.out (the warning for math.max_i8 is now an error; it was deprecated
  since 2023-12-31)
- math: add divide_truncated/2, divide_euclid/2, divide_floored/2 and modulo_truncated/2,
  modulo_euclid/2, modulo_floored/2 (#21759)
- math: avoid unused calculations for math.modulo_floored/2 and math.modulo_euclid/2
- crypto.blowfish: apply `@[direct_array_access]` to very commonly used functions (#21771)
- encoding.binary: little_endian_f32_at
- arrays: add arrays.chunk_while/2, where
  `arrays.chunk_while([0,9,2,2,3,2],fn(x int,y int)bool{return x<=y})==[[0,9],[2,2,3],[2]]`
- sokol: reduce _SGL_DEFAULT_MAX_VERTICES back to 1<<17 (1<<22 in 811ac12, leads to ~140MB of memory
  usage for gg/minimal.v, instead of just ~38MB)
- vrepl: fix os.input() (#21811)
- Improve consistency and behavior regarding explicit mutability (#21566)
- builtin: add `pub fn arguments() []string {`; make `os.args` use it, remove edge case in cgen (
  #21852)
- builtin: support `-d use_bundled_libgc` to make it easier to debug/upgrade reliably libgc cloned
  from ivmai/bdwgc (#21869)
- time: increase http_header_string performance (#21894)
- builtin: add s.trim_space_left/0 and s.trim_space_right/0 methods (#21903)
- strconv,math.bits: eliminate bounds checking in commonly used routines
- arrays: fix arrays.fold, when the `init` value in the call, is an array (#21921)
- string: fix leak in replace_once

#### Web

- net.http: change default http.Server listening address to :9009, to avoid conflicts with tools,
  that start their own http servers on 8080 like bytehound (#21570)
- net.urllib: update parse host to allow for better error handling (#21602)
- net.html: quick workaround for a cgen problem for `const x = int(0x80000000)`
- net.http:  implement http.download_file_with_progress/2, saving each chunk, as it is received,
  without growing the memory usage (#21633)
- veb: update import name in docs (#21668)
- Add `m3u8` MIME type `application/vnd.apple.mpegurl` for multimedia playlists (#21688)
- veb.auth: use constant time comparison in compare_password_with_hash (#21693)
- net.http: correct `Response.status()` method comment, to indicate returning of a `Status` enum
  field, instead of struct (#21735)
- net: fix TcpConn.peer_ip/0 to only return the ip address, without the port number (#21831)
- Add mime type `text/x-vlang`, for `.v` and `.vsh` file extensions (#21851)
- net.conv: add conv.reverse_bytes_u64/u32/u16 (#21917)

#### ORM

- orm: fix subquery without where expr (#21598)
- orm: ilike for case insensitive text search
- orm: update readme with more specifics (#21697)

#### Database drivers

#### Native backend

#### C backend

- Fix printing of floating point values in asserts (#21538)
- Fix array fixed initialization on struct from call (#21568)
- Put the `Interface(unsafe{nil})` change for now behind -experimental (#21593)
- Fix indexexpr with orexpr (fix #21591) (#21592)
- Fix generic struct init when it is a reference &T (fix #21594) (#21596)
- Fix generated code for handling fn call with result/option return on match conditional (#21608)
- Fix missing call to a function returning option, when called inside a print (fix #21616) (#21623)
- Support a `-d no_bool` option, for cgen compatibility with the C23 language standard (since `bool`
  is a builtin type and a keyword in it) (#21637)
- Fix or expr with non option fn call return (fix #21660) (#21661)
- Generate pragmas for gcc-14, to make it more relaxed by default. Support `-no-relaxed-gcc14` for
  turning them off. (#21680)
- Fix spawn code generated when calling conditional function (fix #19352) (#21681)
- Fix comptime generic arg resolution (allow several different struct fields in generic functions
  using comptime) (fix #18110) (#21682)
- Fix dumping array of reference (#21694)
- Implement g.trace_last_lines/2 to help debugging cgen problems
- Support inc cond for c style for loop with alias types  (#21708)
- Fix fn call with mut reference args (fix #21265) (#21719)
- Fix auto dereference mut variable in if expr (fix #21309) (#21720)
- Fix smartcasting a reference to a sumtype value (#21730)
- Fix assert checking fn option ret with `none` (#21726)
- Fix generics map with the reference argument (#21737)
- Fix shortcircuiting of infix and/or expressions (#21740)
- Simplify in infix_expr_and_or_op() (#21745)
- Fix reference variable str() method call (#21753)
- Fix scope command when `$dbg` breakpoint is on or-expr (fix #21772) (#21747)
- Fix array fixed empty struct code generated on clang (fix #21761) (#21764)
- Allow alias to array fixed to be initialized like `[n]int{}` (#21785)
- Fix comptime call argument auto conversion for indexexpr (fix #15232) (#21796)
- Fix const name without main prefix in `-translated` mode (#21789)
- Fix closure variable with optional reference params (fix #21827) (#21829)
- Fix auto str for fn struct member (#21825)
- Fix option string struct member init with autofree (#21859)
- Fix fn mut argument of sumtype reference (#21874)
- Fix generic type init syntax for primitive types  (#21872)
- Fix missing `&` in string representation of `map[X]&Y` (#21890)
- Fix optional closure direct call (#21892)
- Fix wrong missing unsafe block checking when calling generic functions with @[unsafe] attr (
  #21898)
- Fix typeof(var.typ) with comptime $for variables (#21901)
- Fix enum with const value (#21919)
- Fix generic option/result reference return (#21922)

#### vfmt

- Allow single line `defer {}`, just like `or {}`
- Don't break `it` variable name in match expression function calls (#21600)
- Exit with error code if encountering diffs with `-diff` flag (#21603)
- Add fn_with_mut_ref_params_keep.vv (#21711)
- Implement wrapping function's super long arguments  (fix #15545, fix #21643) (#21782)
- Keep manual newlines after fn parameters in fn declarations, do not auto wrap (#21795)

#### Tools

- Fix spurious ending quote in the output of show_manual_release_cmd.vsh
- Dockerfile.alpine: update to alpine:3.20, add more tools like gdb, libunwind, gc, to ease
  producing and debugging static executable in more situations (#21583)
- Add `v download URL` for downloading single files, to avoid curl/wget etc, which are not available
  uniformly. (#21597)
- ci: use shebang with better portability in shell scripts, format shell scripts (#21605)
- Don't write vpm logfiles in CI runs (#21649)
- ci: make vmodules_overrides_test.v failures more informative
- Fix measurements for `./v repeat "./vold -o x project/" "./vnew -o x project/"`
- Make the summary output of `v repeat` more informative
- Disallow self referencing function alias types like `type FnType = fn(string) FnType` and
  `type FnType = fn (FnType) string` (#21733)
- vrepl: fix method call (fix #21788) (#21792)
- ci: restore v_apps_and_modules_compile_ci.yml (#21791)
- vrepl: fix output of the fn call (related #21792) (#21800)
- vrepl: fix variable name starts with print (#21806)
- v.pref: make pref_test.v be less sensitive on the specific C compiler used as a backend (#21813)
- vrepl: fix arbitrary script execute (#21818)
- ci: disable c2v_ci.yml temporarily, until it is fixed
- vrepl: lots of fixes in REPL
- Add a TOTAL line, to the output of -show-timings, to minimise the need for external tools on
  windows (#21847)

#### Operating System support

- veb: support sendfile() syscall on FreeBSD (#21541)
- os: use 1 instead of C.SW_SHOWNORMAL to workaround a cross compilation issue from linux to windows
- v.builder: minimise the amount of linked libs for cross compilation to FreeBSD
- v.builder: support downloading the FreeBSD cross compilation files on first use
- Add a test for crosscompiling hw, on linux and macos, to FreeBSD (#21553)
- vlib: make `./v -Wimpure-v -W test vlib/` pass on Linux (#21554)
- os: fix debugger_present() for non Windows OSes (#21573)
- ci: extend coverage, move app test from macos_ci to v_apps_and_modules_ci (#21584)
- gc: fix tcc on macos
- os.font: return the "segoeui.ttf" font, if its file exists on Windows (#21655)
- readline: fix s := read_line('Message\nName:') on unix/linux (#21930)

## V 0.4.6

*20 May 2024*

#### Improvements in the language

- Experimental `x.vweb` is now `veb`, the official and recommended way to build web apps in V. Built
  on top of pico.v.
- autofree: -print_autofree_vars command line flag for printing variables autofree couldn't free
- Add `@VMODHASH` comptime variable to store the commit sha of a V module (#21091)
- Fix sumtype support for option variant types (#21101)
- Utilize new diff functions in errors (expected/found) (#21431)
- Add @[_linker_section] for global variables

#### Breaking changes

- checker: disallow initializing private struct fields outside structs module (#21183)

#### Checker improvements/fixes

- Ambiguous expression notice for `& << >>`, similar to `&& ||`
- Disallow using aliases of ?Type as !Type (#21128)
- Fix option checker arg validation for ptr passing on non expected ptr (#21087)
- Optimize option and result type check, add more typinfo to error details (#21105)
- Move error handling for `any` type to the checker to resolve parsing issues (#21146)
- Move error handling for user defined type duplicates to the checker to resolve parsing issues (
  #21147)
- Detect redundant ref when assigning call expr with ref return (#21141)
- Fix multi return using nil and voidptrfix (fix #17343) (#21144)
- Fix C struct embedded init fields checking (#21137)
- Remove resolved vfmt workaround and TODO (#21175)
- Move more match validation from the parser into the checker, add error for match without
  branches (#21181)
- Improve the error message for an unknown type (#21207)
- Allow passing `none` to `fn f(arg ?&Type) {` (fix #21213) (#21231)
- Fix -parallel-cc regression (part 1, workaround .filter(fn[c]) used in checker/orm.v) (#21238)
- Detect and error on unreachable code in loops, after `continue` and `break` statements (#21294)
- Disallow `Result` callbacks functions like `map/filter/all/any` (#21055)
- Fix missing check for or expr on string interpolation (#17566)
- Allow pass array as mut param to spawn fn (#21283)
- Turn array assign warning into error (#21341)
- Ignore last semicolon on or-expr (#21361)
- Disallow structs with `@[params]` attribute as mutable function parameters (#21206)
- Set auto Return pos correctly; cgen: autofree fix for optional returns
- Disallow invalid ptr operations  (#21515)
- Fix wrong checking for heap struct (#21511)
- Allow alias enum flagged to have bit operations  (#21532)
- Simplify, utilize pref.vroot (#21096)
- Fix option interface member checking when `none` is passed (#21509)

#### Parser improvements

- Fix option as possible match case for sumtype (#21079)
- orm: disallow invalid infix for where clause in `delete` and `update`  (#21113)
- Fix case of falsely registering imports as used, remove unused imports (#21156)
- Remove redundant comments_mode field (#21198)
- Update file path fields; use more expressive name for file path, remove obsolete `file_name_dir`
  field (#21202)
- Add missing docstrings for vlib/v/ast/comptime_const_values.v functions (#21219)
- Allow struct init on `for in Iterator{} {` (fix #21179) (#21282)
- Fix `for x in Iterator{} {`, when there are no field initialisations (#21333)
- Add check for result type on chan init (#21363)
- Fix comptime panic for `$tmpl("x.html")`, when the template file contained % at the end (#21402)
- Parse string and array typ idx of `ScopeVar` and `Ident` (#21523)

#### Compiler internals

- v.util: use tmp instead of cache dir for temporary diff files (#21075)
- v.util: fix module lookup if module import parts end with the word `modules` (#21083)
- v.util: update `githash` to be able to get the githash of every passed project (#21178)
- v.util: improve detection for opendiff when automatically searching difftools (#21241)
- v.util: improve color_compare_files (#21247)
- v.util: improve find_diff_cmd: don't add spaces to result without env opts (#21242)
- v.util: fix diff coloring, add test (#21260)
- v.util: polish off diff utils after recent updates and fixes, add doc comments to pub fns (#21275)
- v.builder: suggest using `v wipe-cache`, when the object files are not recognized
- pref: be more conservative when generating code using `-cross`, allow for `$if cross ? {`
- builder: use cc enum in CcompilerOptions, fix cc detection, enable cc guessing without prod flag (
  #21370)
- pref: fix version flag handling (#21377)
- pref: make minor performance related changes / simplify (#21379)
- builder: simplify generic cc detection (#21380)
- pref: extract architecture related code into `arch.c.v`; rename `pref.c.v` to `pref.v` (#21387)
- pref: update `os_from_string`, add missing `qnx`, remove deprecated wasm options that used `-`
  instead of `_` (#21390)
- v.util: rewrite diff module, deprecate old functions (#21403)
- v.util: fix color when auto tool is `diff` (#21435)
- v.util: make diff_test.v more robust to the color settings for the chosen local diff tool
- v.util: fix performance with `v test-cleancode`, when a slower diff tool is installed (#21447)
- v.util: remove fast path in `diff.compare_text` (#21458)
- v.pref: error for `v file.v --unknown-option` (#21391)

#### Standard library

- builtin,dlmalloc: fixes for `v vlib/v/gen/c/coutput_test.v` for gcc14.1, which is stricter
- Min window width and height
- builtin: str.last_index(); pref: hide-auto-str;
- toml: update the alexcrichton and BurntSushi repos to their successors toml-rs, and toml-test,
  record new exceptions (#21152)
- breaking,vlib: update handling of imports whose symbols are not directly used in imported file,
  remove `pub const is_used = 1` workarounds (#21160)
- json: allow `i32` decoding and encoding (#21162)
- json2: add ability to decode arrays (#21163)
- json2,checker,toml: allow field.typ compile-time checking with MatchExpr and add array of option
  checking (#21171)
- gg: draw_text with custom fonts
- x.json2: add a way to decode an array (#21186)
- os: clarify some doc comments (#21209)
- os: fix double free in os.get_raw_line() (used by os.input), with `-autofree` (#21204)
- time: extract Duration related code into duration.v (#21229)
- builtin: implement an `at_exit(cb)` wrapper for C.atexit (part 1) (#21254)
- os: format readme, fix markdown inside html (#21286)
- time: update unix time acces, fix issues related to deviating unix times (#21293)
- vlib: refactor empty string checks to use `s == ''` or `s != ''`, instead of `s.len == 0` (#21300)
- cli: update `command_test.v` (#21307)
- cli: extend control over defaults (#21308)
- thirdparty/sokol: bump _SGL_DEFAULT_MAX_VERTICES and _SGL_DEFAULT_MAX_COMMANDS again; mark them
  with `__v_ start` and `__v_ end`
- sync: add Gentoo paths for libatomic
- sync.stdatomic: add flag lines for gcc 14 too
- gg: make `PenConfig` fields public (#21353)
- builtin: fix undefined read s[0], from ''.is_lower() and ''.is_upper() in c7af2c2
- builtin: fix empty string lower / upper assert (#21358)
- cli: simplify flag parsing (#21392)
- os,runtime: workaround for v.c generation instability
- datatypes: fix for set `-` operator, union and intersection, now they no longer change the
  receiver (fix #21315) (#21362)
- sync.stdatomic: add paths for compilation with musl on Gentoo (#21400)
- os: fix os.execute stderr redirection (fix #20986) (#21404)
- time: fix the string representation of a negative Duration (#21407)
- cli: make program outputs using the cli module testable in `cli/testdata` (#21456)
- math.unsigned: permit _ separators in Uint128 decimal strings passed to uint128_from_dec_str (
  #21461)
- cli: fix default flags when their command equivalents are disabled (#21469)
- toml: simplify `decode_quoted_escapes` (#21472)
- os: fix join-path (#21425)
- builtin: simplify MessageError.msg() (#21524)
- all: replace usages of C.atexit(cb) with `at_exit(cb) or {}` (part 2) (#21263)
- math.unsigned: fix some Uint256 bugs and add tests (#21528)

#### Web

- Update `mbedtls` to latest compatible version v3.3.0 (#21118)
- veb.auth: a minor find_token fix
- Improve descriptions (#21155)
- ci: change listen ports in vweb_should_listen_on_both_ipv4_and_ipv6_by_default_test.v for both
  vweb and x.vweb, to reduce probability of network errors
- ci: mark both vweb and x.vweb versions of
  vweb_should_listen_on_both_ipv4_and_ipv6_by_default_test.v as flaky
- breaking,net.ftp: allow to choose a different port than port 21 (change FTP.connect to accept
  `host:port`, not just a `host` address) (#21185)
- x.vweb: accept query params as method arguments (#21201)
- net.http.file: support index_file (`index.html` by default), and auto_index (true by default)
  parameters to file.serve()
- veb: copy x.vweb to veb, and make it work with comptime
- ci: fix the ubuntu-docker-musl job by skipping veb_app_test.v
- pref: support a shortcut: `v -http` for `v -e "import net.http.file; file.serve()"` .
- net: add a .port()! method for net.Addr (#21412)
- net: improve error message in .port()
- picoev: handle `EAGAIN` or `EWOULDBLOCK` quietly (#21480)
- net.unix: remove debug/trace eprintln (#21517)

#### ORM

- Add error for unchecked option multi return types, fix undefined behavior (#21106)

#### Database drivers

- db.mysql: fix invalid memory access in exec_one for returned rows with NULL fields (#21317)

#### C backend

- Enable autofree for option (#21051)
- Force C struct types which does not implement str() to be passed as ptr (#21054)
- Improve diagnostic information for ORM queries with invalid types
- Allow static call on generic type (#21071)
- Fix code generation for a struct field, having a type of fixed array of options `field [5]?Type` (
  #21082)
- Add the `_M_ARM64` macro to endianness check (#21109)
- Fix return code when returning interface result type (fix #21115) (#21130)
- Fix const initialized with array (#21131)
- Fix infix array heap comparison (#21145)
- Fix C struct sumtype support (#21129)
- Add `autofree` comptime check (#21197)
- Fix comptime `$if !autofree {` (#21218)
- Allow `for mut v in [12, 13, 14] { v+= 2 }`  (#21237)
- Allow op overload for type with generic parent  (#21262)
- Optimize .map(), .any(), .filter() and .all() when using closure (#21256)
- Fix `none` passed to a generic option cast expression (fix #21215) (#21276)
- Fix `-fsanitize=undefined` used with `[]int{}.sort()` (#21331)
- Fix `myarr [1]C.mytype` fixed array fields, for `pub type C.mytype = voidptr` (#21266)
- Fix comptime ref argument passing (#21335)
- Use the real C line number instead of `#line 1000000 ...` in the C footer with `-g` (#21388)
- Fine tune the line count reset for the C footer (fix off by 1 error in 00dd0bf)
- Fix array.delete_last call generation (#21439)
- Fix option ptr unwrapping (#21415)
- Fix C struct option alias printing (#21496)
- Handle auto deref var for index when the array element is an interface or a sumtype (#21491)
- Fix C struct init when it has default expr (#21510)
- Fix sumtype field naming (when they are the same as a C keyword) (#21527)

#### vfmt

- Update determining of struct field comments (#21066)
- Inform about invalid interop function bodies instead of removing them (#21070)
- Parse methods on JS interfaces, write JS method bodies (#21088)
- Improve module detection when formatting imports (#21134)
- Don't change paths when formatting imports (#21148)
- Use fixed size array for max_len const (#21140)
- Simplify const name formatting (#21143)
- Improve import processing, add test (#21172)
- Fix duplicates remove import comments (#21177)
- Extend import import alias reference map for submodules (#21200)

#### Tools

- doc: fix vup/vself replacement scripts (#21092)
- Prevent module updates during `v build-tools`, when VTEST_SANDBOXED_PACKAGING is set (#21094)
- ci: update the reference to the v-analyzer repo
- ci: retry all setup commands that need network access, till they succeed (so the CI jobs have less
  false positives) (#21103)
- changelog: escape `@NAME` entries, to avoid mentioning unrelated github accounts
- Add `v retry apt update`, intended to replace the retry.sh script, for more robust CI jobs (
  #21104)
- vpm: show the final path where a module is installed, improve color contrast for white on black
  terminal sessions
- vet: print help when passing no files or `--help`/`-help` flag after vet command (#21108)
- Fix `v build-tools` (it skipped all tools in subfolders of cmd/tools/ after 6a4f293) (#21120)
- .gitignore: ignore generated .NET files in bench/vectors (#21136)
- vet: optimize performance for path detection, when vetting files (#21139)
- vet: allow to overwrite excluded dirs (#21142)
- ci: increase wait time for the xvfb check, to reduce the chance of false positives
- Fix `v run cmd/tools/measure/parser_speed.v file.v`
- Add `v run cmd/tools/measure/fmt_speed.v file.v`
- ci: move build step for VPM site, into apps and modules ci, add concurrency config (#21191)
- tools.vpm: debug-log to `$VMODULES/cache/vpm.log` if not running in debug mode (#21192)
- vpm: optimize performance by adding filter when cloning (#21216)
- vdoc: don't add _docs directory when an out path is specified (#21233)
- ci: prefer dedicated tiggers for platform workflows, so sporadic fails can be retried quicker (
  #21251)
- v.util: improve code related to diff tool specified via environment, add check if the diff tool
  exists (#21240)
- vpm: check for git version before adding `--also-filter-submodules` flag (#21259)
- ci: add logging to .github/workflows/retry.sh
- Revise `vtest-self.v`: remove dead paths, fix json2 essential test path (#21267)
- Add check for unavailable files in vtest (#21272)
- ci: reactive app prod builds (#21295)
- ci: add a m1 runner for testing the prebuilt zips too
- ci: add workflow_run: event in prebuilt.yml
- ci: simplify prebuilt.yml, make it usable for manual runs too
- vpm: fix regression, so `v install sdl && v run ~/.vmodules/sdl/setup.vsh` works again
- ci: fix outdated_test.v (--unshallow is not needed now)
- ci: continue testing independent V apps, even if one fails, to get feedback for breaking changes
  faster (#21302)
- ci: optimize apps and modules (#21303)
- ci: test `v ~/.vmodules/sdl/setup.vsh`, to prevent future vpm regressions (#21306)
- ci: prevent unintended deployment workflow steps (#21313)
- Add a 2024.html page to https://fast.vlang.io/
- vdoc: rewrite and extend vdocignore (#21314)
- ci: fix the commit labels for the vc repo
- Support `v run cmd/tools/oldv.v --show_VC_commit weekly.2024.03`
- ci: use latest upstream `discord.v` in apps and modules test (#21322)
- vdoc: remove obsolete entries from `.vdocignore` (#21320)
- v: update linguist languages, add .vdocignore (#21321)
- ci: update deployment workflow (#21323)
- Allow for selectively running `v test-self vlib/` and `v test-self cmd/` (#21326)
- Rewrite test-self arg handling (#21327)
- ci: restore `v install elliotchance.vsql` in v_apps_and_modules_compile_ci.yml
- ci: use `v retry -- cmd` to replace `.github/workflows/retry.sh cmd`, where possible in
  `v_apps_and_modules_compile_ci.yml` (#21336)
- ci: update workflow conditions (#21338)
- Improve `v symlink -githubci` diagnostic message, when used outside CIs or with sudo (#21340)
- ci: update detection of workflow cancellation scenarios (#21342)
- Fix compiling vwhere with `-cc gcc -cstrict` (#21347)
- ci: remove the separate `-gc boehm` job (since `-gc boehm` is the default now) (#21352)
- ci: add a separate cmd/tools testing job (#21344)
- Update fast.v and fast_job.v to update docs.vlang.io and fast.vlang.io on each commit to master.
- Make fast.v more robust to independent remote changes in vlang/docs
- Utilize environment specific files for vsymlink  (#21360)
- ci: update `binary_artifact.yml` (#21364)
- ci: add docker to tools workflow, update ignore paths (#21368)
- ci: split up vsl / vtl run, reducing the tool change CI time from ~19min to ~10min (#21372)
- ci: fix binary_artifact.yml (#21373)
- Refine `check_os_api_parity.v` (#21371)
- ci: update native backend ci matrix (#21375)
- ci: update symlink ci, add matrix (#21376)
- ci: workaround defer codegen failing with nested if blocks and -cstrict in vdoc_file_test.v
- ci: update detection of accidentally added gpl licenses (#21384)
- ci: set cancel-in-progress to false in bootstrapping_ci.yml to avoid false positives
- ci: do trigger bootstrapping_ci.yml periodically, but just on changes
- ci: speed up bootstrapping_ci.yml, by using the default tcc when possible
- ci: update `bootstrapping_ci.yml` trigger paths (#21394)
- ci: pass a good commit to oldv.v in `bootstrapping_ci.yml` (#21393)
- Be more verbose when doing `v up` in V folder produced by extracting a .zip release file
- Exclude thirdparty/tcc from the git clean operation, that vup does in case of a missing .git
  folder
- Protect from cleaning during `v up`, only ./v , not any matching folder
- Use proper ignore/exclude patterns in the git clean, that `v up` does
- Use more meaningful names in vup.v
- Be verbose, when a git commands that `v up` executes fails
- ci: add a v-up-works-ubuntu job, to ensure more robust `v up` runs (#21401)
- ci: ensure v master is available when trying to check out its commits to build oldv (#21414)
- Rewrite vet error handling (improve parser performance extend vvet) p1 (#21417)
- Move dynamic const array check from parser into vet (#21423)
- v.help: update help for `fmt` (#21430)
- Move array_init_one_val checks from parser into vet (#21422)
- Remove `vet_errors` and `vet_notices` from parser (#21424)
- ci: temporary fix for gitly compilation
- Remove vetting for spaces after / before parens (#21437)
- Add `.github/workflows/show_manual_release_cmd.vsh`, to make cross platform testing of the release
  process easier
- ci: merge docker_alpine and docker_ubuntu workflows in `docker_ci.yml` (#21446)
- Move now obsolete vlib vet module to cmd vet (#21445)
- Use `parse_file`, remove `parse_vet_file` (#21444)
- ci: update binary artifact workflow, add matrix (#21378)
- ci: add workflow_dispatch: to gen_vc_ci.yml
- ci: fix vinix_ci.yml by using `./v symlink -githubci` in vinix_ci.yml
- ci: port changes from Vinix's check.yml at 8231e569 to vinix_ci.yml
- tools.vet: move error methods to `vvet/errors.v` (#21449)
- ci: reduce false negatives for tcp_test.v, retry it 3 times before failing
- Improve performance of `v test-cleancode` and `v fmt -inprocess -verify .` (#21450)
- Make `./v symlink` work platform independent in CI (part 1) (#21453)
- ci: replace .github/workflows/retry.sh usages in the CI with the shorter `v retry --`, move
  `v test-cleancode` upwards to save time for unformatted PRs (#21452)
- Capitalize information output of `v up` (#21464)
- ci: use `v symlink` without `-githubci` for regular symlinking (#21455)
- ci: add a linter for the .yml workflow files (#21459)
- ci: update symlink ci, extend tested cases (#21466)
- tools.vet: update diff comparison in `vet_test.v` (#21457)
- Call mkdir_all before set_output_path to avoid a vpm panic when ~/.vmodules/cache does not exist (
  #21463)
- ci: make issue template title consistent, fix linter error regarding labels (#21460)
- tools.vet: reduce nesting in `vet_fn_documentation`, skip vetting empty lines (#21465)
- Print info to use v symlink instead of `v symlink -githubci` (#21471)
- Move _test.v files for vdoc at the same level (#21473)
- ci: update the helper script, for getting the most recent sqlite-amalgamation-3380200.zip (#21474)
- vdoc: fix handling of .vdocignore files in subdirectories (#21514)
- ci: run build-module-docs, when changes to the source of the `v doc` tool happen too
- ci: use g++ not g++-11 in misc-tooling (g++-11 can not be found and installed on the CI runner
  anymore for some reason)
- ci: update g++ to g++-10 in other_ci.yml, add workflow_dispatch: trigger for easier local future
  diagnostic
- vdoc: improve vdocignore file handling by walking all .vdocignore sub-paths in IgnoreRules.get,
  add test (#21521)
- ci: run `v fmt -w cmd/tools/vdoc/vdoc_test.v`
- ci: make sure that unformatted code in just cmd/ is not allowed
- ci: mark again tcp_test.v as flaky (it had 3 unrelated failures on the CI over the last week)
- v: vet for empty string conditions (#21529)
- tools.vet: add notice for empty strings conditions (#21421)

#### Operating System support

- ci: improve test robustness on windows (#21116)
- v.pkgconfig: add pkgconfig path `/usr/libdata/pkgconfig` for FreeBSD base packages (#21151)
- v.util: add diff tool color support detection (tested on linux and freebsd) (#21244)
- v.util.diff: return diff options with the diff command for FreeBSD/OpenBSD (#21271)
- v.pkgconfig: fix load_paths with `;` split char on windows (#21291)
- Fix vpm on macos, when using the bundled git executable (#21292)
- ci: fix the bundled tcc for macos arm64 (#21299)
- ci: update the runner for build-macos-arm64 to `macos-14` too, so it runs on M1
- Fix hot code reloading on windows (#21351)
- Fix building vpm on the FreeBSD instance, that runs fast.v
- Fix `v install` for the FreeBSD instance that updates docs.vlang.io .
- ci: use macos-13 for cross_ci.yml to force the old non m1 runner
- v.builder: update macos->linux cross compile message (~22MB -> ~77MB)
- v.pref: fix new pref test on FreeBSD (#21385)
- ci: stop earlier on vc/v.c files, that may break on systems != linux (#21397)
- Fix compilation on macos-arm with `-cstrict`; run macos ci also on the arm runner (#21408)
- ci: use `v` instead of `./v` in the platform linux/macos/windows/_ci.yml files (#21454)
- ci: add a retry to vcreate_init_test.v (it is sporadically flaky on macos)
- sync,os,thirdparty: fix cross compilation from macos to windows (#21484)
- os: rename os_structs_stat_windows.v to os_structs_stat_windows.c.v to fix
  `v -Wimpure-v -os windows vlib/os/os_stat_test.v`
- Default to `-cc clang` on FreeBSD in `cmd/tools/vtest_test.v` (#21534)

## V 0.4.5

*20 March 2024*

#### Improvements in the language

- Add map update-init syntax: `new_map := {...old_map, 'k1': 1, 'k2': 5}` (#20561)
- Improve coroutines, Photon vcpu creation, coroutines + GC fixes (#20549)
- Update Boehm GC libs/headers to the latest version 8.3.0 (#20772)
- $dbg statement - native V debugger REPL (#20533)
- Implement `@[_linker_section]` attribute (#20629)
- Enable `@[export]` for global variables too (#20649)
- Add callstack support on v.debug (#20680)

#### Breaking changes

- sokol: the sokol wrapper was updated, to match its upstream version at commit 058a4c5, several of
  its APIs no longer exist
- templating.dtm: compile_template_file is no longer public
- v.trace_calls: `pub fn on_c_main() {`, is now `pub fn on_c_main(should_trace_c_main bool) {`
- v.transformer: Transformer.fn_decl is now Transformer.fn_decl_trace_calls
- x.vweb: Context.redirect(url string, redirect_type RedirectType) is now Context.redirect(url
  string, params RedirectParams)

#### Checker improvements/fixes

- Check invalid lambda expr (#20461)
- Fix comptime if with comptime smartcast (#20466)
- Fix anon struct init with const fields (fix #20452) (#20463)
- Disallow `option` or `result` return type, for infix operator overloading (#20494)
- Cleanup the const variable evaluate for fixed array fields of structs (#20503)
- Fix missing check for struct initialization with `@[noinit]` attribute, through using `T{}` (
  #20516)
- Fix mark methods into used-list, when generics as receivers (fix #20509) (#20527)
- Modify comments on generic receiver type storage (#20539)
- Fix checking give const map as default or init value to struct fields (fix #20512) (#20546)
- Fix return map index with or_block (#20544)
- Cleanup the generic tests (#20553)
- Fix `@[deprecated]` attribute for consts (fix #20523) (#20550)
- Cleanup in method_call() (#20554)
- Disallow `non_opt_array << optvalue` (#20573)
- Fix non dereferenced enum in match statements (fixes #10045) (#20591)
- Fix .variant smartcast on non-comptime variables (#20575)
- Disallow static maps: `mut static x := map[string]int{}` (#20596)
- Allow `#define X` and `asm riscv64 {}` blocks in .v files, with `-freestanding` (make embedded
  usecases easier)
- Add cast overflow checks (#20641)
- Disallow assigning none to _ (#20646)
- Fix checking for option matching with non-option (#20673)
- Disallow `(x) := 10` (#20695)
- Disallow `none` as match cond (#20688)
- Fix comptime ident checking on defer stmt (fix #20719) (#20723)
- Add error for `x as Y.field`, suggesting using `(x as Y).field` instead for clarity (#20725)
- Disallow sum type holding alias ptrs (#20786)
- Optimise out calls to `arg_typ_sym.embed_name()` when there are no errors (#20820)
- Fix if branch option type mismatch (fix #20809) (#20830)
- Fix auto deref arg when fn expects ref (#20846)
- Fix struct field init with generic fn variable (fix #20847) (#20878)
- Cleanup in assign_stmt() (#20880)
- Check assigning immutable reference struct field (fix #20814) (#20883)
- Fix struct field init with generic anon fn (add the test from #18294) (#20888)
- Fix checking match branch call expr twice (#20910)
- Support `Flags.bit ^ Flags.bit1` and `~Flags.bit` (flagged enums) (fix #20925) (#20929)
- Fix some specific interface generic inference within generics struct and method (#20932)
- Remove notice when shifting signed int for `@[translated]` (#20935)
- Silence "assigning 0 to a reference field" and "uninitialized fn struct fields" notices for
  `@[translated]\nmodule ...` files (#20938)
- Fix missing check for interface cast of option type (#20961)
- Silence more warnings for `@[translated]` files (#20964)
- Fix comptimeselector passing to generic argument (#20985)
- Remove unnecessary string interpolation in deprecation method calls (#21007)
- Disallow void return value lambdas in array.map method calls (#21011)
- Cleanup and simplify `check_ref_fields_initialized` methods (#21016)
- Cleanup and simplify struct processing p1 (#21009)
- Add support for deprecation messages for structs and struct fields (#21017)
- Cleanup and simplify struct processing p2, extend test (#21025)
- Fix undefined reference to interface struct field regression (after #21025) (#21030)
- Add test for interface embedding and interface with erroneous implementation (test related to
  #21030) (#21033)
- Disallow `Optional` and `Result` high val in a `for x in low..high {` loop  (#21043)
- Fix missing incompatible pushval type for chan <- operator (#21040)

#### Parser improvements

- Fix close_scope() missing, when field.name is `sort` or `sorted` (fix#20436) (#20485)
- Check non-generic interface defining generic method (#20545)
- vast,ast: output map init update expression (#20574)
- Implement `MyEnum.from(1)!` generic static method (#20411)
- Fix `MyEnum.from(0)!`, implement `MyFlaggedEnum.zero()` (#20623)
- vfmt,parser: keep the original import name in ast.Import, and use it without modifications for
  paths unders ~/.vmodules
- Allow double quotes in `@include` template directives (#20628)
- Fn type declaration does not check already registered name (#20732)
- Fix global const ordering with string inter literal (fix #20760) (#20770)
- Disallow option alias with option parent type  (#20769)
- Make Scope.find methods more robust, when called on default initialised
  `scope &Scope = unsafe { nil }` fields (#20774)
- Fix parsing of cgen.v, in normal mode, when the table is empty (no files in `builtin` are
  preparsed) (fix #20606) (#20611)
- Fix infinite loop in Parser.sql stmt in `-silent -print-watched-files` mode (used by `v watch`) (
  #20873)
- Disallow defining map key more than once  (#20905)
- Fix formatting comptime if expr, after inc expr (fix #20927) (#20931)
- Fix for comptime with fully type name (fix #20948) (#20988)
- Allow lock prefix instructions and numbered reg in inline asm blocks (#21022)
- Add better error for mut variadic fn argument  (#21063)

#### Compiler internals

- v.util: make launch_tool failures more detailed (for the `Text file busy; code: 26` case), bump
  tool_recompile_retry_max_count from 3 to 7
- v.util: make launch_tool more robust, when multiple `v -b js file.v` commands are run at the same
  time (all trying to recompile the JS backend program) (#20631)
- builder: allow for
  `./v -freestanding -cc riscv64-elf-gcc -d no_main -no-builtin -no-preludes -showcc -keepc x.v`
- pref: support file_notd_freestanding.v + file_d_freestanding.v, remove dependency to `os`, of $
  embed_file(), when compiling with -freestanding (#20712)
- v.builder: reduce the default noise from successfully rebuilding cached thirdparty object files
- pref: allow fetching the photonwrapper .so (for the coroutines) with curl too, or print details
  for manual download (#20855)
- scanner: disallow a shebang line, that is not at the top of a file (#21029)
- strings.textscanner: fix off-by-one error in skip method (#21045)

#### Standard library

- x.crypto.chacha20: speed up the core functionality of the ChaCha20 stream cipher (#20470)
- log: enhance log time format setting (#20484)
- encoding.csv: add a new utility fn `new_reader_from_file/2` (#20530)
- readline: add completion support (#20559)
- builtin: add `is_hex()`, `is_int()`, `is_bin()`, and `is_oct()` methods to the string type (
  #20540)
- builtin: add empty string verification for the new string .is_oct() etc methods, suggested on PR
  #20540 (#20564)
- json: fix struct with option enum field (fix #20597) #20597
- x.json2: fix panic on calling json2.decode of an optional enum (fix #20593) (#20603)
- vlib: add a compress.zstd module (#20616)
- io: ensure BufferedReader.read_line() returns `io.Eof`, instead of `error('none')` (#20619)
- log: add support for l.set_short_tag/1 (#20652)
- Update error checking for new error io.Eof (#20656)
- io: allow BufferedReader.read_line() to accept custom line delimiters (#20655)
- builtin: implement unbuffer_stdout/0 (#20662)
- x.crypto: add sm4 module (#20651)
- crypto.aes: optimise performance (#20674)
- os: add proper process termination with p.signal_term() (#20671)
- os: simplify and unify os.join_path and os.join_path_single, and add more tests (#21494)
- bitfield: enhance operation with multiple flags (#20683)
- os: fix File.read() in JS backends (fix #20501) (#20633)
- os: add error_posix() and error_win32() for explicit platform error handling and default
  behavior (#20694)
- log: implement set_always_flush/1 for log.Log, log.ThreadSafeLog and log.Logger (#20698)
- x.vweb: error() and simpler redirect(); comptime: a clearer error
- builtin: add a string.u8_array() method (#20736)
- os: add os.stat() and helpers (#20739)
- os: make os.SystemError struct public so the os.error_* functions can be used by other modules (
  #20754)
- os: refactor to use os.stat and os.lstat instead of unsafe C calls (#20759)
- os: make os_stat_test.v more robust to reporting false positives
- x.crypto: add poly1305 message authentication code (mac) in pure v (#20752)
- encoding.binary: add _fixed variants for the conversion fns, that accept fixed arrays (#20766)
- x.crypto.sm4: make sm4 use the encoding.binary _fixed fns (#20773)
- builtin: add gc_collect/0, gc_get_warn_proc/0, gc_set_warn_proc/1. Use them to turn off GC
  warnings by default. (#20788)
- builtin: support `-d gc_warn_on_stderr`, to show the GC warnings, without installing a custom warn
  fn callback
- x.crypto: add AEAD ChaCha20Poly1305 algorithm in pure v (#20817)
- x.crypto.chacha20: remove deprecated `math.max_u32` in favour of builtin `max_u32`, remove
  unneceseary bits, reorder (#20838)
- json: fix decode struct ptr (#20828)
- time: add a .http_header_string() method on Time (#20861)
- json2: reorganize encode string (#20862)
- vlib: add `encoding.txtar` (port of Go's txtar module) (#20874)
- gg: handle dpi change, when moving window to another monitor (#20886)
- time: add a tm_gmtoff field to `C.tm` (a BSD and GNU extension) (#20907)
- x.json2: add skippable field attr `@[json: '-']` (improve backwards compatibility with the `json`
  module) (#20892)
- time: rename identifiers and parameter names (#20913)
- io: add a `string_reader` submodule (#20893)
- toml: return an error from toml.parse_file(), when the passed file path does not exist (#20912)
- x.json2: fix encoder commas (#20916)
- time: microoptimise the Time formatting methods (use custom number->string conversion, instead of
  string interpolation) (#20917)
- x.json2: improve performance of string encoding for unicode special characters and emojis (#20867)
- x.json2: minor performance improvement, update benchmark recommendations (#20954)
- os: workaround a `-prod -cc gcc` bug, affecting os.open_file (fix #20923) (related to #20872) (
  #20960)
- cli: add pluralization to err msg, if required number of args is not met (#20971)
- os: remove repetitive words in comments (#20981)
- gg: fix empty circle in native; http: post_form_with_cookies; veb: print veb action in html errors
- io.reader: make read_all constants public (#20997)
- builtin: expose gc_disable(), gc_enable(), gc_is_enabled(), in addition to the existing
  gc_collect() (#21002)
- x.json2: improve error message upon missing comma (#20602)
- builtin: fix a few grammar errors in builtin.string comments (#21010)
- io.string_reader: fix needs_fill_until check (#21005)
- builtin: add missing return type to fn signature for C.GC_get_stack_base
- x.json2: predefine buffer capacity for encoding to avoid reallocations (#20920)
- rand: add PRNG.fill_buffer_from_set/2 (#21037)
- sokol.gfx: update the PixelFormat V enum, to exactly match the C sg_pixel_format from
  thirdparty/sokol/sokol_gfx.h

#### Web

- net: fix vlib/net/tcp_test.v (since .listen_tcp with af .unix, is now expected to return an
  error) (#20472)
- net: remove unused import in tcp_test.v
- x.vweb: add error, when static directory does not exist (#20455)
- net.urllib: fix parsing url error, when querypath is '//' (fix #20476) (#20504)
- vweb: unify listen address from tcp and print (#20448)
- net.unix: make the error messages in unix_test.v more specific (#20537)
- vweb: add an optional Context.before_accept_loop/0 method, to make testing easier and more
  robust (#20538)
- vweb: fix routes without results in vweb_app_test.v (#20548)
- vweb: make vweb_test.v more robust and faster, by embedding its server as a module
- Small fixes and backport changes from vweb (#20584)
- net.smtp: implement mail attachment support (fix #19920) (#20640)
- vweb: fix quickstart docs in the module's README.md on how to create a new vweb project (#20644)
- net.http: add a temporary fix for the intermittent segfault with http.get_ text/1 and
  `-prod -cc gcc` 13.2.0 (fix #20506) (#20660)
- x.vweb: support HTTP 1.1 persistent connections (#20658)
- x.vweb: use `$if debug_ev_callback ? {` for the
  `[vweb] error: write event on connection should be closed` message
- x.vweb: add cors middleware (#20713)
- x.vweb: add new sessions module (#20642)
- net: fix non-blocking read/write (#20438)
- net: reduce flakiness of tcp test (#20761)
- picoev: renaming, doc (#20567)
- x.vweb: add full static host support, for urls ending with /folder/ , where the folder backing it,
  has `index.html` inside (#20784)
- x.sessions: change session Store interface to use results instead of options (#20796)
- net: fix function name in split_address doc comment (#20794)
- doc: x.vweb static website capabilities (#20808)
- thirdparty: update picohttpparser (#20843)
- picohttpparser: restore formatting for g_digits_lut, after f09826e (#20844)
- x.vweb: fix handling of static URL paths like `/sub.folder/a_folder` (#20863)
- veb: a new module veb.auth for authentication logic (tokens, hashed passwords)
- veb.auth: make work with any db
- net: workaround a `-prod -cc gcc` bug (#20872)
- picoev: add more logging of errors (#20558)
- picoev: remove fmt off tags (#20569)

#### ORM

- orm: fix checking invalid recursive structs (fix #20285) (#20491)
- orm: fix checking invalid recursive structs in sql stmts (fix #20278) (#20505)
- orm: fix orm insert issue if table missing [Issue : #20017] (#20580)
- orm: fix orm_option_time_test.v after 2d0ed2c made insert in parent tables with child ones missing
  fail
- orm: insert expressions returning id

#### Database drivers

- db.sqlite: fix exec_param_many bug (#21008)

#### C backend

- Fix multidimensional fixed array size expression evaluation (fix #20311) (#20458)
- Fix fixed array handling with operator overloading call (fix #20467) (#20469)
- Fix C code, generated for generic option fixed array return type (fix #20465) (#20479)
- Fix fixed array handling, on generic result return, and on or block (#20492)
- Fix generated code for fixed array cast (fix #20454) (#20480)
- Change `x.filter(cond).len > 0` to `x.any(cond)`, and `x.filter(cond) == 0` to `x.all(!cond)` (
  #20513)
- Fix code generation wrong, when '?foo.array or {}' as a 'for-in' condition (fix #20528) (#20542)
- Add a necessary clone, when the closure param is string/array with -autofree (fix #20498) (#20557)
- Fix wrong cgen, when auto_heap var, is used as a closed over arg in a closure (fix #20208) (
  #20566)
- Initialize closures in shared library mode (#20630)
- Fix interface generic smartcast (#20609)
- Support inter-dependent function types (#20638)
- Write the profile file out, even upon CTRL-C or kill (#20677)
- Fix as cast as selector (fix #20710) (#20718)
- Fix method call checking against `none` (fix #20711) (#20717)
- Fix interface on multi return func (fix #20720) (#20721)
- Fix premature variable release by autofree (#20731)
- Fix return with option on orexpr (#20728)
- Fix auto str for map with ptr str (#20741)
- Remove `ull` suffix, which looks like the cause for the first scanner error in PR#20726 (#20750)
- Fix comptime smartcast as receiver on method call (#20749)
- Fix unwrap on or-expr, when calling f() ?Type (fix #20756) (#20758)
- Builtin,coroutines,cgen: fix using coroutines with boehm GC, by using a stack pointer corrector (
  #20771)
- Fix interface casting (#20789)
- Fix auto_eq for option eq operator overload (#20795)
- Fix from_string fn generation missing mod name (#20807)
- Fix const fixed array initialization handling (#20812)
- Fix unwrapped option selector assigning (#20816)
- Fix map methods call with generic types (fix #20827) (#20829)
- Fix codegen for a.index/1, where a is []Fn (#20849)
- Fix thread return type generation (fix #20836) (#20850)
- Fix code generated for anon struct default value (fix #20839) (#20851)
- Fix comptime selector of interface (#20876)
- Fix multiple fixed array variable init (fix #20895) (#20902)
- Ast,checker,cgen: fix generics function with embedded structs, ensure correct link generation in
  cgen (#20900)
- Fix returning option call in non-option fn (#20943)
- Fix global initializer of fixed array on gcc (#20934)
- Fix comptime `is` condition when using interface (#20952)
- Fix const fixed array init with index (#20950)
- Fix generic map inferring key and value types (#20959)
- Fix missing scope enclosing for const init which needs temp variables (#20973)
- Fix fixed array return on fn with option generic return (#20974)
- Fix code generated to comptime passed to generic arg (#20994)
- Fix match for alias  (#21028)
- Add ability to mark a global as `@[hidden]` (#21035)
- Fix _str name generated for C struct which define str() method (#21042)
- Fix for/in codegen when iterating over C structs (#21052)

#### JavaScript backend

- Fix javascript backend treating u32 as i32 (fix #20499) (#20618)
- Fix u16 cast handling in the JS backend (#20620)
- Make program_test.v not flaky anymore, so that it is more sensitive to early errors. Fix
  compilation error for u16.v . Make u32.out match the current reality (the bug will be filed
  separately)
- Fix inconsistent output (u32) in JS backend (#20691)

#### vfmt

- v.fmt: drop newline in end comments for const (#20672)
- Fix alias array no cast init (#20898)
- Fix removal of used selective and alias imports in modules in `$VMODULES` dirs (#20977)
- Improve submodule type alias lookup; fix formatting of modules in `$VMODULES` (#20989)
- Fix type names for casts (#21036)
- Insert auto imports after shebang (#21038)
- Fix autoimport with shebang and comments above other imports (#21050)
- Fix formatting for imports of submodule from module `src` dir (#21060)
- tools.fmt: extend exit codes to allow spotting unformatted files next to internal errors (#21058)
- Fix parsing of interface with comment above `mut:` keyword (#21062)

#### Tools

- repl: support executing shell commands on the REPL with `!sh [COMMAND]` (#20496)
- repl: fix an issue with `print` and println after the execution of `for` or `if` (fix #20524) (
  #20525)
- tools: bump too_long_line_length_table to 160, to avoid warnings for just
  `v check-md doc/docs.md` (most common)
- tools: bump too_long_line_length_link to 250, to avoid warnings for very common long links
- ci: simplify time_ci.yml, use more descriptive CI job names, for easier judging of CI failures
- debug: fix variable dereferencing (#20594)
- tools: support setting another SCANNER_MODE=parse_comments in parser_speed.v and scanner_speed.v
- testing: fix warning for compiling `./v cmd/tools/vtest.v`
- docs: add a section about modules specifics (#20653)
- github: add dependabot.yml (#20800)
- vtest,pref: add ability to have platform specific _test.v files (#20810)
- ci: change spaceface777/cancel-workflow-action to styfle/cancel-workflow-action (#20806)
- tools: use the same same skipping logic for the platform specific _test.v files in `v test-self`
  too (#20815)
- tools: make the output of `v check-md .` more informative (#20819)
- v.debug: implement tracing hook feature (#20818)
- ci: mark db_store_test.v as flaky
- ci: add a vtcc step (check that vtcc, continues to be able to compile with v, and v itself can be
  compiled with vtcc) (#21000)
- v.util: simplify vtest (#21013)
- vtest-self: add sandboxed packaging case (#21059)

#### Operating System support

- v.builder: allow for `v -shared -os windows file.v` on Linux/macos (fix #20445) (#20453)
- Add windows dll support, fix (#20447) (#20459)
- sync: add mutex.try*lock functions for FreeBSD too (#20482)
- sync: fix FreeBSD implementation of sync functions (#20483)
- os: make os.cache_dir() and os.vtmp_dir() more robust to parallel test executions on windows (
  #20495)
- builder: replace "-rdynamic" for clang on macos with "-Wl,-export_dynamic" (fix #20510) (#20511)
- builder: restore ability to use tcc, without fallback to cc on macos
- v.builder: use a more uniq prefix for the generated temporary file names, to further reduce the
  chances of collision and sporadic CI failures on windows (#20551)
- encoding.csv: fix bug in RandomAccessReader, spotted on windows with mingw32 (#20571)
- builtin: use `#pkgconfig bdw-gc-threaded` where available, instead of `#pkgconfig bdw-gc` (on
  FreeBSD)
- db.pg: add include and lib paths for PostgreSQL on FreeBSD (#20582)
- thirdparty: fix `v cmd/tools/vcompress.v` on FreeBSD
- os: fix an error in Process.win_spawn_process, not using stdout pipe in a cmd environment on 32bit
  Windows (#20613)
- testing: retry 1 additional time sporadic silent test run failures on macos
- builder: add '-lelf' to linker flags on freebsd (fix #20481) (#20643)
- GNUmakefile: use standard default RM make variable to fix MSYS2 env on windows (#20701)
- x.vweb: add the missing include for C.sendfile to sendfile_linux.c.v
- clipboard: fix notice in clipboard_windows.c.v (#20733)
- ci: update macos runners to macos-14, to make use of the much faster m1 instances (#20747)
- builder: support musl-gcc on macos
- builtin: link to user32 to fix boehm GC compilation on Windows with clang released from the LLVM
  project (fix #20724) (#20767)
- pref: download correct photonwrapper.so for linux (#20783)
- ci: improve repo CI robustness, by marking dynamic_template_manager_cache_system_test.v as flaky,
  and only failing db_store_test.v on !windows
- tools.vpm: fix remove command on Windows, add test (#20852)
- os: don't check rdev equality on FreeBSD, inside vlib/os/os_stat_test.v (#20885)
- sync: support more gcc version specific search locations on linux with tcc

## V 0.4.4

*9 January 2024*

#### Improvements in the language

- Implement `@[aligned]` and `@[aligned:8]` attributes for structs and unions (#19915)
- Update attributes to use new syntax
- Update remaining deprecated attr syntax (#19908)
- Support `$if T is $array_dynamic {` and `$if T is $array_fixed {` in addition to
  `$if T is $array {` (#19882)
- Prepare for making `-W impure-v` the default (#19940)
- Assigning `0` to reference fields now requires unsafe blocks (fix #14911) (#19955)
- Unwrap const() blocks
- Implement $for comptime T.variants (#20193)
- Add `r` and `R` switches for repeating in string interpolation, `'${"abc":3r}'` == 'abcabcabc' (
  #20197)
- Comptime refactor and cleanup (#20196)
- Allow comptime-for to iterate over comptime variables, add `$string` comptime type, cleanup (
  #20233)
- Unwrap an option value automatically, inside `if o != none {` (#20275)
- Complete support for smartcasting to a comptime variable type (#20270)
- Improve comptime var checking with `is` operator and smartcasting (#20315)

#### Breaking changes

*none*

#### Checker improvements/fixes

- Disallow `$for i in struct.values` and `$for i in enum.fields` (#19845)
- Parser, checker: fix var scope in lambda(fix #19860) (#19871)
- Change the warning `more than 1000 possibilities in match range`  to a notice (#19862)
- Fix inability to use multiple `import some modname as _` in the same .v file (fix #19899) (#19900)
- Disallow casting strings to pointers outside `unsafe` (#19977)
- Disallow directly indexing sumtype and interface, when using as parameters(fix #19811) (#19982)
- Fix loop on aggregates of arrays (in match branches) of sumtypes (fix #18548) (#19988)
- Disallow indexing mut struct, passed as a fn parameter (#19992)
- Enhance err msg for unknown types for comptime `$for` (#20057)
- Fix .clone()/.move() with shared maps (#20083)
- Fix generics method call with struct short syntax args(fix #20030) (#20100)
- Fix unwrap, when generic structs are used as arguments, in uncalled methods (fix #20132) (#20135)
- Fix generic fn with generic fn call returning generic map (fix #20106) (#20150)
- Cast sumtype to its variant generic type (#20166)
- Refactor `string` to `enum` error check, handle `EnumName(string_variable)` too (#20210)
- Fix generic array method call with multi-types (#20237)
- Remove unnecessary struct ref field initialization checks and notifications at map initializing(
  fix #20245) (#20251)
- Add a notice, for accessing by key, map values, that contain pointers (to use unsafe or an `or {}`
  block) (#20266)
- Fix mismatch checking when a function returns sumtype as an argument (fix #19325) (#20264)
- Fix and cleanup uninitialized checks for array initialisers with `len:` (fix #20272) (#20279)
- Give an error for `.free()` method calls, when used on fixed arrays  (#20320)
- Fix type mismatch checking for assignments with generics (fix #20298) (#20327)
- Fix too strict checking with generics in assignment type mismatch (fix #20335) (#20346)
- Disallow `string` to `voidptr` cast entirely (#20351)
- Fix generic method calls with multi generic types (fix #20330) (#20360)

#### Parser improvements

- parser: fix parsing comments after new attribute syntax
- parser: fix failures found with fuzzing (#19873)
- parser: deprecate old attribute syntax & update remaining (missed) attributes (#19879)
- parser: fix infix expr handling with cast on left side of << operator (#19985)
- ast: fix generic structs with multiple levels of generic embedding (#20042)
- parser: implement thread returns result and multi_returns (fix #19281) (#20194)
- parser: fix formatting struct decl with comments (#20207)
- parser: fix formatting enum and interface decl with comments (#20216)
- parser: fix fn call with newline opening brace (fix #20258) (#20267)
- parser: fix parse_vet_file() with vfmt off/on flag (#20273)

#### Compiler internals

- scanner: implement support for UTF-32 escape codes in string literals (#19911)
- scanner: add new_silent_scanner/0, Scanner.prepare_for_new_text/1, make .ident_char/0,
  .ident_string/0 and .text_scan/0 public (#20045)
- pref: support VNORUN=1, to enable running of tests, vsh files etc (i.e. just compile them, for
  debugging later)
- scanner: fix backslashes followed directly by newline in string literals (fix #20291) (#20296)
- scanner: fix escape character handling in character/rune literals (fix #20301) (#20304)
- pref: disable the -macosx_version_min clang flag by default (#20297)
- builder: remove passing `-fno-strict-aliasing`, for `-prod` to gcc/icc (#20368)
- markused: add `-skip-unused` for programs that `import x.vweb` too (do not skip unused routing
  methods)

#### Standard library

- json: fix recursive pointer encoding (#19840)
- os,picohttpparser,sokol,strconv: prepare for making `-W impure-v` the default (#19846)
- os: add fast path to mkdir_all, when the given folder already exists (#19869)
- os: ignore empty path segments in `join_path` (#19877)
- os: fix bootstrapping for OpenBSD
- x.json2: replace deprecated type byte with u8 in the tests (#19909)
- vlib: change byte to u8 (#19930)
- sync: add a FreeBSD specific version of vlib/sync/sync_default.c.v (#19962)
- datatypes: add push_many for doubly and singly linked list + add insert_many for heap (#19975)
- datatypes: make `Direction` pub and fix and add tests for `push_many` (#19983)
- gg: fn (data voidptr, e &Event) for events, allows methods
- vlib: add a `compress.szip` module, deprecate the `szip` one after 2023-12-31 (#20003)
- os: create the folder described by `XDG_CACHE_HOME`, *if it is non empty, and it does not exist
  yet*, when calling `os.cache_dir()` (#20046)
- vlib: use the builtin flush functions, instead of the C. ones (#20108)
- crypto: add blake2s and blake2b hashes (#20149)
- os: fix `mv_by_cp` for directories (#20154)
- os: update mv fns, improve performance, add params struct to control overwrite behavior (#20156)
- gg: fix overlapping slices in `draw_slice_filled()` (#20182)
- json: fix option sumtype handling (#20186)
- builtin: add `@[direct_array_access]` to js string trim_right method (#20222)
- json2: add encoder support for `time.Time`  (#20228)
- json2: fix encoding of 💀🐈 etc emojis (fix #20243) (#20247)
- json2: make public the generic function `map_from/1` (#20294)
- json2: optimise encoding to be faster than cJSON with -prod (#20052)
- json2: support sumtype encoding in a more robust way (#20093)
- json2: strict module (#17927)
- crypto: fix notices/errors for `v -N test vlib/crypto`
- crypto: add blake3 hash (#20319)
- sokol: fix compiling gg and other graphical examples on OpenBSD (#20333)
- csv: Add a sequential reader too (suitable for very large .csv files, it does not read everything
  at once) (#20140)

#### Web

- net.mbedtls: use `char` and `usize` types for describing more precisely the C API of mbedtls (
  #19837)
- vweb: add the mime type for .toml files (#19875)
- net.openssl: use actual C values for the SSLError enum (#19945)
- vweb: .html('custom_template.html')
- vweb: add an optional parameter to the .redirect/2 method, to be able to set the http code for the
  redirects (#20082)
- x.vweb: fix large payload (#20155)
- x.vweb: reimplement csrf module (#20160)
- net: make net.fionbio and net.msg_nosignal constants public in net_windows.c.v (#20183)
- net.http: remove unused `read_set_cookies` function (#20187)
- os, net.http.file: add a folder listing to the http static file server, started by file.serve/1 (
  #20192)
- websocket: enable using an already existing connection (from vweb or another http server) (#20103)
- x.vweb: fix fsanitize-address test for SSE, improve documentation on the usage of
  `takeover_conn` (#20249)
- net.http: support `-d no_vschannel` on windows, to fix long waits, while connecting on some
  systems (#20265)
- x.vweb: fix `$vweb.html()` integration in cgen for the newer `x.vweb` module (fix #20204)
- net: support only ip and ip6 in net.tcp_listener (#20336)
- x.vweb.assets: reimplement assets module for x.vweb (#20280)
- x.vweb.sse: reimplement SSE module for x.vweb (#20203)
- js.dom: add querySelector[All] and NodeList (#20240)

#### ORM

- orm: fix code generation for an option time.Time field (#20031)
- orm: fix the generated SQL for the "not equal" operator (#20321)

#### Database drivers

- db.mysql: add support for the FreeBSD name of the mariadb client library (#20039)
- db.pg: fix using postgresql on windows, improve instructions for installing it (#20053)
- db.mysql: add ability to prepare and execute statements separately (#20146)
- db.pg: fix compilation error with the msvc compiler on windows, and add readme (#20326)

#### Native backend

#### C backend

- Fix generic fn returning fixed array (#19885)
- Fix arrays alias built-in methods call(fix #19896) (#19910)
- Fix generic array initialization (fix #19903) (#19916)
- Fix option sumtype auto deref (#19919)
- Ast, checker, cgen: fix interface embedded methods call(fix #16496) (#19936)
- Fix ref and deref when an interface is used as a function parameter (fix #19947) (#19966)
- Fix auto str for interface struct member which implements str method (#19970)
- Fix generics call with interface arg (fix #19976) (#20002)
- Fix lambda initialization on option struct field (fix #19474) (#19995)
- Fix live mode on windows (#20041)
- Fix the static from_string method of Enum across mods(fix #20050) (#20068)
- Fix `@[if xyz?] fn init() {}`, add tests (#20096)
- Fix assignment to the elements of an array of fixed arrays (#20133)
- Fix mutable comptimeselector usage (fix #20027) (#20134)
- Fix generics chans select (#20159)
- Fix string interp with zero characters (fix #20199) (#20200)
- Fix interface eq method with option and ref (fix #19441) (#20201)
- Fix infix expr in method of mut receiver variable (#20225)
- Fix cgen for thread wrappers, when spawning fns with with anon-fn array args and mut interfaces (
  fix #19425) (#20241)
- Fix fixed array return when returning fixed array initialization (#20262)
- Fix function generated code, when returning from match (#20263)
- Fix in expression with mut and ref (fix #20268) (#20271)
- Fix initialization of const string arrays on msvc (fix #20287) (#20289)
- Fix code generation when 'in array init' is used as an if condition (fix #20300) (#20302)
- Escape table names (fix #20313) (#20322)
- Add missing clear method for generic maps (#20340)
- Fix auto unwrapping option fn type (#20332)
- Fix option initialization with default struct initialization to not be `none` (#20349)
- Fix auto str for arr options with possible circular reference (#20354)
- Fix code generation when the function returns mut fixed array (fix #20366) (#20367)

#### vfmt

- vfmt: automate transition from the old `[attribute]` to the new `@[attribute]` syntax (#19912)
- vfmt: remove empty `__global()` (#20004)

#### Tools

- tools: fix already installed detection when running v install --once without args (#19838)
- compress.gzip: change the endianness for validation to conform to the gzip file specification (fix
  #19839) (#19849)
- tools: support `v doc -run-examples math`, to ensure that all `// Example: code` doc comments are
  working (#19852)
- Fix `v help` in the prebuilt v executables from the zips in the releases
- ci,tools: remove skips for the wasm backend, since binaryen is not required anymore (#19883)
- tools.vpm: support again `http` installs, when installing from an url (workaround) (#19914)
- tools.vpm: improve version detection of installed modules (#19933)
- tools: fix `v up`, by not deleting `./v` when missing a `.git` folder (#19965)
- tools.vpm: fix installing of modules with conflicting names, extend tests (#19961)
- tools.vpm: evaluate dependencies earlier to fix potential recursive install loop (#19987)
- tools.vpm: add support for ssh and hg version installations (#20125)
- tools: simplify and remove redundancies in vshader.v (#20161)
- ci: add new workflow, for doing the slower tests in vpm specifically with `-d network` (#20177)
- tools.vpm: improve detection of already parsed modules (#20223)
- scanner: change `-d debugscanner` to `-d trace_scanner` for uniformity with the other tracing
  options, described in CONTRIBUTING.md
- v.pref: support a `-n` option, silencing only notices (#20331)
- ci: add vsql to v_apps_and_modules_compile_ci.yml too (#20341)
- ci: fix the workflow for Vinix, using the rules in its own .yml file (#20371)
- Support -? as alias to -help (implement #20355) (#20358)
- vdoc: filter testdata and tests folders by default, reduce filesystem stats calls

#### Operating System support

- os: small cleanup in the FreeBSD branch of os.executable/0: use fixed array for the sysctl params,
  instead of allocating a dynamic one (#20353)
- os: improve os.executable() on OpenBSD (#20356)
- v.util.diff: support OpenBSD's default `diff` tool (#20369)
- os: fix os.open_file/3 `wb` mode creation of text files containing crlf on Windows (#20101)
- os: fix File.tell for files > 2GB on windows, by using C._telli64(f.fd) (#20072)

#### Examples

- encoding.xml: make functions public, add documentation, tests, fix attribute parsing for
  self-closing tags  (#19901)
- examples: show how to turn on CORS in a vweb server app
- examples: serve the wasm mandelbrot project using a v web server (#19937)
- examples: increase the resolution of the generated image in examples/wasm/mandelbrot
- docs: update null convention in ORM example, since `@[nonull]` is no longer needed (#20286)
- docs: add an example of a nullable ORM field (#20292)
- example: add a path finding algorithm visualizer using gg (#20060)
- examples: add an even smaller gg usage example, demonstrating how to always show the builtin fps
  counter, and how to avoid importing gx

## V 0.4.3

*11 November 2023*

#### Improvements in the language

- A new `encoding.xml` module with parser, validation, entity encoding, unit tests (#19708)
- Better couroutines support (IO, networking)
- Allocations in vweb apps reduced by 80%
- Implement `@VCURRENTHASH` to replace `C.V_CURRENT_COMMIT_HASH` (#19514)
- int => i64 on 64 bit, i32 on 32 bit (start of the transition)
- Fix new int type promotion rules and cleanup native gen() (#19535)

#### Breaking changes

- `Request.cookies` map has been deprecated. Replaced with `Request.cookie()` and
  `Request.add_cookie()`.
- Stricter rules for C types (they always have to be declared now)

#### Checker improvements/fixes

- Turn the option/result split warning into an error
- Turn propagation warning into an error (finishes the option/result split)
- Fix fn call with option call argument in autofree mode (#19515)
- Bring back pascal case check for aliases
- C.xx = C.yy aliases
- Allow casted integral types in match ranges (#19572)
- Warn about byte deprecation, when used as a fn parameter (#19629)
- Allow size of fixed array to be integral casts (#19663)
- Fix generic array append (#19658)
- Check error of implementing other module private interface (fix #19620) (#19688)
- Extend byte deprecation warning to array init types (#19671)
- Extend byte deprecation warnings to return types (#19668)
- Fix negative cap, len checks in array init (#19694)
- Turn warning for var and param module name duplicates into error (#19645)
- Fix closure in if guard, including with multi_return (#19765)
- Fix comptime enumdata value property access (#19768)
- Fix `field ?&Type` without default value (#19786)
- Avoid nil assign to option var (#19746)
- Allow for a shared variable to be whole reassigned (keeping the same mutex state) (fix #15649) (
  #19751)

#### Parser improvements

- Fix assigning static method to anon fn (#19499)
- ast: fix formatting a struct declaration with a nested struct (#19592)
- Add `set_all` + `clear_all` methods to `[flag]` enum bitfields (#19717)
- ast: reduce cost of frequently called functions by using constants (#19733)
- Warn on unused imports, even when they are declared via `import math { sin, cos }`   (#19738)
- ast: add missing docstrings for the public fns in vlib/v/ast/types.v (#19752)
- Give a friendly error when misusing if over $if (#19810)
- Add multiple struct attributes error for new attribute syntax

#### Compiler internals

- checker, builder, pref: support `-dump-defines -` to help explore all the available user and
  system defines for a given program (#19576)
- pref,builder: add support for `-macosx-version-min 10.2` and `-macosx-version-min 0` (with default
  of 10.7) (#19626)
- pref: fix unintended file extensions in default output names, allow for `v run file.c.v` (#19745)
- transformer: fix using a constant, instead of a fn parameter with the same name (fix #19766) (
  #19773)
- maps: add maps.merge() and maps.merge_in_place() generic utility functions (#19776)
- coroutines: only attempt to add/remove roots when GC is on.
- markused: cleanup in mark_used(), use robust index names, instead of the much more brittle integer
  values (#19543)

#### Standard library

- builtin: add an `unsafe { a.reset() }` method, for quickly setting all bytes in an array to 0
- math.fractions: use operator overloading and deprecate old functions (#19547)
- gg: fix the alignment of the bottom border of draw_rounded_rect_empty on macos and linux
- crypto.bcrypt: fix bcrypt failure for valid pass and hash (fix #19558) (#19569)
- sokol: update sokol to the latest version
- builtin: fix sizeof(C.BOOL) (windows specific) (#19589)
- math.big: fix incorrect division with negative numbers (fix #19585) (#19587)
- os: add a convenient way to ignore certain system signals (#19632)
- os: fix os.ls(folder) on windows, when a protected folder can not be opened (#19647)
- os: add a convenient way to ignore certain system signals (#19639)
- crypto.sha: fix calculating the same hash values when .sum() is called several times for
  sha1/256/512 (fix #19696) (#19697)
- crypto.md5: fix calculating the same hash values, when .sum() is called several times (#19703)
- os: add a new function `execute_opt` (#19723)
- os: add os.page_size() (#19770)
- os: implement os.fd_is_pending/1, os.Process.pipe_read/1, os.Process.is_pending/1 (#19787)
- builtin: copy min/max integer values consts from `math` to builtin so that the entire math module
  doesn't have to be imported(#19809)
- json2: add support for nested structs (#19579)

#### Web

- vweb: add mime type support for static .md files
- net.conv: add varinttou64 and u64tovarint functions, for the variable unsigned integer encoding,
  described in rfc9000 (for QUIC) (#19568)
- net.http: support passing on_running, on_stopped, on_closed callback functions to http.Server{},
  as well as show_startup_message: false. (#19591)
- net: fix handling of spurious wake-up signals, lost when calling select() in mbedtls and openssl (
  continue on C.EINTR) (#19600)
- net: use conv.hton* consistently, instead of
  `$if tinyc { conv.hton16(port) } $else { u16(C.htons(port)) }`
- net.http: support passing an HTTP proxy server in http.fetch (#19606)
- net.http: add a retry mechanism to http.fetch(), when the socket inevitably errors (#19660)
- wasm: implement inline assembly (#19686)
- net.http: increase max_redirects to 16 (#19743)
- picoev: implement raw mode (#19771)
- flag,json,net: handle C calls in .v files (part of enabling `-W impure-v` as default) (#19779)
- net.http: add socks5|http(s) proxy support [Linux] (#19676)

#### ORM

- orm: add null handling and option fields (#19379)
- orm: make is_null/is_not_null unary ops; don't bind null in where (#19635)

#### Database drivers

- pg: handle C calls, move to .c.v files (#19739)

#### Native backend

- native: support `-no-builtin` (generate executables < 1KB Linux with
  `v -no-builtin -b native examples/hello_world.v`)
- native: use i32 instead of int

#### C backend

- Fix printing fixed array of options (#19479)
- Fix struct field of fixed array init (fix #19483) (#19487)
- Fix struct init with multi option fn type (#19491)
- Ast, native, cgen: add support for `$if native {}` (#19500)
- Fix maps with i32 keys
- Fix for c stmt with option or result calls (#19641)
- Fix infix op when handling comptime selector (#19691)
- Fix array contains method with interface(fix #19670) (#19675)
- Reduce expense in repetitively called functions by using consts (#19732)
- Fix closure parameter judgment when var cross assign inside anon fn(fix #19734) (#19736)
- Only generate free in wrapper for spawn and not go (#19780)
- Fix g.obf_table data missing(fix #19695) (#19778)
- Fix closure variable in smartcast (#19796)

#### vfmt

- Remove additional line breaks after call_expr before params struct args (#19795)
- Fix map value alignment when using keys with uft8 symbols (#19689)
- Align ternary expressions in const blocks (#19721)
- Respect range index expressions in match branches (#19684)
- Respect raw strings in `$embed_file(r'/some/path')` expressions (#19753)
- Fix formatting of struct field with default value and new attr syntax (#19683)
- Recognize or blocks in call args (#19690)

#### Tools

- all: add support for `@LOCATION`, for more convenient logging/tracing, without needing to combine
  `@FILE`, `@LINE` at runtime (#19488)
- benchmark: add new methods b.record_measure/1 and b.all_recorded_measures/0 (#19561)
- ci: update c2v workflow, translate doom on macOS (#19562)
- strings: add Bulder.write_decimal/1 method (write a decimal number, without additional
  allocations) (#19625)
- testing: add temporary file hash to prevent accidental collisions with test file binaries (#19710)
- ci: compile VTL and VSL in their own CI job, with `VFLAGS=-no-parallel`
- tools: fix windows install of an already existing module with vpm (#19761)
- tools: use `VPM_NO_INCREMENT` env var to skip dl count increment when testing vpm (#19756)
- tools.vpm: improve handling of urls that end with .git (#19758)
- tools: fix resolving external dependencies in vpm, add test (#19772)
- tools: cleanup and simplify vcreate, for upcoming fixes and features (#19794)
- tools: improve error messages, add color coding and debug logging (#19781)
- tools: fix `v build-tools`, make `v test` more robust (#19803)
- tools: add parse_query to vpm (#19814)
- ci: add macos arm64 binary release (#19823)
- Require the presence of a `v.mod` file, to install external urls via vpm (#19825)
- vcreate: fix `v init` with project names containing dashes (#19619)

#### Operating System support

#### Examples

- tests: workaround name conflict, causing false positives with msvc on windows, when both tests
  were executed at the same time (locked executable)

## V 0.4.2

*30 September 2023*

#### Improvements in the language

- Short lambda expressions like `a.sorted(|x,y| x > y)` (#19390)
- Support `-os plan9`, `$if plan9 {`, and `_plan9.c.v` (stage 1 for plan9) (#19389)
- fmt: simplify the processing logic for removing inline comments (#19297)
- Align the custom values of the enum fields (#19331)
- Do not warn/error for `import flag as _`
- Keep anon struct decl fields in interfaces (#19461)
- Support -N, turning all notices into errors, to ease the process of finding places that may need
  attention/correction

#### Breaking changes

- Remove inline comments (#19263)

#### Checker improvements/fixes

- Disallow module name duplicates in local names (#18118)
- Check enum fields with duplicate value (fix #19309) (#19310)
- Disallow alias ptr cast of a map value (#19336)
- Require `else` branch in `[flag]` enum match (#19375)
- Disallow assigning pointer values to option struct fields (#19380)
- Fix generic comparison for conditional assignment (#19401)
- Allow using ! and ~ on aliased bool and integral types (#19403)
- Warn -> error for uninitialized ref fields
- Parser, checker: allow lambdas anywhere anonymous functions are expected (#19436)
- Allow for `each(a, |x| println(x))`, i.e. using lambda expressions, when expecting `fn (x int)`
- Check fixed array init with default expression (#19472)
- Allow for `const source = $embed_file(@FILE).to_string()`
- Fix C.type in imported modules

#### Parser improvements

- parser: fix fixed array with eval const size (#19269)
- parser: disallow using `sql` as name (#19298)
- parser: fix `;` support for `module x;`
- parser: fix fixed array of option values (`_ := [10]?int{}`) (#19392)
- parser: fix assigning with in another module sumtypes 2 (#19415)
- Support `;` statements, allowing for oneliners like
  `./v -e 'import os; println( os.ls(os.args[1])!.sorted(a > b) )' vlib/math` (#19345)
- v.ast: improve Stmt.str(), showing more details about ast.Block, ast.DeferStmt, ast.ForInStmt,
  ast.GlobalDecl

#### Compiler internals

- pref: support `-fast-math`, passing either -ffast-math or /fp:fast (for msvc) to the C backend,
  and `$if fast_math {` to detect it at comptime
- parser, transformer: fix transformer.infix_expr() and cleanup parse_types.v (related #19269) (
  #19276)
- pref,builder: support -use-os-system-to-run to workaround segfaults using not fully updated xcode
  command line tools
- v.builder: fix compiling code, that imports modules from both `src/modules` and `modules` (#19437)
- os, v.builder: show more details, when a program ran by `v run file.v`, exits by a signal (fix
  #19412) (#19471)

#### Standard library

- math: speedup the pure V math.pow implementation for non-fractional powers (#19270)
- math: add more C. fn overrides, for the default C backend (speed up examples/path_tracing.v) (
  #19271)
- time: add `MMM` support for parse_format() (#19284)
- os: include sys/sysctl.h on FreeBSD to avoid implicit definition of sysctl function (#19293)
- crypto.md5: change the Digest.write return type, from `?int` to `!int` (#19311)
- v.help: use os.executable() instead of `@VEXE` as an anchor, so `v help` will work more robustly.
- toml: fix custom `to_toml` for complex structs (#19338)
- vlib: add net.http.file, allowing for `v -e "import net.http.file; file.serve()"` (#19348)
- vlib: remove functions and fields, deprecated before 2023-03-20
- toml: fix toml encoding of complex types (#19408)
- arrays: add a partition function, that splits a given array, based on a criteria, passed as a
  callback fn (#19417)
- toml: add decoding for struct fields of type map[string]T (#19447)
- arrays: add arrays.each, arrays.each_indexed, and tests for them
- encoding.html: implement `unescape()` (#19267)

#### Web

- net.http: fix http.fetch(), without explicit method (default again to .get, not to .acl)
- net.http: default explicitly to Method.get for http.Request and http.FetchConfig too
- examples: add examples/fetch_ip.v, showing how to contact http://ifconfig.co/json and parse the
  result
- net.http: fix post error with https on windows (#19334)
- net.ssl: implement SSLConn.peer_addr() (#19333)

#### ORM

- orm: add `references` attribute to allow foreign key declarations on fields (#19349)
- orm: support different foreign key types, not just an integer id (#19337)
- orm: add support for V enum struct fields (#19374)
- orm: quote table and field name in `[references]` (#19387)

#### Database drivers

- db.pg: allow postgres connection using service definitions (#19288)

#### Native backend

- native: make native tests pass on windows; refactor PE file generation (#19140)
- native: parse dll files to resolve extern symbols (#19433)

#### C backend

- Fix printing struct with thread field (#19320)
- Fix the logic around the definition of VNORETURN and VUNREACHABLE (less warnings on FreeBSD) (
  #19316)
- Add support for `-d trace_cgen_stmt`, document it in CONTRIBUTING.md
- Fix printing smartcast interface variable (fix #18886) (#19372)
- Fix interface with multiple embedded fields (#19377)
- Fix channel of interface (fix #19382) (#19383)
- Fix fixed array of option type default (#19397)
- Fix interface with option field (#19434)
- Fix promoting an alias typed value, to a sumtype of the alias's base type (fix #19407) (#19423)
- Remove the special plan9 support code, treat it instead as a posix system in cheaders.v (#19445)
- Fix printing slice of fn call string (#19450)
- Fix `type VType = &C.CType` (#19452)
- Fix array of fns index call with direct_array_access mode (#19460)

#### Tools

- bench: a new bench/ directory for language benchmarks
- ci: test the pure V math versions without .c.v overrides on the CI too (#19292)
- github: add automatically info about voting to all new issues (#19351)
- tools: add -E flag to `v test-parser`, that will show the partial source that caused the parser to
  fail with `-no-builtin -check-syntax file.v`
- ci: bring back gitly
- github: improve the voting message for issues (#19448)
- vcreate: update templates, add `lib` (#19444)

#### Operating System support

- builtin: use `libgc-threaded` on FreeBSD, to get the threaded version of libgc (#19294)

#### Examples

- examples: add more .obj files for 06_obj_viewer (#19406)

## V 0.4.1

*3 September 2023*

#### Improvements in the language

- Pure `array.sorted()` and `array.sorted_with_compare()` methods, that do not modify their
  receivers (#19251)
- UB overflow has been removed
- Implement `Enum.from_string(name string)` for converting strings to enum values (#19156)
- Disallow casting string to enum, suggest using Enum.from_string() instead (#19260)
- Use autocasting in complex conditions (#18839)
- Allow alias as fixed array on return (#18817)
- Do not allow uninitialized function pointers
- Fix compiling V programs with latest clang 16 on windows (clang 16 is stricter than clang 14) (
  #19095)
- Fix anonymous struct with default expr (#19257)
- Allow using consts as enum values (#19193)
- `@[attr]` syntax to replace `[attr]` (`[]` is used for too many things). Most likely to be
  replaced with `@attr()` in the future.
- Allow `none` for not first values on map initialization (#18821)
- Make all .trace() methods generic on the type of the passed expression

#### Breaking changes

- `arr[1..4]` now requires `unsafe` if the slice can modify the original immutable array.

#### Checker improvements/fixes

- Disallow assigning `nil` to struct fields (#18725)
- Use autocasting in complex if conditions (#18753)
- Disallow invalid prefix on left side of assign stmt (#18750)
- Allow no return in compile_error else block (#18758)
- Fix interface param resolution (#18780)
- Add an error for `$tmpl` function type mismatches (#18826)
- Disallow voidptr cast to struct (#18845)
- Fix type checker on auto deref var (#18842)
- Check generic sumtype declaration (fix #18741) (#18865)
- Fix closure with inherited sumtype variable (#18894)
- "v -line-info" for a quick run to fetch info about objects on one line
- Make sure vweb actions return vweb.Result
- Do not allow modifying immutable vars via arrays with refs
- Support `@STRUCT` in static methods
- Fix generic struct field init recursively (related #19014) (#19025)
- Fix struct field fntype value call (#19067)
- Explicitly disallow creating type aliases of `none`, i.e. `type Abc = none` (#19078)
- Fix assigning an array slice (fix #19120) (#19137)
- Fix assigning array slice in struct init (#19150)
- Check enum static from_string arguments errors (#19163)
- Disallow taking the address of consts with int literal values (#19160)
- Check struct embed with wrong position (#19245)
- Optimize out needless string interpolations from the most common case in
  `Checker.expr_or_block_err`
- Check error for or_expr inside infix expression (#19213)
- Disallow `thread` as var name (#19174)
- Check error for sumtype in array (#19183)
- Disallow an empty `chan` type (#19167)

#### Parser improvements

- Change warn to error, for const names with upper letter (fix #18838) (#18840)
- Disallow declaring static functions as method receivers (#19007)
- Disallow having builtin type as type names for `enum`, `sum type` and `alias` (#19043)
- Support `const x := 123`, to make extracting locals as constants less annoying while prototyping
- Fix struct field fn type with default value (fix #19099) (#19106)
- Fix `for i++; i<10; i++ {` (fix #18445) (#19035)
- Fix fn return alias of fixed array (#19116)
- Fix generic struct init (Stack[&Person]{}) (fix #19119) (#19122)

#### Compiler internals

- pref: make -autofree work without -gc none
- builder,pref: allow thirdparty objects compilation with CPP compiler (#19124)
- scanner: fix string interpolation with nested string interpolation in inner quotes p. 3 (#19121)
- scanner: error early on an unsupported escape sequence in a string, like `\_` (fix #19131) (
  #19134)
- v.token: add inline next_to() and cleanup related calls (#19226)

#### Standard library

- eventbus: add generic support for event name (#18805)
- readline: add support for ctlr+w and ctrl+u shortcuts (#18921)
- strconv.atoi: fix string.int() returning numbers for non number characters (fix #18875) (#18925)
- builtin: reduce the number of array allocations for consts in all V programs (#18889)
- builtin: move array.data to the top of the struct
- os.notify: implement the kqueue backend for notify.FdNotifier (#19057)
- vlib: add a new module `builtin.wchar`, to ease dealing with C APIs that accept `wchar_t*` (
  #18794)
- arrays: add more util functions and tests for them - find_first, find_last, join_to_string (
  #18784)
- vlib: use sync.new_mutex() consistently for initialising all vlib structures containing mutex
  fields
- crypto.pem: add a static method `Block.new`, to replace `new` (#18846)
- crypto.pem: add decode_only and general improvements to decoding (#18908)
- log: improve the most common use case, it's no longer necessary to create a `Log` instance (
  #19242)
- crypto.sha512: make the new384/0, new512_256/0, new512_224/0 functions public
- json: fix option alias support (#18801)
- time: fix `parse_format` with `YY` (#18887)
- math.big: allow bitwise ops on negative signum (#18912)
- math.big: make is_odd public and add test cases (#18916)
- math.big: add checked division methods (#18924)
- math.big: add `isqrt_checked` and standardize error format (#18939)
- sokol: use GLCORE33 on linux
- os,term.termios: add termios.set_state/2, state.disable_echo/0, use them in os.input_password, to
  fix `v -os wasm32_emscripten examples/2048/`
- gg: implement Android specific APK asset loading for the `create_image` function (#19015)
- sync: make sync.Direction public (#19047)
- time: store time with nanosecond resolution in time.Time, deprecate Time.microsecond, add utility
  methods and tests (#19062)
- time: add a format_rfc3339_nano() method to time.Time
- time: add 'i', 'ii' in custom_format() for 12-hours clock(0-12-1-11) (#19083)
- gg: expand the `-d show_fps` background, so fps>100 will not overflow it
- Math.big: restore gdc_euclid, use it for smaller numbers, fix bench_euclid.v .
- Add new generic `arrays.uniq`, `arrays.uniq_only`, `arrays.uniq_only_repeated`,
  `arrays.uniq_all_repeated`, `arrays.distinct`
- builtin: add support for `-d builtin_writeln_should_write_at_once` and
  `-d builtin_write_buf_to_fd_should_use_c_write` (#19243)
- builtin: always show the assert message, if it was defined in the source, in non test programs
  too (fix #19240)
- time: check if a day is a valid day of its month (#19232)
- toml: Add generic automatic decoding and encoding of simple structs, when they don't implement
  custom methods (#17970)

#### Web

- http: Request.host
- net.ftp: fix dir() for file names, which contain spaces (fix #18800) (#18804)
- net.http: make listener public, and add addr in Server struct (#18871)
- net.http.chunked: return `!string` on decode (#18928)
- net.conv: rename functions to match other langs, making them easier t… (#18937)
- wasm: remove dependency on thirdparty/binaryen, webassembly backend rewrite (#18120)
- wasm: add a -wasm-stack-top flag to compiler (#19157)
- net.mbedtls: add SSLListener to allow creating SSL servers (#19022)
- picoev, picohttparser: reimplement in V (#18506)
- vweb: fix parsing of form fields, send with multipart/form-data (by JS fetch)
- vweb: make vweb route paths case sensitive (#18973)
- net.mbedtls: have shutdown close accepted connections too (#19164)
- http: add support for stream connections, and custom .on_redirect, .on_progress, .on_finish
  callbacks to http.fetch() (#19184)
- vweb: add a user_agent utility method to the vweb context (#19204)
- vweb: avoid the controllers having to be defined in specific order (#19182)

#### ORM

- orm: fix inserting sequential values (id=0), in tables with an i64 primary field (#18791)
- Add OR in where on update and delete (#19172)

#### Database drivers

- vlib: remove deprecated `pg`, `mysql`, `sqlite`, `mssql` modules. Leave only the `db.` prefixed
  `db.pg`, `db.mysql` etc
- db.mysql: add the exec family of methods (#19132)
- db.sqlite: add exec_param_many and exec_param methods (#19071)
- db.sqlite: make functions return results, breaking change (#19093)

#### Native backend

- native: move functions out of amd64.v (#18857)

#### C backend

- Fix selector code to use interface method table on closure when needed (#18736)
- Fix nested or expr call (fix #18803) (#18807)
- Ensure that `<<` and `>>` has higher precedence in the generated C code, than arithmetic
  operations (diff between C and V precedences) (#18814)
- Fix cross assign with aliased array (#18830)
- Fix generated code for returning generic result/option to comptime var (#18834)
- Fix option map with fn type value (#18849)
- Fix returning an option tuple - `fn f() ?(int,int) { return g() }` (#18851)
- Fix printing multiple fixed array (fix #18866) (#18879)
- Fix infix expr with number overflow (fix #18905) (#18936)
- Remove \r for consistency (#18962)
- Allow dump(unsafe{nil}) and dump(voidptr(123)) in the same program
- Implement fixed array of threads wait() (#19032)
- Fix an error with ptr interpolation (fix #19048) (#19049)
- Fix spawn call fn struct field(fix #18862) (#19096)
- Fix bootstrapping on older macOS Catalina
- Fix alias of array method call(fix #19125) (#19129)
- Simplifications and clean up.
- Fix mixed fixed array and array initializing (#19246)
- Fix array sort with fn call parameter (fix #19220) (#19221)
- Fix generic struct with option fn field (#19218)
- Fix comptime assign with generic result return type (#19192)
- Fix match with comptime if expr in branch (#19189)

#### Tools

- ci: add v-analyzer builds (#18835)
- ci: cleanup more the contents of the generated v_linux.zip, v_macos.zip, and v_windows.zip, use
  -skip-unused
- tools: fix vcomplete for zsh (#18950)
- tools: support a toc for projects, with single exposing module, in `v doc` (#19001)
- Add support for `v should-compile-all -c examples/`, which will delete all the produced
  executables at the end
- vgret: add install commands for ubuntu and arch to doc string (#19247)
- fast.v: add favicon to the html produced by fast.v
- vpm: implement multithreading (#19208)
- Make performance_compare.v more robust and easier to use, by allowing
  `v run cmd/tools/performance_compare.v` too
- Improve oldv windows support, make it use -municode for windows builds, make it support cmd.exe
- Make repeated runs of `oldv SAME_COMMIT -c "./v file.v"`, not use the network at all
- Help: add link to the TESTS.md at the bottom of `v help test`, run CI checks on help markdown
  files as well
- v.builder: show the number of files, types, modules, when a program is compiled with -stats
- Improve the output of parser_speed.v and scanner_speed.v

## V 0.4

*1 July 2023*

This release has a combined changelog from 0.3.1 to 0.3.5.

You can read it here:

https://github.com/vlang/v/blob/master/changelogs0.x/0.4.md

## V 0.3.5

*29 June 2023*

#### Improvements in the language

- **Coroutines with a scheduler**. Only Linux/macOS for now, requires `-use-coroutines` and
  `coroutines.sleep()` instead of `time.sleep()`. They work with IO and net, but not with GC
  for now.
- `spawn` now spawns system threads, `go` spawns coroutines.
- Static type methods: `Foo.new()` to replace factory functions like `new_foo()`.
- Smartcasting with complex conditions:
  `if sum_type is Foo && !sum_type.is_info && get_name(sum_type.info.name) == 'foo' `.
- Functions can now return fixed size arrays.
- Enum values now can have attributes.
- Generic functions as function parameters are now supported: `fn f[T](x T, i int, f_ Fn[T]) T { `.
- Anonymous structs can no longer have attributes.

#### Breaking changes

- `byte` deprecated in favor of `u8` (`byte` is automatically converted to `u8` by vfmt).

#### Checker improvements/fixes

- Disallow `Result` type aliases (`type Foo = !Bar`) and `Result` in maps (`map[key]!Type`).
- Add a missing check for taking address of literal value member.
- Fixed map initialization for maps with option values.
- Allow `a << none`, where `a` is `[]?&int`.
- Disallow multiple `else` branches in a match.
- Fix index expression with sumtype of array types.
- Remove hardcoded check for function calls for `C.stat`, `C.sigaction`, etc.
- Fix multiple embedded external module interface.
- Fix missing check for diff type on map value declaration.
- Simplify error handling in the checker (#18507).
- Option alias fixes.
- Fix alias to struct ptr on struct init.
- Sumtypes can no longer hold references.
- Fix a bug checking generic closures.
- A hard to reach limit of 1 million iterations for resolving all generics.
- Fix missing check for unwrapped shift operation.
- Fix enum max value validation.
- Add a missing mutability check for `array.delete` calls.
- Disallow `_ = <- quit`.
- Disallow type matching with primitive vars.
- Warning instead of error for unnecessary brackets in if/match.
- Include import aliases when checking for import duplicates.
- Fix inferring generic array type in nested call.
- Allow casted `enum val` and `const` as fixed array size.
- Disallow multiple return values in const declarations.
- Fix contains() with array of interfaces.
- Disallow mut for blank idents.

#### Standard library

- json: Enum value string serialization supports `[json:'alias']` to change its string values.
- Struct fields can now be skipped during JSON/ORM serialization via `[json:'-']` and `[sql:'-']`,
  in addition to `[skip]`. This allows having custom behavior for different serialization methods.
- builtin: heap usage API (gc_memory_use() and gc_heap_usage())
- math.big: refactoring, gcd fixes/improvements, overflow fixes, `mod_inverse`.
- flag: fix finalize with multiple shortargs.
- runtime: add new functions total_memory/0 and free_memory/0.
- time: small cleanup of parse_iso8601 comments, make the C.strftime declaration forwards compatible
- stbi: allow customization of number of channels in `stbi.load()`.
- stbi: add a `resize_uint8` function for resizing images in memory.
- time, x.json2: improve iso8601 time decoding.
- builtin: zero out internal map/array pointers on m.free(), to reduce the work for the GC
  mark phase for non escaping maps/arrays, used in hot loops.
- time: add more detailed error descriptions, add custom format parsing with time.parse_format.
- sync: add Mutex.destroy and RwMutex.destroy methods.
- datatypes: add Bloom filter.
- rand: add missing rand.u16(), update doc comments, add test.
- builtin: speed up string methods with vmemcpy instead of `for` loop for copying data.

#### Web

- The builtin websocket library is now thread safe.
- Enhanced builtin csrf protection in vweb.
- vweb: ability to set and get values on vweb.Context.
- vweb: support for host specific static files.
- vweb: host option added to controller, and a new host attribute.
- vweb: middleware docs improved; same with docs for `[vweb_global]` and `shared`.
- vweb: return 404 on file not found.
- net.http: copy IANA's list of methods to the http.Method enum.
- net.conv: use a pure V implementation instead of C.hton etc.
- net.html: `get_tag()` methods to find first tag occurrence.
- net.html: fixed text parsing for inline tags.
- net.html: fix parsing of nested quoted strings in code tags.
- picoev: FreeBSD support.

#### ORM

- Fixed a foreign key bug that could result in an extra insert.
- Comptime bug with `[skip]` and `[sql:'-']` fixed.
- Checker error for unsupported field types.
- Allow structs without the id field, more flexible primary keys.
- Improved docs and examples.
- Uninitialized structs are no longer inserted into related tables.

#### Database drivers

- mysql: TIMESTAMP support.
- mysql: allocate memory for each string and blob dynamically depending on its value length.
- mysql: add the ability to commit transactions.

#### Native backend

- Refactoring, splitting large files into multiple.

#### C backend

- Fix code generation for generic unions.
- Fix `[N]chan` (fixed arrays of channels).
- Fix nested fixed array instantiation.
- Fix fixed array of map.
- Fix stringification of usize struct fields (before, they were treated as 32 bit *signed* numbers).

#### Comptime

- A new `$res` comptime function to get returned value in defer block (#18382).
- Fix comptimeselector option propagation.
- A mutability check for comptime assignments.
- Fix comptime assigning to sumtype or indexexpr.
- Make comptime calls work with or-block.

#### Tools

- A new VPM site: vpm.vlang.io. A better design, discoverability of packages, descriptions, most
  downloaded packages etc.
- vpm: installation of mixed modules.
- `v ls --install -p D:\path\vls.exe` to install a local vls executable.
- vdoc: highlight comments with gray color.
- vet: allow vetting files with global variables.
- Make util.launch_tool/3 more robust, by recompiling V tools always in a known current working
  folder.

## V 0.3.4

*30 Apr 2023*

#### Breaking Changes

The following changes may break compilation of existing code or change behavior at runtime:

- `json`: enums are serialized as strings by default, `[json_as_number]` attribute can be used for
  the old behavior.

  If you are serializing enums to JSON in your application, then you will need to add the
  `[json_as_number]` attribute to keep the old behavior!

- Variable shadowing has been completely banned (previously variable names could conflict with
  module names).

#### Web

- vweb now supports live page reloading.
  The web app is instantly updated in the browser (no need to refresh the page)
  every time a **.v** or a **.html** file is changed.
- vweb is now significantly faster and more stable under load, due to a new multithreaded worker
  pool, which is much more efficient at spreading the workload among all threads equally.
- vweb now supports middleware.
- vweb now supports controllers.
  It's now possible to have multiple app structs to better separate logic.
- vweb now supports overridable `.not_found()` method for custom 404 pages in vweb.
- vweb now uses database pool.
- Fixed multipart form parsing in vweb.

#### Backends

- A new pure WASM backend, based on binaryen, a WASM `builtin` module, and a pure V WASM
  serialization library.
- Lots of fixes and new features in the native backend, including making codegen logic platform
  independent.
- Now code generated by the С backend, can be compiled by a C++20 compiler.
- C backend does not generate unused interface functions now.

#### Compiler CLI

- `v share file.v` for sharing code via the playground.
- `v up` speed up for when it hasn't been run for a long time (**vc/** bootstrapping has been
  optimized).
- `v init` no longer overwrites existing `src/main.v`.
- `v self` now uses a faster TCC backend on macOS (Intel/Apple Silicon), just like on Windows/Linux.
- A new command line flag `-e` for running short V programs on command line: `v -e "println(2+5)"` (
  works just like in Perl).
- A new `-ldflags` option, in addition to `-cflags`. Works just like LDFLAGS in C.

#### ORM

- All ORM queries now return `![]` (`Result` of an array).
  This allows handling/propagating DB errors and simplifies working with ORM (one way).
- Many ORM improvements: type checks for `limit/offset/order by/where`; support of reference objects
  in `insert`; struct fields can be used with `limit/offset`; `Connection` interface.
- ORM now supports the `like` operator:
  ```v syntax-ok
  users := sql db {
      select from User where name like 'Bob%'
  }
  ```
- A new `-d trace_orm` option to see all SQL queries generated and used by V ORM and
  `-d trace_pg_error` to trace PG errors.

#### Standard Library

- Added new `termios` module.
- `net.ssl`: types using ssl contexts can now be converted to strings via `.str()`/printed
  via `println()`.
- `v.reflection`: added type symbol info metadata.
- `crypto` and `math` modules have been updated to use `Result` instead of `Option`.
- `datatypes.LinkedList[map]` now works correctly.
- `urllib.Values.get()` now returns an Option.
- `strconv`: `v_printf()` was made private, `v_sprintf()` was deprecated. String interpolation
  should be used instead.
- `net.http`: mime types have been updated to include all official types.
- `gg`: `create_image()` now returns `!Image` instead of `Image`, allowing to handle errors.
- `sokol`: errors during image creation no longer result in a panic, but can be handled by the
  programmer.
- `sokol`: macOS apps can now be quit using **Cmd+Q**.
- `os.hostname()` and `os.loginname()` now return `Result`.
- `strconv.atoi` optimizations.
- `println()` now supports arrays with recursive references.
- `termux`: support for cross-compilation from termux to other platforms.
- `readline` module now works much better on macOS: key navigation, history, etc (now on par with
  Linux).
- `os`: fixed a memleak in `getline()`.
- `os.Process` now has a `create_no_window` option (Windows only).
- `os.Process` now has a `set_work_folder()` method to set the initial working folder of the new
  child process.

#### Option as a first class type

Final steps in making the Option type a first class type:

- If guards now work with struct fields which are `Option` functions.
  Such fields can now also be assigned to other fields/variables.
- Option receivers can no longer have methods.
- `none` can now be cast to all `Option` types, including aliases.
- Option references are now supported: `?&Type`.
- Arrays of `Option`s are now allowed.
- Allow `foo := Foo{}`, when `Foo` has an Option field, that is a struct, that has a `[required]`
  tag on its fields.

#### Compile-time Reflection

- Compile-time interface fields evaluation.
- Compile-time enum evaluation:
  ```v syntax-ok
  $for item in MyEnum.fields {
      println(item.value)
      println(item.name)
  }
  ```
- Added `$option` as a compile-time reflection type representing an any Option type.
- All special compile-time reflection types are now lowercase (`$int`, `$enum`, `$option`, etc).

#### Checker Improvements/Fixes

- Enums can no longer be initialized like structs.
- Capture variables can no longer shadow anonymous function params.
- Mixing multi-return results with other types in return statements is no longer allowed.
- Assigning anonymous structs to named structs is no longer allowed.
- `[required]` fields are now checked for embedded structs.
- Fixed a bug with closures with fixed array variables.
- Builtin methods `first/last/repeat` can now be used in custom user types (previously they only
  worked in builtin arrays).
- Generic struct initialization no longer needs explicit types to be provided:
  ```v syntax-ok
  struct Foo[T, U] {
  	a T
  	b U
  }

  foo := Foo{
  	a: 2
  	b: 'x'
  }

  println(foo)
  ```
- unsafe: dereferencing nil references is no longer allowed in the following case:
  ```v syntax-ok
  a := unsafe { nil }
  println(*a)
  ```

#### OSes

- Added basic QNX support.

#### Other changes

- Lots of documentation/readme improvements.
- Lots of playground improvements: [play.vlang.io](https://play.vlang.io), including a really cool
  feature: "Show generated C code".
- A new `[spawn_stack: 131072]` function attribute for controlling the max size of the stack of the
  spawned threads.
- Channel pop now works with an `or` block: `ch := <-self.item or { return none }`
- `it` has been renamed to `index` in array inits.
- "Is V still fast?" web-page has been sped up by splitting the result table into multiple years.

#### Development

- GitHub Copilot summaries in PRs.

## V 0.3.3

*30 Jan 2023*

#### Improvements in the language

- String interpolation simplified to just '${name}', enforced by vfmt, and updated in the entire
  code base.
- `go foo()` has been replaced with `spawn foo()` (launches an OS thread, `go` will be used for
  upcoming coroutines instead).
- vfmt now supports `// vfmt off` and `// vfmt on` for turning off the formatting locally for short
  snippets of code.
  Useful for keeping your carefully arranged matrices intact.
- Match branch range expressions with consts: `match x { const1...const2 {} }`
- Hot code reloading via `[live]` is now supported in imported modules, not just the main module.
- Syntax sugar for map inits without needing explicit casts for interfaces:
  `all.children := { "abc": rect, "def": ui.rectangle()}`.
- `$embed_file()` fixes, including variable args support.
- `none` fixes: no longer allowed to be used as a separate type, `dump()` support, not allowed
  inside `unsafe`.
- Const functions: `const y = term.yellow`, then `println(y('abc'))`.
- Builtin type names can no longer be used as identifiers.
- Generic `typeof[T]()`, `sizeof[T]()`, `isreftype[T]()` functions.
- Deprecated `-error-limit` in favour of the documented `-message-limit` option.
- Maps now support aliased keys.
- Operator overloading now works with reference types.
- Generic struct inits with nested generic structs and generic optional types are now allowed.
- During array creation, `len:` is required when using default values for the array.
- Optimized one byte `[]u8` arrays creation.
- Recursive aliasing is no longer allowed (e.g. `type Alias = map[string]Alias`).

#### Breaking changes

- `[]` is now used for generics instead of `<>`.
- Accessing a pointer map value requires an `or {}` block outside `unsafe`.

#### Checker improvements/fixes

- Lots of fixes in the type checker.
- Int signedness mismatch is now checked: `cannot use literal signed integer as u8`.

#### Standard library

- `math.vec` module for generic vector math including 2D, 3D, and 4D vector operations.
- Builtin stb_image.h used by gg has been updated to the latest v2.28.
- All of vlib has been updated to use separate Option/Result types.
- To avoid confusion, all references in the code and documentation to `Optional` have been replaced
  with `Option`.
- `gg.Context` pipeline has more effects, including the `additive` effect.
- Much cleaner eof checks in `os`: refactor `err == IError(os.Eof{})` to `err is os.Eof`.
- Lots of work on `x.json2`, the pure V json encoder, soon to become official.
- New `v.reflection` module for runtime reflection.
- Improved `os.mv()`, which now works consistently even across different windows drives/mount
  points.
- `string.trim_indent()`, useful with multi line strings, that start/end with new lines and
  indentation.
- Reduced memory consumption in the `crypto` modules.
- Official V UI library is now licensed under MIT.
- Deprecated `math.util` and `math.mathutil` have been removed.
- New time format support: `time.format_rfc3339()`.
- `encoding.html.escape()`.
- All public functions in the `hash` and `encoding.base32` modules have been documented.
- New `crypto.pem` module.
- New `map.reserve()` method.

#### Web

- Improved vweb stability under load.

#### ORM

- Various ORM fixes and improvements, including string interpolation support, type checks, fn calls
  in `where`.

#### Database drivers

- VFS support in the builtin `sqlite` module; `sqlite.get_affected_rows_count()`.
- Improved `pg` compatibility with older PostgreSQL versions before 2014.
- `sqlite`, `pg`, `mysql` have been moved to `db.sqlite`, `db.pg`, `db.mysql`.

#### Native backend

- Operator support for floats, multi return.

#### Comptime

- Improved compile time checks, like `$if x is Type {`;
  `$if T in [$Array, $Struct, $Alias, $Function] {`.
- `$for in` works with alias types.
- New comptime features for fields: `field.is_<field>`, `field.is_alias`, `field.is_enum`.

#### OS support

- Installation instructions for using V on NixOS.
- Better `make` support for OpenBSD.
- Much improved experience for `v install pcre` on Windows (it now bundles its own .c files, so it
  compiles cleanly, even if the platform does not have another pcre package installed).
- V can now be compiled with tcc on latest macOS and Apple Silicon.

#### Tools

- fast.vlang.io fixes & improvements, new server.
- New official IntelliJ plugin: https://intellij-v.github.io.
- Lots of new language documentation, a nicer table of contents.
- Improved documentation for most of the vlib modules
- `makev.bat` & `v up` improvements on Windows.
- TeamCity test runner support via `v -test-runner teamcity foo_test.v`.
- CI optimizations for faster runs.
- New official AdventOfCode repo with AOC solutions, also added to CI.
- More detailed timings in `v -show-timings`.
- `v new <name> web` for quickly scaffolding new web projects.

## V 0.3.2

*31 Oct 2022*

#### Improvements in the language

- New simplified string interpolation: `println("Hello, {name}!")`. It will be the only way, old
  syntax (`${name}` and `$name`)
  will be deprecated.
- Easier custom error creation: `return MyCustomErr{}` instead of `return IError(MyCustomErr)`.
- All floats outputs now have `.0` conditionally appended to them to improve clarity.
- Custom integer enum types: `enum Xyz as u64 {`.
- AST transformer fixes and optimizations.
- Stylistic improvements and bug fixes in vfmt.
- Casting integers to enums now requires `unsafe{}`.
- Improved error and warning messages.
- Parallel compilation now uses `sync.Pool`.
- `-skip-unused` fixes, soon to be made the default.

#### Breaking changes

*No breaking changes*

#### Checker improvements/fixes

- Improved type checker: lots of new type checks and fixed checker bugs.
- Unused last expression in `if` is now checked.
- Anonymous structs visibility issues fixed.

#### Standard library

- `net.ssl` has been migrated from a dynamically linked OpenSSL to a statically linked Mbed TLS.
  This means that V binaries will no
  longer have an OpenSSL dependency. OpenSSL can still be enabled via `-d use_openssl`.
- msgpack module for decoding/encoding msgpack. (`v install msgpack`)
- Most of vlib has been updated to use the new Option/Result types.
- net, net.http, vweb bugs and fixes.
- QuadTree and RingBuffer types in `datatypes`.
- Forward iterator for `datatypes.LinkedList<T>`, forward and backward iterators for
  `datatypes.DoublyLinkedList<T>`.
- A new `maps` module, similar to existing `arrays`. It has generic `filter`, `flatten`, `invert`,
  `to_map`, `to_array`, `from_array`
  functions.
- `utf8.is_number()`, `utf8.is_space()` functions.
- New `encoding.base32` module.
- `gg.TouchPoint` to differentiate between different types of touch input.
- `str.int()` conversion speedup (without -prod).

#### Web

- `vweb.csrf` module.

#### ORM

- Support parenthesized expressions like
  `select from User where (name == 'Sam' && is_customer == true) || id == 1`.

#### Native backend

- Lots of native backend improvements, including library calls, comptime conditionals, enums, method
  definitions/calls, structs.

#### V interpreter

- Some further interpreter work.

#### C backend

- cgen cleanups.

#### OS support

- Removed the need for the `[console]` attribute in Windows GUI apps.
- More precise WINAPI declarations for easier integration on Windows.
- More CI tests on FreeBSD.

#### Tools

- New stunning playground with an improved look and feel, a much better and more responsive editor,
  code sharing by link, more convenient keyboard control, reusability for potential embedding:
  https://play.vlang.io.
- Improved call tracing via `-trace-calls`.
- Lots of documentation improvements, including a better documentation of the recent Option/Result
  split.
- V REPL: Home/End keys support. Lots of clean up.

## V 0.3.1

*31 Aug 2022*

#### Improvements in the language

- Anonymous structs.
- Lots of bug fixes: 90% of all bugs ever submitted are closed.
- New keyword/type: `nil`. Only to be used inside `unsafe`. Replaces `voidptr(0)`.
- V can now find code in the `src/` directory. This allows making V repos much cleaner.
- Support `assert condition, extra_message`, where the `extra_message` will be evaluated and shown
  if the assertion fails.
- Operator overloading now works with aliases and generics.
- Scanner optimizations.
- Using C's #define is no longer allowed in normal V code, only in `.c.v` files.

#### Breaking changes

- Anonymous sumtypes have been removed (deprecated for now) due to complicating the language and the
  compiler too much.

#### Checker improvements/fixes

- More type checks.
- Lots of fixes in `shared` types.

#### Standard library

- `os.mkdir()` now has an optional `mode` parameter.
- `encoding.csv` is now generic, supports bools, accepts a custom delimiter, and is compatible with
  io.Reader/io.Writer.
- `datatypes` module now uses operator overloading.
- All `datatypes` types can be converted to V arrays.
- `smtp` improvements including multiple recipients and base64/utf8 support.
- `arrays.carray_to_varray<T>()` for converting C arrays to V arrays.
- `strconv.v_sprintf()` has been deprecated in favor of string interpolation.
- TOML module now supports `[toml:...]` attributes, just like the JSON module.
- `os.walk()` is no longer recursive (still works the same).
- `io` has been migrated to `Result`.
- Third party window control in Sokol.
- `string.replace_char()`, `math.round_sig()`.
- Improved multiplication performance in `math.big`.

#### Web

- `net.urllib` ipv6 support.
- `net.Http.Response.text` renamed to `body`.
- `net.websocket` timeout is now configurable.

#### ORM

- ORM functions now return `Result`, so the errors can be handled.

#### Database drivers

#### Native backend

- Major improvements to the fast native backend including linking support on Linux. The goal is to
  be able to self host V soon.

#### V interpreter

- V interpreter improvements.

#### C backend

- Parallelized cc step. Speeds up -prod and clang/gcc compilation by 300-500% (depending on
  the number of cores). Experimental and hidden behind a -parallel-cc flag, soon to be the default.
- Intel C compiler support.
- Go backend fixes.
- `#preinclude` for low level C interop.

#### OS support

- Full termux support via `$if termux {`, more predictable logging on Android.
- Older macOS support (<10.12).
- Windows code has been removed from `v.c` distributed on non-Windows systems. (`v_windows.c` is
  used on Windows.)

#### Tools

- DOOM is now translated/compiled and launched on CI servers. A screenshot of the running game
  is made via `vgret` and is compared to the expected result.
- VLS performance improvements, especially on Windows.
- `v ls` tool for installing, for updating, and for launching VLS (V Language Server).
- `v doc` now has syntax highlighting.

## V 0.3

*30 Jun 2022*

- C to V translation via C2V: `v translate file.c`. (Demo
  video: [Translating DOOM from C to V, building it in under a second and running it!](https://www.youtube.com/watch?v=6oXrz3oRoEg))
- Lots of bug fixes in V, cgen, and C interop to allow running translated DOOM.v.
- Programs built with the V compiler no longer leak memory by default.
- Closures. All operating systems are
  supported. ([Demo](https://x.com/v_language/status/1528710491882852352))
- `Option` and `Result` are now separate types: `?Foo` and `!Foo` respectively. Old code will
  continue working for 1 year and will result in a warning/hint.
- Hundreds of new checks in the type checker.
- All V's backends have been split up into separate processes. As the result, building V got 26%
  faster.
- Maps and arrays can now return options: `m[bad_key] or { ... }`, `if x := arr[key] { ... }`.
- `ustring` has been replaced with `[]rune` (works just like in Go).
- Maps can now have non-string keys.
- A new compiler pass for transforming the AST (doesn't slow the compiler too much, adds about 25ms
  to `v self`). It eliminates unreachable branches and performs other simple optimizations and
  transformations.
- C backend is now parallel (just the cgen part for now).
- Lots of compiler source code clean up and minor optimizations. The compiler got ~30% faster
  according to fast.vlang.io.
- Better compiler source code organization (absolutely necessary as it's surpassed 100k loc).
- The naming of V's integer types is now more consistent: `byte` has been renamed to `u8`. Old code
  will continue working for 1 year and will result in a warning/hint.
- The typo detector now highlights the suggested name so that it's more visible.
- `datatypes` module now has `Heap, Queue, Stack, BSTree, LinkedList`.
- Interfaces can now be embedded (like structs).
- vlib now has a TOML parser, fully compatible with TOML 1.0.
- Lots of work done on the V.js backend, including the graphics library, which has been ported to
  V.js.
- JS promises, await (V.js).
- It's now possible to do more complex array initialization by using each individual element of the
  array (`[]int{init: it}`).
- Unsigned right shift operators `>>>` and `>>>=` have been added to V. (They work exactly like in
  Java.)
- `-nofloat` option, which is useful for writing kernels and for embedded systems without an FPU (
  used in Vinix).
- Generic interfaces.
- TCC is now bundled with the language, this allows building V programs without an external C
  compiler dependency.
- Null can be used in `unsafe` only (for example, for C interop).
- Pointer arithmetic and comparing pointers to numbers is now also only allowed in `unsafe`.
- Inline sumtypes.
- New module `compress.gzip`.
- Lots of `net`/`net.http`/`vweb` fixes (also used for the upcoming Gitly launch).
- IPv6 support.
- `net.http` headers are now enum fields instead of strings. This allows to avoid typos and offers
  autocomplete.
- Struct field deprecation.
- Static GC (no longer a dynamic lib dependency).
- New various algorithms for random number generation: MT19937RNG, etc  (module `rand`).
- Fix immutability bugs that allowed to bypass compiler immutability checks and modify
  const/immutable values.
- Lots of fixes in the JSON serializer.
- Heap allocated only structs marked with `[heap]`.
- Significantly improve lots of error messages, make them more clear, suggest hints.
- Bug fixes and new features in the pure V `regex` module.
- Lots of new drawing functions in the graphics module (like
  `gg.draw_polygon_filled(), gg.draw_arc_empty()` etc)
- Builtin FPS display in `gg`.
- Latest Sokol backend in `gg`.
- Advanced CI tests for the graphics module. Graphical apps are run on GitHub Actions instances,
  their output is saved to an image, uploaded, and compared to the expected result.
- More bug fixes in generics.
- Bug fixes in aliases. They can now fully replace the types they alias.
- `[minify]` struct attribute for struct minification.
- `for in` now works with fixed arrays.
- The parser was made a bit faster by skipping `vfmt` code when not in `vfmt` mode (by using
  `-d vfmt`).
- Lots of vfmt improvements, especially with comments.
- Experimental `#[index]` syntax for negative indexing (like in Python, but needs special syntax
  instead of being used by default).
- Visibility bug fixes in modules (`pub`).
- Error propagation in complex expressions (e.g. `foo(bar()?)`).
- Optionals can now by used in consts (`const x := opt() or {}`).
- Lots of new documentation, including vlib modules documentation and the official V Documentation.
- vpm improvements (including a new vpm mirror).
- `sync` improvements including `sync.thread_id()`, `sync.Once`..
- V can now be used to generate object files (`foo.o`) that can be used in existing C projects.
- `-usecache` and `-skip-unused` fixes, they are close to being on by default.
- Lots of Windows issues fixed.
- Amazon Linux support.
- Fixes in shared maps and arrays.
- `term.ui` improvements, including multi byte/UTF-8 events.
- New `crypto` modules, including `crypto.des, crypto.cipher, crypto.blowfish`.
- Comptime fixes.
- 4 byte bool option (`-d 4bytebool`) for compatibility with some C software.
- `strconv` (pure V formatting module used in string interpolation) fixes and performance
  improvements.
- ORM fixes (pg, mysql, sqlite). Tables are now created automatically based on the V structs, no
  more need in sql files to create tables for apps.
- `volatile` keyword.
- `"stringliteral".len` optimization (replaced by the actual number by the new `transform` pass).
- Lots of inline assembler improvements (it's used a lot in Vinix).
- Many new functions in the `math` module.
- Separators in number literals: `1_000_000`.
- `strings.Builder` optimizations and new methods.
- Autofree fixes (still not production ready, hidden behind the `-autofree` flag).
- Lots of Android fixes in V and in vab.
- Lots of commits to the native backend (amd64/arm64).
- V interpreter fixes. (Still at an early stage.)
- Go2V translator has been started by the community, and can already translate simple programs.
- An early version of the Go backend (`v -b go -o file.go file.v`).

## V 0.2.4

*30 Aug 2021*

- Introduce `isize` and `usize` types, deprecate `size_t` in favor of `usize`.
- Add `datatypes` and `datatypes.fsm` modules.
- Add `compile_error` and `compile_warn` comptime functions.
- Bare metal support. Vinix OS kernel is now being developed in V.
- Builtin web framework vweb is now multithreaded, all CPU cores are used.
- String interpolation and struct stringers are now implemented in pure V
  with a much cleaner and faster implementation. Previously libc's `sprintf`
  was used.
- Improved `unused variable` warning. Assigning to a variable no longer marks it as used.
  *... lots of missing changelog for this version, sorry (will update a bit later)*

## V 0.2.2 - 0.2.3

*22 Jan 2021*

- Allow interfaces to define fields, not just methods.
- `vweb` now uses struct embedding: `app.vweb.text('hello') => app.text('hello')`.
- Consts can now be declared outside of `const()` blocks: `const x = 0`.
- Overloading of  `>`, `<`, `!=`, `==`, `<=` and `>=` operators.
- New struct updating syntax: `User{ ...u, name: 'new' }` to replace `{ u | name: 'new' }`.
- `byte.str()` has been fixed and works like all other numbers. `byte.ascii_str()` has been added.
- Smart cast in for loops: `for mut x is string {}`.
- `[noinit]` struct attribute to disallow direct struct initialization with `Foo{}`.
- Array decompose: `[1, 2, 3]...` is now `...[1, 2, 3]`
- Treating `enum` as `int` and operations on `enum` except `==` and `!=` are removed for strict type
  checking.
- Support `[manualfree] fn f1(){}` and `[manualfree] module m1`, for functions doing their own
  memory management.
- Allow usage of `<` and `>` operators for struct in `.sort` method for arrays, i.e.
  `arr.sort(a < b)`.
- Auto generate assignment operators like `+=`, `-=`, `*=`, `/=` and `%=` if the operators are
  defined.
- Colorize and improve failing tests output.
- Fix `go` with a generic function: `go test<string>(c, 'abcd')`.
- Add comptime `x := $embed_file('v.png') println(x.len) println(ptr_str(x.data()))`, for embedding
  files into binaries.
- Advanced vdoc search on mobile layout.
- string's `left()`/`right` were removed in favor of slicing syntax: `str[..pos]`.
- gg: native graphics mode on macOS/iOS (using Cocoa Drawing API).
- Full path to consts must be specified everywhere. This makes it easy to distinguish them
  from local variables.
- `__offsetof` for low level needs (works like `offsetof` in C).
- vfmt now preserves empty lines, like gofmt.
- Support for compile time environment variables via `$env('ENV_VAR')`.
- Allow method declaration of `==` and `<` operators and auto generate `!=`, `>`, `<=` and `>=`.
- support `dump(expr)`, i.e. tracing of both the location, name and value of an expression
- deprecate os.exec in favour of os.executable() which does *NOT* return an option, when the command
  was not found

## V 0.2.1

*30 Dec 2020*

- Hashmap bootstrapping fixes.
- Array decomposition to varargs: `fn sum(i ...int) int` => `a := [2,3,4] println(sum(a...))`
- HTML module docs generated by vdoc now have global search.

## V 0.2

*22 Dec 2020*

- Compile-time memory management via `-autofree` (not production ready
  yet). [Video demonstration](https://www.youtube.com/watch?v=gmB8ea8uLsM).
- Channels and locks.
- Thread safe typed arrays via keyword `shared`.
- Struct embedding.
- IO streams (`io.Reader`, `io.Writer` etc).
- A powerful websocket module that conforms to RFC 6455 and passes the Autobahn test suite (498
  client tests and 249 server tests).
- The `net` module is now non blocking and is more feature complete providing similar API to Go.
- V's graphics module now uses Metal/DirectX/OpenGL instead of just OpenGL.
- V can now run in the browser via WASM and execute V code by translating it to JavaScript:
  https://v-wasm.now.sh
- V binaries for Linux/Windows/macOS are now built and deployed automatically via GitHub Actions.
- Smart casting for sumtypes and interfaces, including complex expressions:
  `if x.expr is int { println(x.expr + 1) }`.
- Clean and easy way to sort arrays: `users.sort(a.name > b.name)`.
- A huge amount of `vfmt` fixes and improvements. It has now reached a point where it can be safely
  used on any V source file.
- A new CI job that runs `v fmt -verify` on the entire code base, a new command that makes sure the
  file/directory
  has been vfmt'ed. This ensures that all code submitted to the V project is formatted.
- A new tool `v vet` for analyzing the project and finding potential bugs and errors.
- A new `term.ui` module for building dynamic terminal UIs with an example editor written in it.
- Early iOS and Android support.
- All missing ORM features from the old backend were brought back.
- Magic `it` variable has been replaced with smart casts (the change is completely handled by vfmt).
- Cross-compiling to Windows and Linux brought back.
- C2V can now generate wrappers. Example: https://github.com/medvednikov/libsodium. (C2V will be
  released by 0.3)
- C++ compiler support: code, generated by the C backend can now by compiled by C++ compilers.
- Short generics syntax: `foo(5)` instead of `foo<int>(5)`.
- Cached modules via `-usecache`. Faster compilation due to not needing to rebuild the entire vlib
  for
  each program. Will be enabled by default in 0.2.1.
- New improved sum types implementation.
- Lots of errors that happen often during the development cycle were turned into warnings to
  increase
  development speed. They are still errors in production builds.
- Labeled `break` and `continue`.
- Lots of documentation. The official language documentation grew 3 times in size.
- `modules.vlang.io` is now generated automatically on every commit.
- Builtin compile-time JSON serializer now supports `time.Time`.
- Fixes in type aliases, to make them behave just like the types they alias.
- `array.contains(element)` is now generic.
- Lots of improvements in the JS backend and its type system.
- Simpler and more constinent function arg syntax: `foo(a int, b int, c string)` instead of
  `foo(a, b int, c string)`
- Lots of fixes and optimizations in the hashmap.
- Lots of missing checks in the type checker were added (for example, checking the correct usage of
  public struct fields).
- Mutability bug fixes
- Taking the address of a map value is no longer allowed, like in Go.
- Matrix multiplication.
- A new `#pkgconfig` flag to provide platform independent way to get compilation flags for C
  libraries/packages.
- Explicit parentheses requirement in complex boolean expressions.
- `println` was made even smarter, and can now handle complex types.
- Precompiled text templates can now be used outside of vweb via `$tmpl()`.
- Gitly, a big web application written in vweb has been released: https://github.com/vlang/gitly
- `['/:arg1/:arg2/action']` vweb action attribute for easily getting query parameters assigned to
  method arguments.
- Improved performance of text rendering, `gg.text_width()`.
- Webview module in V UI.
- Binary enum flags.
- `[export]` attribute to change exported function name (for example for calling from a C library).
- `unsafe` fixes and improvements.
- Improvements to rand: `rand.ulid()`, `rand.uuid()`, a unified customizable PRNG API.
- Hundreds of other fixes, features, and tests (from now on the changelog will be updated
  right away as the feature/bug fix lands).

## V 0.1.27

*5 May 2020*

- vfmt has been re-written from scratch using the new AST parser.
  It's much faster, cleaner, and can format
  files with compilation errors.
- `strconv`, `sprintf`, and `printf` in native V, without any libc calls.
- Interfaces are now a lot more stable and have all expected features.
- Lots of x64 backend improvements: function calls, if expressions, for loops, local variables.
- `map()` and `filter()` methods can now be chained.
- New `[]int{cap:cap, len:len}` syntax for initializing array length and capacity.
- New `is` keyword for checking the type of sum types and interfaces.
- `as` can now be used to cast interfaces and sum types.
- Profiling with `-profile`. Prints a nice table with details about every single function call:
  number of calls, average time per call, total time per function
- `import(xxx)` syntax has been removed in favor of `import xxx` for simplicity and greppability.
- Lots of fixes and improvements in the type checker.
- `time.StopWatch`
- `dl` module for dynamic loading.
- Automatic `str()` method generation for every single type, including all arrays.
- Short struct initialization syntax for imitating named function args: `foo(bar:0, baz:1)`.
- New operator `!in`.
- Performance improvements in critical parts of the builtin data structures (array, map).
- High order functions improvements (functions can now be returned etc).
- Anonymous functions that can be defined inside other functions.
- Built-in JSON module is back.
- Lots and lots of new tests added, including output tests that test error messages.
- Multiple errors are now printed, the compiler no longer stops after the first error.
- The new JS backend using the AST parser (almost complete).
- Variadic functions.
- `net.websocket` module (early stage).
- `vlib` is now memory leak free, lots of `autofree` improvements.
- Simplified and cleaned up `cmd/v`, `v.builder`.
- V UI was updated to work with the new backend.

## V 0.1.25

*1 Apr 2020*

- The entire compiler has been re-written with an AST parser.
  The code is now a lot cleaner and more maintainable.
  ~15k lines of old compiler code were removed.

## V 0.1.24

*31 Dec 2019*

- A new parser/generator built on top of an AST that simplifies code greatly
  and allows to implement new backends much faster.
- Sum types (`type Expr = IfExpr | MatchExpr | IntegerLiteral`).
- B-tree map (sped up the V compiler by ~10%).
- `v fmt -w`.
- The entire code base has been formatted with vfmt.
- Generic structs.
- SDL module.
- Arrays of pointers.
- os: `is_link()`, `is_dir()`, `exists()`.
- Ranging through fixed size arrays.
- Lots of fixes in ORM and vweb.
- The first
  tutorial: [building a simple web application with vweb](https://github.com/vlang/v/blob/master/tutorials/building_a_simple_web_blog_with_vweb/README.md)
- Match expressions now must be exhaustive.
- freestanding: `malloc()`/`free()`.
- `++` is now required instead of `+= 1` for consistency.
- Interpolated strings now allow function calls: `println('val = $get_val()')`.
- `string.replace_each([])` for an efficient replacement of multiple values.
- More utf8 helper functions.
- `-prealloc` option for block allocations.
- `type` aliases.
- Running `v` with an unknown command will result in an error.
- `atof` implementation in pure V.
- Enums can now have negative values.
- New `filepath` module.
- `math.factorial`.
- `ftp` module.
- New syntax for casting: `val as Type`.
- Fewer libc functions used (soon V will have no dependency on libc).

## V 0.1.23

*30 Nov 2019*

- [Direct x64 machine code generation](https://github.com/vlang/v/issues/2849).
  Hello world being built in 3 milliseconds.
- Bare metal support via the `-freestanding` flag, to build programs without linking to libc.
- Prebuilt V packages for Linux, macOS, and Windows.
- `string.index()` now returns `?int` instead of `int/-1`.
- Lots of fixes in Generics.
- vweb framework for developing web applications is back.
- Vorum, the forum/blogging software written in vweb, can now be compiled and has been added to CI.
- REPL, `v up` have been split up into separate applications to keep the core V compiler small.
- V now enforces short enum syntax (`.green` instead of `Color.green`) when it's enough.
- V UI for macOS.
- Interfaces have been rewritten. `[]interface` support.
- `os.cp()` for copying files and directories.
- Additional compile-time flags: `$if clang, msvc, mingw, x32, x64, big_endian, little_endian {`.
- All C functions now have to be declared, all missing C functions have been defined.
- Global variables (only with the `-enable-globals` flag)
  for low level applications like kernels and drivers.
- Nothing can be cast to bool (previously code like `if bool(1) {` worked).
- `<<` and `>>` now work with all integer types.
- V detects Cygwin and shows an error (V supports Windows natively).
- Improved type checking of some operators (`%, |, &` etc).
- Windows 7 support.
- `println(true)` now prints `true` instead of `1`.
- `os.exec()` now uses `CreateProcess` on Windows.
- fast.vlang.io website for monitoring the performance of V after every commit.
- On Windows Visual Studio is now used automatically if GCC is not installed.
- vfmt!
- Lots of cleaning up in the compiler code.
- Multi-level pointers in unsafe code (`****int`).
- MSVC backtrace.
- `$if os {` blocks are now skipped on a different OS.
- C string literals (`c'hello'`).
- AlpineLinux/musl fixes + added to CI.
- Inline assembly.
- Clipboard module (Windows, macOS, X).
- `foo()?` syntax for error propagation.
- Docs have been migrated from HTML to `doc/docs.md`.
- `eventbus` module.
- Haiku OS support.
- `malloc/free` on bare metal.
- `utf8` helper functions (`to_lower()`, `to_upper()`, etc).
- Optimization of `for c in str {`.
- `string/array.left/right/slice/substr` were removed (use `[a..b]` slicing syntax instead).

## V 0.1.22

*28 Oct 2019*

- Generic functions (`fn foo<T>(bar T) T {`) with varargs support.
- `array[start..end]` and `string[start..end]` slicing syntax.
- Optimized `array.filter()` and `array.map()`.
- `sqlite` module.
- Cached modules for faster compilation.
- Dramatic compilation
  optimizations: [V now compiles itself in 0.10 - 0.30 seconds](https://github.com/vlang/v/wiki/The-V-language-now-compiles-itself-in-0.09-seconds)
- V scripts (simpler and cross-platform alternative to Bash).
- Infinite multi-dimensional arrays (`[][][]int`).
- `unsafe`.
- `[deprecated]` attribute.
- `[if]` function attributes for compile time function exclusion for performance.
- `switch` has been completely removed from the language and replaced by
  `match` everywhere.
- `pub struct` and `pub const`, previously all structs and consts were public
  by default.
- `musl` support (V can now run on, for example, Alpine Linux).
- Module header generation. V now supports closed source modules, which are still
  used in some industries.
- Constants were added to typo suggestions.
- `color in [.green, .red, .blue]` now works without specifying `Color.green`.
- V compiler is now a module that can be used by other programs.
- Backtraces now have source lines on Linux.
- `runtime.nr_cpus()`.
- `fn init()` for module initialization.
- `a in [1, 2, 3]` optimization: no array gets allocated.
- Raw strings: `s := r'hello\nworld'`.
- `if a := func() { }` syntax for handling options.
- f32/f64 comparison now uses machine epsilon by default.

## V 0.1.21

*30 Sep 2019*

- `none` keyword for options.
- Solaris support.
- All table lookup functions now use `none`.
- varargs: `fn foo(bar int, params ...string) {`.
- Double quotes (`"`) can now also be used to denote strings.
- GitHub Actions CI in addition to Travis.
- `-compress` option. The V binary built with `-compress` is only ~90 KB!
- More memory management.
- Unused modules result in an error.
- "Unused variable/module" errors are now warnings in non-production builds.
- Duplicate methods with the same name can no longer be defined.
- Struct names must be capitalized, variable/function names must use snake_case.
- Error messages are now even nicer!
- Lots of fixes in automatic `.str()` method generation for structs and arrays.
- ~30% faster parser (files are no longer parsed separately for each pass).
- `_` is no longer a variable, but an actual syntax construct to skip unused values, like in Go.
- Multiple returns (`fn foo() (int, string) {`).
- `!` can now only be used with booleans.

## V 0.1.20

*17 Sep 2019*

- JavaScript backend!
- Hundreds of C warnings were fixed. `gcc v.c` now builds without
  any warnings.
- The mutability check now applies to function args (mutable
  receivers that are not modified result in a compilation error).
- V tests now show how long each test took.
- Official Android support (only console applications via Termux for now).
- Typo check. If a variable/function/module etc is misspelled,
  V will suggest the correct name.
- Lots of Microsoft C fixes, and a separate Travis instance for
  this backend.
- Bitwise operators `|`, `^`, `&` no longer work with booleans.

## V 0.1.19

*12 Sep 2019*

- Lots of refactoring, simplifications, and optimizations in the compiler.
- Experimental memory management at compilation (only for the V compiler itself for now).
- Lots of ORM fixes.
- Functions can now be inlined via the `[inline]` attribute.
- New `mysql` module.
- Better error format that is supported by all major editors (go to error).
- Error messages now point to the actual place where the error happened.
- Custom json field names: `struct User { last_name string [json:lastName] }`.
- Raw json fields via the `[raw]` attribute.
- All C code was removed from the `freetype` module.
- `gg` module can now render all Unicode characters.
- `[typedef]` attribute for imported C struct typedefs.
- Support of Objective C interfaces (primarily for using Cocoa).
- REPL: clear command and custom functions.
- REPL tests (which are also used for testing certain compiler errors).
- Syntax bug fixed: `foo[0] += 10` is now possible.
- http: support plain HTTP protocol and follow redirects.
- http: header data is now processed correctly.
- net: basic UDP support.
- `import const` was removed from the language.
- `array.contains()` was removed from the language (`in` should be used instead).
- `[0; len]` syntax was removed (replaced with a simpler `[0].repeat(len)`)
- Primitive aliases were removed to simplify the language.
- GitHub supports V now!
- Backtraces are now printed on panics.
- A new awesome `readline` module.
- V.c is now regenerated automatically after every commit.
- A bug with struct ordering was fixed, now structs can be declared in any order.
- V modules can now be built with `v build module`.
- `@FILE, @LINE, @FN, @COLUMN` for debugging.

## V 0.1.18

*16 Aug 2019*

- Built-in ORM (`uk_customers = db.select from Customer where country == 'uk' && nr_orders > 0`).
- Map initialization syntax: `m := { ‘foo’: ‘bar’, ‘baz’: ‘foo’ }`.
- `map.delete(key)`.
- `libcurl` dependency was removed from the `http` module.
- All function arguments are now immutable by default (previously they could be
  modified inside the function).
- `http` functions now return options.
- `sync.WaitGroup`.
- `vweb` static files serving.
- `crypto.rand` module.
- `v up` to update V.
- SChannel support on Windows.
- `net.urllib` module.
- vpm package manager, `v install`.
- `()` are now required in complex bool expressions: `(a && b) || c` instead of `a && b || c`.
- All arrays now have a default `.str()` method.
- Bootstrapping V with MSVC.
- Experimental `≠` etc support.
- `encoding.csv` module.
- `$if debug {` for running code in debug mode only.
- Map struct fields are now initialized automatically, just like arrays.
- Maps now support array values.
- `json` functions can no longer be used if the `json` module is not imported.

## V 0.1.17

*29 Jul 2019*

- `vweb` module for developing web apps in V.
- vtalk, open source V forum software.
- Generics (very limited right now, but they will be gradually improved).
- Comptime codegen (`foo.$method()` where `method` is a string).
- `@` for escaping keywords (e.g. `struct Foo { @type string }`).
- Windows Unicode fixes (V can now work with non-ASCII paths etc on Windows).
- Fix mutable args bugs + don't allow primitive arguments to be modified.
- Declaring a mutable variable and never modifying it results in a compilation error.
- Interactive debugging support.
- `sync` module for Windows.
- `#!` support on Unix systems (V scripts).
- Lots of Visual Studio fixes.
- `crypto.aes` and `crypto.rc4` modules.
- Internal modules.

## V 0.1.16

*23 Jul 2019*

- V can now be used with Visual Studio!
- Hot code reloading now works with graphical applications (e.g. graph.v, bounce.v).
- Compile time memory management for arrays.
- High order functions.
- `match` expression (replacing `switch`).
- Import cycle detection.
- `crypto/md5`, `crypto/sha256`, and `crypro/sha512` modules.
- `os.executable()` - a cross platform function that returns full path to current executable.
- `~/.vlang` and `VROOT` were removed entirely. The installation is a lot cleaner now.
- V can now be packaged for all Linux distros.
- Arch Linux package.
- `string(bytes_buffer, len)`, `string(bytes_array)` casts.
- Multiple `defer`s.
- `key in map` syntax (replacing `map.exists(key)`).

## V 0.1.15

*15 Jul 2019*

- FreeBSD, OpenBSD, NetBSD, DragonFly support.
- Hot reloading now works with graphical applications: [bounce.v](examples/hot_reload/bounce.v)
- VROOT was removed, the installation process is now much simpler.
- `defer` statement.
- map.v was re-written. It's now much faster.
- `for key, val in map` syntax.
- `flag` module for parsing command line arguments.
- `zip` module.
- `crypto/sha1` module.
- Submodules and module aliases (`import encoding.base64 as b64`).

## V 0.1.14

*12 Jul 2019*

- `gg` module Windows support, V Tetris runs on Windows.
- Compile `glad` and `cJSON` only once. Programs using `gg` or `json` compile a bit faster.
- `v.c` has been cleaned up and minimized (~16k => ~10k lines of code).
- `type` aliases can now have methods.
- Const overflow check during compilation (`byte(1000)` will no longer compile).

## V 0.1.13

*10 Jul 2019*

- New enum syntax (`token == .name`), enum values are no longer global consts.
- Submodules (`import encoding.base64`).
- Hot code reloading.
- Special `err` variable for getting error values.
- Complex numbers.
- `<<` can now append arrays (`numbers << [1, 2, 3]`).
- Lots of Windows fixes (Windows still needs some work).
- Lots of REPL improvements (e.g. `>> 2 + 3` works now, no `println` required).
- The website was made easily translatable, it's now partially available in several languages.

## V 0.1.12

*4 Jul 2019*

- V can finally compile itself on Windows (https://github.com/vlang/v#mingw-w64).
- `os` module now uses options in all functions that return `File`.
- Lots of bugs with options were fixed.
- `println` was optimized. It no longer results in allocations.
  Now it also works correctly with all integer types.
- Lots of `vfmt` fixes, it will be enabled tomorrow.
- New `strings` module.
- Lots of other fixes and improvements, thanks to all the contributors.

## V 0.1.11

*1 Jul 2019*

- Cross compilation for Windows!
- Lots of Windows fixes.
- socket.v.
- maps fixed.

## V 0.1.9 - 0.1.10

*29 Jun 2019*

- Windows support via MinGW-w64. Pre-built Windows binary.
- File structure has been simplified: all vlib modules were moved to the vlib/ directory,
  makefile was moved to the root.
- One single archive with pre-built binaries for all operating systems.
- `mut var := val` was fixed (previously `mut var = val` was allowed as well).

## V 0.1.8

*28 Jun 2019*

- Single file programs without `fn main` now work as expected.
- REPL has been fixed: it now supports imports, consts, function definitions, etc.

## V 0.1.7

*27 Jun 2019*

- All C code in the compiler and vlib has been replaced with V.
- `#` syntax for embedding C code has been removed.
- Exported functions now need to be marked with `pub`, all public vlib functions have been updated.
- CI has been set up (Travis + Azure). On every commit and PR it is made sure that V
  can compile itself, all tests pass, and all examples compile.
- More tests have been uploaded.
- Cleaner bytes to string conversion: `tos2(bytes)` => `string(bytes)`.
- The home page has 3 more examples next to 'hello world' that show the features of the language.
- Lots of bugs and issues fixed.
