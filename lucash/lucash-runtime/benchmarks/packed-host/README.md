# Experimental packed host arena

This local prototype is not a proof checker; it does not infer a type, decide
conversion, admit an axiom, or accept a proof. An immutable arena stores fixed
width unsigned records with dense IDs and validates designated backward edges.
Explicit row and memory bounds, fallible geometric reservation, exact `u32`
fields and checked output variable names avoid dynamic evaluation. The current
shell owns each arena; copied shells/subshells do not inherit it. There is no
file/network/process import or additional runtime dependency.

The generic de Bruijn term wrapper defines only variable/opaque/composite
shapes, caller-owned numeric tags, child and binder masks, and bound-checked
lift/substitution with exact-key bounded memoization and fuel per visit. A memoized result records its required
relative recursion depth, including nested memo hits; tighter limits reject
results that would exceed the current traversal budget. The
row width is seven words (28 bytes); the descriptor is separate from the tag.
Errors must abort a verification attempt; partially computed rows after fuel
or allocation failures are not proof evidence. The host implementation is
explicit trusted code when used by a checker for structural semantics; an
untrusted plugin's result cannot substitute for it without independent
semantic validation. All proof rules remain in the checker.

## Reproducible bounded differential

From the repository root, run the checked-in three-source-row fixture. Its
expected bytes are computed directly: a free variable with index 1, an opaque
leaf with flags 4, and their application; lifting by one and substituting the
leaf produces four additional immutable rows. The reference expectations are
checked before the example prints its row and fuel counts.

```sh
cargo run --release -p lucash-runtime --example packed_terms -- lucash/lucash-runtime/benchmarks/packed-host/sample
```

The example uses the following fixed schema codes (unlike the host API, which
accepts independently declared tags and shapes):

| Tag | Shape | Child mask | Binder mask |
|---|---|---:|---:|
| 0 | Variable | 0 | 0 |
| 1–4 | Opaque | 0 | 0 |
| 5 | Composite | 3 | 0 |
| 6–7 | Composite | 3 | 2 |
| 8 | Composite | 7 | 2 |
| 9 | Composite | 1 | 0 |

Every other tag is rejected. Bit zero denotes the first field, bit one the
second and bit two the third. The row limits and hex format are described
below. Each payload and expected output is a contiguous sequence of exactly
eight ASCII hexadecimal digits per big-endian u32 word (no sign, prefix or
separators inside the payload). The byte capacity field is a decimal count
of decoded expected output bytes. Both files must be regular files of at most
8 MiB; a single input/expected hex payload is at most 524,288 characters
(65,536 words, 256 KiB decoded), and dump requests cannot exceed that output
limit or the actual arena length. The differential uses at most 131,072 total
immutable arena rows (source plus generated), and 10,000,000 structural
fuel units across a workload. These are enforced by the example, not the
larger optional host arena API.
The small fixture is reproducible without downloading a Lean export;
the larger measurements below are historical experiments on separately
prepared workload files.

## Preliminary differential

The input is the fixed Lanoda 19,841-row genuine Lean export prefix
(SHA-256 `0dfef12ee968951a27e4e416147101b0ef64d73308debea7c7da96a1718d751e`).
A separate reference checker derives 16,121 expression metadata rows, then
performs 750 lift and 750 replacement queries on actual source expression IDs.
The packed workload files `batches.txt` and `expected.txt` contain whitespace
separated operation/capacity/hex payload and expected hex bytes respectively;
operation 1 takes five big-endian u32 words per input expression (tag, three
fields, leaf flags), operation 2 takes four words per query (mode, index,
cutoff, amount/replacement), and operation 3 takes start/count and dumps six
words per generated expression (tag, three fields, free depth, flags).

```sh
cargo run --release -p lucash-runtime --example packed_terms -- /path/to/workload
```

The optimized native reference differential matched every byte, including
11,422 generated expression rows (27,543 final expressions), all results and
exact 33,469 charged structural operations in 0.007070 s on Apple M2 Ultra.
The permissionless persistent Wasm pilot used the same packed bytes and ran
in 0.43 s including shell handoff. Independent original Lucash reference ran
in 30.59 s including raw NDJSON parsing. These are not directly comparable
whole-verifier timings; the native experiment excludes converting or checking
original proof input and has no proof verdict.

## Integration limits and next step

The initial authoritative two-word metadata-only store matched every proof
trace line on the fixed genuine prefix. It reduced peak RSS by 15.15% but was
1.22% slower (373.746 vs 378.322 s), so it is not a sufficient acceleration.

The subsequent structural integration uses the native term arena to perform
actual lift and substitution during proof checking while shell arrays are
read-only materialized views for existing proof rule code. The caller uses
original source IDs; opaque leaves retain their actual payload in the shell
view and are unchanged by structural rewrites. Every generated native row
has the same ID and metadata as the corresponding shell row. Native intern
keys and caller-managed opaque keys share explicit cache admission/epochs;
the caller-managed universe-instantiation rewrite cache shares the same
bounded count and epoch with native structural rewrites. On each completed
native call the caller charges exact recursive operation fuel, conservatively
bounds recursion relative to the original stack, and reconciles IDs/epochs.
The experimental debug mode independently recomputes all generated metadata
in Lucash. A malformed row, fuel exhaustion, or reconciliation mismatch
stops the entire verification attempt.

At the fixed genuine 19,841-record prefix (Lanoda 1dfae34), control, native
structural pilot, and debug pilot used the same optimized executable
(SHA-256 `f08faacfb8acd08a9db13a91e3114334ec45de289a7b263ebac8c5eef27325ea`),
same 999,999 cap, input bytes and proof rules. **All proof trace lines were
byte-for-byte identical**: 522 completed declaration records, 109 theorems,
one exact `propext`, 101,486 expressions, 987 levels, 264,621 fuel remaining,
and next rejection at `Acc` metadata. Shell control elapsed 374.947 s (370.82
CPU seconds, 120,258,560 B max RSS), native 204.945 s (200.52 CPU seconds,
93,388,800 B RSS), and debug native 228.470 s (224.35 CPU seconds). Native
was 1.83× faster in wall time and used 22.3% less max RSS. Jobs ran
concurrently on the same Mac; CPU and unchanged trace supplement timing.
This checks dependency theorems, **not** the entire target proof.

The combined kernel/performance checker also accepted the complete larger
25,982-record prefix (source SHA-256
`b09865f8208551b8bd161bd1de507b25c358d12f9a8ca04823d0d9ce66332b0e`):
626 declaration records, 177 dependency theorems, two validated standard
axioms, 209,540 expressions, 1,169 levels and 1,442,235 fuel used. All three
runs had a 5M total / 999,999 per-declaration fuel cap and 900 s wall cap.
The original frozen-binary shell control, native candidate and final-source
native replay had exit 0 and exactly the same complete trace SHA-256
`a293fe5b3b0503404b19f30151cd53e309f78073f3575210ce92761cbcdc6a70`.
Absolute timings and peak RSS:

| Run | Elapsed | CPU | Max RSS |
|---|---:|---:|---:|
| Frozen executable, shell | 788.060 s | ~785.83 s | 155,992,064 B |
| Frozen executable, native | 323.285 s | ~321.29 s | 198,639,616 B |
| Final source, native | 330.812 s | 327.443 s user + 1.754 s system | 174,096,384 B |

The CPU total for the first two is the last 1-second process sample before
exit; the final replay was measured with `time`. These jobs started at
different times with concurrent work, so report absolute times rather than
a controlled comparative timing claim. Peak RSS in this larger native run
is higher than pure shell: the shell views remain, alongside native rows.
The pre-review final-source release executable SHA-256 is
`576aff6405ddc1a4d40b28c0f1453ad5a35e02ce7d8f44e9f50b8e8a65dfe4d7`.
The pre-review native replay processed roughly 79 source records per second on
this particular supported prefix, which is only 0.0274% of the 94.9 million
input records. This is not a completion ETA; later proof/representation
costs and unsupported constructions are unmeasured.

### Recursion-bound review replay

Review found that an exact structural cache key also needs to enforce the
recursion budget on a memo hit. The hardened implementation retains the
required relative traversal depth with each result, including nested hits.
With the original caller's conservative shared shell/native ceiling
(`124 - shell frame count`), the hardened binary rejected the definition
`Char.ofNatAux` at source record 11,428 after 106.345 s; the 315 completed
declaration records were byte-identical to the historical trace.

The native implementation does not allocate shell frames. A separate
experimental caller keeps the existing shell-side guard (fewer than 124
frames) and explicitly requests the existing host hard limit of 100
structural traversal steps in each native call. Neither host's maximum
recursion depth nor fuel/row limits were raised. Under these independently
bounded stacks the hardened executable (SHA-256
`497d8265497882698fd6a1814cf51738c7fadbbd9506cb19475abda77d7342ca`)
accepted all 25,982 input records with exactly the same complete trace hash,
626 declarations, 177 dependency theorems, two standard axioms, and
1,442,235 fuel as above. The run took 312.397 s elapsed (310.395 s user,
1.160 s system; max RSS 325,648,384 B). This is an absolute measurement,
not a controlled timing comparison; shell views are still duplicated.
The independent-stack experiment is not a release or a proof of the
entire mathematical target.

The hardened host's full `just check` passed (1,318 Cargo test results,
369 shell cases, 63 standard library tests, format/lint/guardrails).
Sixteen small fixture/budget cases also matched the original reference
across pure, native, and independently checked native modes, including
forged axioms, malformed projections, insufficient fuel and unsupported
nested recursors. The checked-in tiny workload runs as an example unit test.

Pre-review mixed differential also reproduced all 16,121 metadata rows,
1,500 structural results, 11,422 generated rows and 33,469 charged visits
in 0.007016 s directly in Rust. The sequential shell interface performed
all source appends, metadata and generated row reads and lift/substitute
calls in 2.04 s, with exactly the same output and fuel. The full local
`just check` passed (1,314 Cargo test results, 364 shell cases, 63 standard
library tests, format/lint/fork guardrails). This is not the release or
full upstream compatibility gate. The separate Lanoda opt-in prototype
retains its pure 0.6 default (201 tests and guards passed); native parity
was checked in pure, native and debug modes across 16 real fixture/budget
cases, including bad axioms, malformed projection and insufficient fuel.

The shell commands are experimental. `packed_terms_open`/`packed_terms_reset` selects the
explicit row limit and the fixed layout; `packed_terms_open_compact`/`packed_terms_reset_compact`
select the compact layout. `packed_terms_lift_deep`/`packed_terms_substitute_deep` default
and clamp to 512 levels, while the ordinary rewrites default and clamp to 100.
`packed_terms_append_app_batch` appends 1 to 256 canonical application records; its
targets must be untyped, unlike the typed outputs below. The language guide (section 12.3)
gives the exact arguments. `packed_terms_append` handles source identities, `packed_terms_generated` registers
caller-created immutable rows and exact cache admission, `packed_terms_lift`/`packed_terms_substitute`
return a result and budget through distinct variable names, `packed_terms_row` reads a
validated row, `packed_terms_count`/`packed_terms_counts` expose sizes and memo generations, `packed_terms_refresh`
leaves declaration headroom, and `packed_terms_external_rewrite` accounts for a caller's
completed opaque memo key. If an existing key is reported when the cache is
full, the new epoch starts empty; a caller that re-adds the key must report
it as new after observing that epoch. `packed_terms_close` or any failed
command removes the current shell state. A declaration file describes numeric arguments for the strong
checker; output variables must also be declared with compatible types and
are checked in staged assignments before any output is committed. No command evaluates output names as shell
expressions or imports file/network/process capabilities. All user-visible
syntax and limits would need a separate review before release.

For production integration, use one authoritative packed term arena and
remove full string-array views. A compact host symbol table can retain
unique opaque literals, constant universe lists, and names without copying
per node. Packed indexed reads or batched spine traversal should avoid a
shell command round-trip for every field. The optional generic `packed_*`
row/fold commands need not ship if the typed term interface suffices; the
separate persistent Wasm ABI is not required for this acceleration. Preserve
Lucash type inference, definitional equality, recursors, inductive and axiom
checking; none of those proof rules are moved to Rust. Add property tests of
lift/substitution and binder crossing, metadata debug/reference output,
cache epoch and resource limits, malformed imports and complete genuine
bounded export acceptance. A supporting Lucash change should be separately
reviewed and released before enabling Lanoda's experimental native path.

A host API alone does not solve multi-gigabyte scaling. The full compact
export contains 93,313,601 source expression records. Seven u32 words per
record would take about 2.61 GB before generated terms, names, levels, or
indices. The fixed layout's explicit hard 2 GiB host (64 MiB 32-bit)
packed-row allocation guard therefore rejects an arena of that size when it opens. The
compact layout has the same guard, but needs 16 bytes for a common row and 44 for
an escaped one. The source records alone would take about 1.49 GB if every row were
common, so generated or escaped rows can still reach the guard. A production design
needs a reviewed larger bounded host store or pages/slabs and compact schema;
Wasm guest windows of at most 128 MiB cannot alone hold this input. Measure
actual full-proof progress and memory with unchanged caps before considering
any release or acceleration claim.
