# PackedArena

A dependency-free Rust core for bounded, packed structural expression arenas. Lucash's `std:terms` and the optional Ruby gem use the same implementation. The fixed arena stores immutable rows of seven unsigned 32-bit words instead of one object per expression. The optional segmented compact layout uses four words for common rows and a lossless seven-word escape for wider rows. Both return exact original logical fields and stable IDs; the default stays fixed. The Ruby gem always uses the fixed layout: the compact layout and the deep rewrites are available only from Rust and the Lucash commands. This is a structural library, not a type checker, proof checker or general-purpose garbage collector.

## Ruby

The source gem requires CRuby 3.4 or newer, RubyGems 4.1 or newer, Rust 1.95 or newer, a C toolchain and libclang. CI is configured for Ruby 3.4 and 4.0 on Linux and macOS, with RubyGems 4.1.0. Older RubyGems versions are not verified. Ruby 3.2 is not supported: its C headers failed with the current native extension toolchain on CI. Do not infer support for other Ruby engines or platforms. No published gem or prebuilt binary is required for development:

```sh
cd lucash/packed-arena
gem build packed_arena.gemspec
gem install --local packed_arena-0.1.0.gem
```

```ruby
require "packed_arena"

PackedArena::Terms.open(max_terms: 100_000) do |arena|
  domain = arena.opaque(7)
  bound = arena.variable(0)
  body = arena.application(bound, domain)
  term = arena.lambda(domain, body)

  p arena[term].kind        # => :lambda
  p arena[term].free_depth  # => 0
  p arena.count             # => 4

  free = arena.variable(1)
  shifted = arena.lift(free, amount: 2, fuel: 100)
  p arena[shifted.term].left  # => 3
  p shifted.remaining_fuel   # => 99
end
```

`PackedArena::Terms.new(max_terms:)` also works without a block; call `close` when finished, or let Ruby collect the arena. IDs are integers scoped to their original arena. Do not pass IDs between arenas. Rows and returned field arrays are immutable. Inputs must be exact Integers; invalid IDs, malformed schemas, limits and overflow raise an exception. Rewrites may append valid intermediate rows before failing (not transactional). The native row budget is 2 GiB on 64-bit targets or 64 MiB on 32-bit, excluding memo/cache capacity, with no allocation of the maximum up front. At 28 bytes per fixed row, the largest `max_terms` is 76,695,844 on 64-bit targets or 2,396,745 on 32-bit; a larger value raises `ArgumentError`. Calls use Ruby's GVL.

### Rewrite limits

- `fuel` accepts 0 to `PackedArena::Terms::MAX_FUEL` (100,000,000). A rewrite holds the GVL until it stops.
- `max_depth` accepts 0 to `PackedArena::Terms::MAX_DEPTH` (100).

A value outside these ranges raises `RangeError`. The Rust core and `std:terms` keep their own limits: they clamp a larger depth limit instead of raising an error. The ceiling is 100 for `lift_bounded` and `substitute_bounded`, and 512 for `lift_deep_bounded` and `substitute_deep_bounded`.

### Storage layouts in Rust

`PackedTerms::new` selects the fixed layout, and `PackedTerms::new_compact` selects the compact one. Both use the same row budget.

- The fixed layout rejects a maximum that cannot fit in the budget when you create the arena.
- The compact layout accepts up to 100,000,000 rows on 64-bit targets. A row takes 16 bytes, or 44 bytes if it needs an escape. The budget covers the storage that is allocated, so an append can fail before the maximum row count.

### Native memory

The extension tells Ruby about the native memory of each arena. `ObjectSpace.memsize_of` for the internal native object shows the same count. Ruby's GC uses the count as memory pressure.

- The row count is the exact reserved capacity.
- The cache count is an estimate from the capacity of the two memo tables.
- Neither count includes allocator overhead or short-lived copies during growth.
- `close` releases the memory and the count immediately.
- For an arena that you do not close, Ruby releases the memory some time after a GC run.

Use the block form of `open` to release a large arena at a known time.

### Rust toolchain

The gem contains a `rust-toolchain.toml` file that selects Rust 1.95.0. If you use `rustup`, `gem install` builds with 1.95.0 and `rustup` can download it first. `RUSTUP_TOOLCHAIN` replaces this selection.

The core denies compiler warnings. A newer compiler can add a warning and stop the build. This can occur with `RUSTUP_TOOLCHAIN` or with a Cargo that `rustup` does not manage. In that case, permit the warnings:

```sh
RUSTFLAGS="--cap-lints=warn" gem install --local packed_arena-0.1.0.gem
```

On macOS, `gem install` fails if the path of the gem directory contains a symbolic link. For example, use `/private/tmp` and not `/tmp`.

Advanced callers can append their own tags and fields, with a variable, opaque or composite shape:

```ruby
PackedArena::Terms.open(max_terms: 100) do |arena|
  child = arena.opaque(10, flags: 4)
  node = arena.append(tag: 42, fields: [child, 0, 0], shape: :composite, edges: 1)
  p arena[node].flags # => 4
end
```

`edges` identifies fields containing prior row IDs; `binders` is a subset marking fields beneath an additional binder. Caller-defined tags remain uninterpreted. `lift` and `substitute` use explicit fuel and a bounded recursion depth. The core preserves source row identities and memoizes completed structural rewrites within fixed cache budgets.

## Test

```sh
# From repository root:
cargo test -p packed-arena
cargo test -p lucash-runtime --lib
cd lucash/packed-arena
# After building and installing the source gem into your test gem environment:
for test_file in test/*_test.rb; do ruby "$test_file"; done
```

## Storage benchmark

From this crate, after installing the gem, run `ruby benchmark/storage.rb packed 1000000` and `ruby benchmark/storage.rb ruby 1000000` in separate processes. On macOS, `/usr/bin/time -l` adds peak RSS; on Linux use `/usr/bin/time -v`. The Ruby baseline deliberately builds raw frozen seven-word arrays and does not validate inputs or perform rewrites.

On a Mac Studio (Apple Silicon, CRuby 4.0.10), three alternating runs storing one million records produced median times of 0.121 s packed versus 0.122 s raw Ruby, and median peak RSS of 47.7 MiB versus 111.8 MiB. PackedArena allocated 51 Ruby objects during the measured operation versus 1,000,012 for raw Ruby. This is a storage microbenchmark with synthetic data, not a claim about end-to-end application or rewrite speed.
