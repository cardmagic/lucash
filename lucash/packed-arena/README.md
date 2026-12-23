# PackedArena

A dependency-free Rust core for bounded, packed structural expression arenas. Lucash's `std:terms` and the optional Ruby gem use the same implementation. The arena stores immutable rows of seven unsigned 32-bit words instead of one object per expression. This is a structural library, not a type checker, proof checker or general-purpose garbage collector.

## Ruby

The source gem requires CRuby 3.2 or newer, RubyGems 4.1 or newer (for its native Cargo builder), Rust 1.95 or newer, a C toolchain and libclang. CI is configured for Ruby 3.4/4.0 on Linux and macOS; do not infer support for other Ruby engines or platforms. No published gem or prebuilt binary is required for development:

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

`PackedArena::Terms.new(max_terms:)` also works without a block; call `close` when finished, or let Ruby collect the arena. IDs are integers scoped to their original arena. Do not pass IDs between arenas. Rows and returned field arrays are immutable. Inputs must be exact Integers; invalid IDs, malformed schemas, limits and overflow raise an exception. Rewrites may append valid intermediate rows before failing (not transactional). The native row budget is 2 GiB on 64-bit targets or 64 MiB on 32-bit, excluding memo/cache capacity, with no allocation of the maximum up front. Calls use Ruby's GVL.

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
ruby test/arena_test.rb
```

## Storage benchmark

From this crate, after installing the gem, run `ruby benchmark/storage.rb packed 1000000` and `ruby benchmark/storage.rb ruby 1000000` in separate processes. On macOS, `/usr/bin/time -l` adds peak RSS; on Linux use `/usr/bin/time -v`. The Ruby baseline deliberately builds raw frozen seven-word arrays and does not validate inputs or perform rewrites.

On a Mac Studio (Apple Silicon, CRuby 4.0.10), three alternating runs storing one million records produced median times of 0.121 s packed versus 0.122 s raw Ruby, and median peak RSS of 47.7 MiB versus 111.8 MiB. PackedArena allocated 51 Ruby objects during the measured operation versus 1,000,012 for raw Ruby. This is a storage microbenchmark with synthetic data, not a claim about end-to-end application or rewrite speed.
