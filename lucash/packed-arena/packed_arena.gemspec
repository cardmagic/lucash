# frozen_string_literal: true

Gem::Specification.new do |spec|
  spec.name = "packed_arena"
  spec.version = "0.1.0"
  spec.authors = ["Lucas Carlson"]
  spec.summary = "Bounded native structural expression arenas"
  spec.description = "Compact native expression storage and bounded structural rewrites, shared with Lucash."
  spec.license = "MIT"
  spec.homepage = "https://github.com/lucash-org/lucash"
  spec.required_ruby_version = ">= 3.2"
  spec.required_rubygems_version = ">= 4.1"
  spec.files = Dir["Cargo.toml", "LICENSE", "README.md", "src/**/*.rs", "lib/**/*.rb",
                   "ext/packed_arena_native/{Cargo.toml,Cargo.lock,rust-toolchain.toml}",
                   "ext/packed_arena_native/src/**/*.rs"].sort
  spec.require_paths = ["lib"]
  spec.extensions = ["ext/packed_arena_native/Cargo.toml"]
end
