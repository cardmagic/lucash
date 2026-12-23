# frozen_string_literal: true

require_relative "support"
require "objspace"
require "packed_arena"

class LimitsTest < PackedArenaTest
  ROW_BYTES = 7 * 4
  U32_MAX = 2**32 - 1

  def native(arena) = arena.instance_variable_get(:@native)

  def memsize(arena) = ObjectSpace.memsize_of(native(arena))

  def test_rejects_negative_and_oversized_row_limits
    assert_raises(RangeError) { PackedArena::Terms.new(max_terms: -1) }
    assert_raises(RangeError) { PackedArena::Terms.new(max_terms: 2**64) }
    assert_raises(ArgumentError) { PackedArena::Terms.new(max_terms: 100_000_001) }
    assert_raises(TypeError) { PackedArena::Terms.new(max_terms: 1.0) }
  end

  def test_fixed_rows_must_fit_the_memory_budget
    budget = [0].pack("J").bytesize == 8 ? 2**31 : 2**26
    largest = budget / ROW_BYTES
    PackedArena::Terms.new(max_terms: largest).close
    assert_raises(ArgumentError) { PackedArena::Terms.new(max_terms: largest + 1) }
  end

  def test_fuel_has_an_explicit_cap
    PackedArena::Terms.open(max_terms: 10) do |arena|
      variable = arena.variable(0)
      cap = PackedArena::Terms::MAX_FUEL
      assert_equal 100_000_000, cap
      assert_equal cap - 1, arena.lift(variable, amount: 1, fuel: cap).remaining_fuel
      [-1, cap + 1, 2**64].each do |fuel|
        assert_raises(RangeError) { arena.lift(variable, amount: 1, fuel:) }
        assert_raises(RangeError) { arena.substitute(variable, replacement: variable, fuel:) }
      end
    end
  end

  def test_rejects_recursion_depth_above_the_core_ceiling
    PackedArena::Terms.open(max_terms: 10) do |arena|
      variable = arena.variable(0)
      assert_equal 100, PackedArena::Terms::MAX_DEPTH
      arena.lift(variable, amount: 1, fuel: 10, max_depth: 100)
      before = arena.count
      [-1, 101, U32_MAX].each do |max_depth|
        assert_raises(RangeError) { arena.lift(variable, amount: 1, fuel: 10, max_depth:) }
        assert_raises(RangeError) do
          arena.substitute(variable, replacement: variable, fuel: 10, max_depth:)
        end
      end
      assert_equal before, arena.count
    end
  end

  def test_memsize_reports_row_capacity_and_releases_it_on_close
    arena = PackedArena::Terms.new(max_terms: 10_000)
    empty = memsize(arena)
    arena.opaque(1)
    assert_equal empty + 4096 * ROW_BYTES, memsize(arena)
    4096.times { arena.opaque(1) }
    assert_equal empty + 8192 * ROW_BYTES, memsize(arena)
    arena.close
    assert_equal empty, memsize(arena)
    arena.close
    assert_equal empty, memsize(arena)
  end

  def test_memsize_includes_estimated_rewrite_caches
    PackedArena::Terms.open(max_terms: 100) do |arena|
      variable = arena.variable(0)
      application = arena.application(variable, variable)
      rows_only = memsize(arena)
      arena.lift(application, amount: 1, fuel: 10)
      assert_operator memsize(arena), :>, rows_only
    end
  end

  def test_failed_operations_keep_the_accounting_current
    PackedArena::Terms.open(max_terms: 3) do |arena|
      variable = arena.variable(0)
      application = arena.application(variable, variable)
      before = memsize(arena)
      assert_raises(ArgumentError) { arena.lift(application, amount: 1, fuel: 10) }
      assert_equal 3, arena.count
      assert_operator memsize(arena), :>, before
      after_failure = memsize(arena)
      assert_raises(ArgumentError) { arena.opaque(1) }
      assert_equal after_failure, memsize(arena)
    end
  end

  def test_growth_and_close_adjust_ruby_memory_pressure
    GC.start
    GC.disable
    arena = PackedArena::Terms.new(max_terms: 200_000)
    before = GC.stat(:malloc_increase_bytes)
    150_000.times { arena.opaque(1) }
    grown = GC.stat(:malloc_increase_bytes)
    assert_operator grown - before, :>=, 150_000 * ROW_BYTES
    arena.close
    assert_operator grown - GC.stat(:malloc_increase_bytes), :>=, 150_000 * ROW_BYTES / 2
  ensure
    GC.enable
  end

  def test_collects_unclosed_arenas
    klass = PackedArena.const_get(:NativeArena)
    GC.start
    baseline = ObjectSpace.each_object(klass).count
    200.times { PackedArena::Terms.new(max_terms: 10).opaque(1) }
    3.times { GC.start }
    assert_operator ObjectSpace.each_object(klass).count, :<, baseline + 100
  end

  def test_survives_stress_collection_during_growth_and_close
    GC.stress = true
    20.times do
      arena = PackedArena::Terms.new(max_terms: 10)
      variable = arena.variable(0)
      arena.lift(arena.application(variable, variable), amount: 1, fuel: 10)
      assert_raises(ArgumentError) { arena.read(99) }
      arena.close if variable.zero?
    end
  ensure
    GC.stress = false
  end
end

LimitsTest.run!
