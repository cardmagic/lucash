# frozen_string_literal: true

require_relative "support"
require "packed_arena"

class ArenaTest < PackedArenaTest
  def setup
    @arena = PackedArena::Terms.new(max_terms: 100)
  end

  def test_native_immutable_rows_and_binders
    domain = @arena.opaque(99, flags: 4)
    argument = @arena.variable(0)
    root = @arena.lambda(domain, argument)
    assert_equal [0, 1, 2], [domain, argument, root]
    assert_equal :lambda, @arena[root].kind
    assert_equal 0, @arena[root].free_depth
    assert_equal 4, @arena[root].flags
    assert_equal 3, @arena.size
    assert_raises(FrozenError) { @arena[root].fields[0] = 42 }
  end

  def test_lift_substitute_and_fuel
    v = @arena.variable(0)
    x = @arena.opaque(42)
    app = @arena.application(v, x)
    shifted = @arena.lift(app, amount: 2, fuel: 20)
    assert_equal 2, @arena[@arena[shifted.term].left].left
    assert_operator shifted.remaining_fuel, :<, 20
    replacement = @arena.substitute(app, replacement: x, fuel: 20)
    assert_equal [x, x, 0], @arena[replacement.term].fields
    assert_raises(ArgumentError) { @arena.lift(app, amount: 2, fuel: 0) }
    assert_raises(ArgumentError) { @arena.lift(app, amount: 2, fuel: 20, max_depth: 1) }
  end

  def test_rejects_invalid_edges_and_limits
    assert_raises(ArgumentError) { @arena.application(0, 0) }
    assert_raises(ArgumentError) { @arena.read(1) }
    assert_raises(ArgumentError) { @arena.append(tag: 42, fields: [0, 0, 0], shape: :composite, edges: 1, binders: 2) }
    assert @arena.empty?
    one = PackedArena::Terms.new(max_terms: 1)
    one.variable(1)
    assert_raises(ArgumentError) { one.variable(2) }
    assert_equal 1, one.count
    assert_raises(ArgumentError) { PackedArena::Terms.new(max_terms: 0) }
    assert_raises(TypeError) { one.dup }
  end

  def test_exact_integer_boundary_and_lifetime
    assert_raises(TypeError) { @arena.variable(1.5) }
    assert_raises(TypeError) { @arena.opaque("1") }
    assert_raises(RangeError) { @arena.opaque(-1) }
    assert_raises(RangeError) { @arena.opaque(2**32) }
    assert_raises(TypeError) { @arena.append(tag: 1, fields: [1, 2], shape: :opaque) }
    assert @arena.empty?
    id = @arena.opaque(2**32 - 1)
    assert_equal 2**32 - 1, @arena[id].left
    assert_raises(TypeError) { @arena.read(0.5) }
    assert_raises(TypeError) { @arena.lift(id, amount: 1, fuel: 10.5) }
    @arena.close
    assert @arena.closed?
    assert_raises(IOError) { @arena.read(id) }
    assert_raises(IOError) { @arena.variable(0) }
    @arena.close
  end

  def test_block_scope_releases_arena_on_exceptions
    captured = nil
    assert_raises(RuntimeError) do
      PackedArena::Terms.open(max_terms: 2) do |a|
        captured = a
        raise "example"
      end
    end
    assert captured.closed?
  end

  def test_generic_composites_preserve_schema_and_metadata
    child = @arena.opaque(10, flags: 4)
    node = @arena.append(tag: 42, fields: [child, 0, 0], shape: :composite, edges: 1)
    row = @arena[node]
    assert_equal :custom, row.kind
    assert_equal 42, row.tag
    assert_equal 4, row.flags
    assert_equal 1, row.edges
    assert_equal :composite, row.shape
  end

  def test_arena_instances_are_independent
    a = PackedArena::Terms.new(max_terms: 2)
    b = PackedArena::Terms.new(max_terms: 2)
    assert_equal 0, a.opaque(42)
    assert_equal 0, b.opaque(7)
    assert_equal 42, a[0].left
    assert_equal 7, b[0].left
  end
end

ArenaTest.run!
