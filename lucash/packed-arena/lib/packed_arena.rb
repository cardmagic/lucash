# frozen_string_literal: true

require "packed_arena_native/packed_arena_native"

module PackedArena
  VERSION = "0.1.0"
  private_constant :NativeArena

  TermRow = Data.define(:tag, :fields, :shape, :edges, :binders, :free_depth, :flags) do
    def left = fields.fetch(0)
    def right = fields.fetch(1)

    def kind
      case [tag, shape, edges, binders]
      when [0, :variable, 0, 0] then :variable
      when [1, :opaque, 0, 0] then :opaque
      when [2, :composite, 3, 2] then :lambda
      when [3, :composite, 3, 0] then :application
      else :custom
      end
    end
  end

  RewriteResult = Data.define(:term, :remaining_fuel)

  # Owns native storage. Integer IDs are local to this arena.
  class Terms
    # The largest fuel budget that one rewrite accepts. A rewrite holds the GVL.
    MAX_FUEL = 100_000_000
    # The recursion ceiling of the native core.
    MAX_DEPTH = 100

    SHAPES = { variable: 0, opaque: 1, composite: 2 }.freeze
    private_constant :SHAPES

    def initialize(max_terms:)
      @native = NativeArena.new(integer(max_terms))
    end

    def count = native.count
    alias size count

    def empty? = count.zero?

    def variable(index)
      mutable_native.variable(integer(index))
    end

    def opaque(value, flags: 0)
      mutable_native.opaque(integer(value), integer(flags))
    end

    def lambda(domain, body)
      mutable_native.lambda(integer(domain), integer(body))
    end

    def application(callee, argument)
      mutable_native.application(integer(callee), integer(argument))
    end

    def append(tag:, fields:, shape:, edges: 0, binders: 0, flags: 0)
      code = SHAPES.fetch(shape) { raise ArgumentError, "unknown shape: #{shape.inspect}" }
      raise TypeError, "fields must be an Array of three Integers" unless fields.is_a?(Array) && fields.length == 3
      mutable_native.append([integer(tag), *fields.map { |field| integer(field) }],
                            [code, integer(edges), integer(binders), integer(flags)])
    end

    def read(term)
      tag, first, second, third, code, edges, binders, depth, flags = native.row(integer(term))
      TermRow.new(tag:, fields: [first, second, third].freeze, shape: SHAPES.key(code),
                  edges:, binders:, free_depth: depth, flags:)
    end
    alias [] read

    def lift(term, amount:, fuel:, max_depth: MAX_DEPTH, cutoff: 0)
      result, remaining = mutable_native.lift([integer(term), integer(cutoff), integer(amount), depth(max_depth)],
                                              budget(fuel))
      RewriteResult.new(term: result, remaining_fuel: remaining)
    end

    def substitute(term, replacement:, fuel:, max_depth: MAX_DEPTH)
      result, remaining = mutable_native.substitute([integer(term), integer(replacement), depth(max_depth)],
                                                    budget(fuel))
      RewriteResult.new(term: result, remaining_fuel: remaining)
    end

    def closed? = @native.closed?

    def close
      @native.close
      nil
    end

    def self.open(max_terms:)
      raise ArgumentError, "a block is required" unless block_given?

      arena = new(max_terms:)
      begin
        yield arena
      ensure
        arena.close
      end
    end

    # Avoid accidentally sharing the mutable native arena through Ruby dup/clone.
    def initialize_copy(_other)
      raise TypeError, "arenas cannot be copied"
    end

    private

    def integer(value)
      raise TypeError, "expected an Integer" unless value.is_a?(Integer)

      value
    end

    def depth(value) = bounded(value, MAX_DEPTH, "max_depth")

    def budget(value) = bounded(value, MAX_FUEL, "fuel")

    def bounded(value, maximum, name)
      raise RangeError, "#{name} must be between 0 and #{maximum}" unless integer(value).between?(0, maximum)

      value
    end

    def native
      raise IOError, "arena is closed" if closed?

      @native
    end

    def mutable_native
      raise FrozenError, "arena is frozen" if frozen?

      native
    end
  end
end
