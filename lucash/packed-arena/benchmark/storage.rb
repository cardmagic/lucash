# frozen_string_literal: true

require "packed_arena"

# Build the same chain of application records in independent processes.
# Ruby is deliberately a raw array baseline, not a checked rewrite engine.
mode = ARGV.fetch(0)
count = Integer(ARGV.fetch(1, "500000"))
abort "use packed or ruby and a positive row count" unless %w[packed ruby].include?(mode) && count.positive?
GC.start
allocated = GC.stat(:total_allocated_objects)
started = Process.clock_gettime(Process::CLOCK_MONOTONIC)
if mode == "packed"
  arena = PackedArena::Terms.new(max_terms: count)
  arena.opaque(7)
  (1...count).each { |i| arena.application(i - 1, 0) }
  raise "row count mismatch" unless arena.count == count
  result = arena[count - 1].fields.first
else
  rows = [[1, 7, 0, 0, 1, 0, 0].freeze]
  (1...count).each { |i| rows << [3, i - 1, 0, 0, 5, 0, 0].freeze }
  raise "row count mismatch" unless rows.size == count
  result = rows.last.fetch(1)
end
raise "final record mismatch" unless result == (count == 1 ? 7 : count - 2)
puts "#{mode}: #{count} rows in %.3fs; %d Ruby allocations" % [
  Process.clock_gettime(Process::CLOCK_MONOTONIC) - started,
  GC.stat(:total_allocated_objects) - allocated
]
