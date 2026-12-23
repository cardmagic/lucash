# frozen_string_literal: true

# The source-gem smoke suite deliberately has no external test dependencies.
class PackedArenaTest
  class Failure < StandardError; end

  def self.run!
    tests = instance_methods(false).grep(/^test_/).sort
    raise Failure, "no tests found" if tests.empty?
    assertions = 0
    tests.each do |method|
      test = new
      begin
        test.setup if test.respond_to?(:setup)
        test.public_send(method)
        assertions += test.assertions
      rescue StandardError => error
        warn "#{name}##{method}: #{error.class}: #{error.message}"
        raise
      end
    end
    puts "#{name}: #{tests.length} tests, #{assertions} assertions passed"
  end

  def assertions
    @assertions || 0
  end

  def assert(value, message = "expected a truthy value")
    @assertions = assertions + 1
    raise Failure, message unless value
  end

  def assert_equal(expected, actual)
    assert(expected == actual, "expected #{expected.inspect}, got #{actual.inspect}")
  end

  def assert_operator(left, operator, right)
    assert(left.public_send(operator, right), "expected #{left.inspect} #{operator} #{right.inspect}")
  end

  def assert_raises(expected)
    begin
      yield
    rescue expected
      @assertions = assertions + 1
      return
    rescue StandardError => error
      raise Failure, "expected #{expected}, got #{error.class}: #{error.message}"
    end
    raise Failure, "expected #{expected}, nothing raised"
  end
end
