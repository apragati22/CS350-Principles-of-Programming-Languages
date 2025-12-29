Array.instance_eval do
  define_method(:foldr) do |method_name, identity|
    result = identity
    (self.length - 1).downto(0) do |i|
      result = self[i].send(method_name, result)
    end
    result
  end
end

# Test cases
puts "="*60
puts "Testing foldr implementation"
puts "="*60

# Test 1: Using a method name (addition)
puts "\nTest 1: Sum using '+' method"
arr1 = [1, 2, 3, 4, 5]
sum = arr1.foldr('+', 0)
puts "Array: #{arr1.inspect}"
puts "foldr('+', 0) = #{sum}"
puts "Expected: 15"

# Test 2: Using a method name (multiplication)
puts "\nTest 2: Product using '*' method"
arr2 = [1, 2, 3, 4, 5]
product = arr2.foldr('*', 1)
puts "Array: #{arr2.inspect}"
puts "foldr('*', 1) = #{product}"
puts "Expected: 120"

# Test 3: Using a method name (subtraction - demonstrates right-to-left)
puts "\nTest 3: Subtraction using '-' method (right-to-left)"
arr3 = [1, 2, 3, 4]
result = arr3.foldr('-', 0)
puts "Array: #{arr3.inspect}"
puts "foldr('-', 0) = #{result}"
puts "Expected: -2  (1 - (2 - (3 - (4 - 0))))"

# Test 4: List construction using '+' on arrays
puts "\nTest 4: List construction using '+' on arrays"
arr4 = [[1], [2], [3], [4]]
result = arr4.foldr('+', [])
puts "Array: #{arr4.inspect}"
puts "foldr('+', []) = #{result.inspect}"
puts "Expected: [1, 2, 3, 4]"

# Test 5: String concatenation using '+' method
puts "\nTest 5: String concatenation using '+' method"
arr5 = ["Hello", " ", "World", "!"]
result = arr5.foldr('+', "")
puts "Array: #{arr5.inspect}"
puts "foldr('+', '') = #{result}"
puts "Expected: Hello World!"

# Test 6: Power operation using '**' method
puts "\nTest 6: Power operation using '**' method"
arr6 = [2, 3, 2]
result = arr6.foldr('**', 1)
puts "Array: #{arr6.inspect}"
puts "foldr('**', 1) = #{result}"
puts "Expected: 512  (2 ** (3 ** (2 ** 1)))"

# Test 7: Empty array
puts "\nTest 7: Empty array"
arr7 = []
result = arr7.foldr('+', 100)
puts "Array: #{arr7.inspect}"
puts "foldr('+', 100) = #{result}"
puts "Expected: 100 (identity value)"

# Test 8: Single element
puts "\nTest 8: Single element array"
arr8 = [42]
result = arr8.foldr('+', 0)
puts "Array: #{arr8.inspect}"
puts "foldr('+', 0) = #{result}"
puts "Expected: 42"

puts "\n" + "="*60
puts "Explanation:"
puts "="*60
puts <<~EXPLANATION
  The foldr method added to Array:

  - Is defined by using Array.instance_eval and define_method(:foldr).
  - Takes two arguments: the name of a binary method (as a string) and an
    identity value for that operation.
  - Processes the array from right to left, applying the binary operation
    by calling `send` on each element with the current accumulator.

  Behavior contract:
  - Inputs: method name (string), identity value (any type compatible with
    the method), and the receiver array.
  - Output: the final accumulated value after folding from the right.
  - Errors: If an element does not support the given method, Ruby will raise
    a NoMethodError via `send`.

  Example: arr = [1,2,3,4], arr.foldr('-', 0) computes
    1 - (2 - (3 - (4 - 0)))

EXPLANATION

puts "="*60
