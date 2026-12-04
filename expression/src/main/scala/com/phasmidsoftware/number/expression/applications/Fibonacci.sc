// Fibonacci

import com.phasmidsoftware.number.expression.applications.Fibonacci.{fib, fibExpression}

fib(1)
fib(10)
fib(100)

// Binet's formula, as an Expression over the golden ratio.
fibExpression(1).approximation
fibExpression(10).approximation
