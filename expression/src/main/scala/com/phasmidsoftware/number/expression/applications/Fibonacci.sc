// Fibonacci

import com.phasmidsoftware.number.expression.applications.Fibonacci.{fib, fibExpression}

fib(1)
fib(10)
fib(100)

// Binet's formula, as an Expression over the golden ratio.
// NOTE n = 1 is wrong until https://github.com/rchillyard/Number/issues/655 is fixed.
fibExpression(10).approximation
