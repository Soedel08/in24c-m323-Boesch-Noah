import Numeric.Natural (Natural)

-- ************* EXERCISE 4-1 *************

-- calculate the nth Fibonacci number using tail recursion
-- the implementation is optimal because it uses tail recursion
-- acc1 and acc2 are the accumulators for the previous two Fibonacci numbers
fib :: Natural -> Natural
fib n = go n 0 1
  where
    go :: Natural -> Natural -> Natural -> Natural
    go 0 acc1 _ = acc1
    go n acc1 acc2 = go (n - 1) acc2 (acc1 + acc2)