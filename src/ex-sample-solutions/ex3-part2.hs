import Numeric.Natural (Natural)

-- ************* EXERCISE 3-4 *************

-- create a list of Fibonacci numbers up to the nth number
-- not optimal because it uses (++), last and init are not efficient for large lists, therefore they should be avoided
fibseq' :: Natural -> [Natural]
fibseq' 0 = [0]
fibseq' 1 = [0, 1]
-- (++) is the list concatenation operator
-- (++) is not efficient for large lists, therefore it should be avoided
fibseq' n = previousSeq ++ [newFib]
  where
    previousSeq = fibseq' (n - 1)
    -- last and init are not efficient for large lists, therefore they should be avoided
    newFib = last previousSeq + last (init previousSeq)

-- create a list of Fibonacci numbers up to the nth number
-- optimal because it uses (:), prepend to the list is efficient for large lists, therefore it should be used
-- go is a helper function (subroutine) that creates the list of Fibonacci numbers but in reverse order,
-- therefore we need to reverse the list at the end to get the correct order
fibseq :: Natural -> [Natural]
fibseq n = reverse (go n)
  where
    go :: Natural -> [Natural]
    go 0 = [0]
    go 1 = [1, 0]
    go n = newFib : previousFib : previousPreviousFib : otherFibs
      where
        -- pattern matching can be used to get the first two elements of the list and the rest of the list
        (previousFib : previousPreviousFib : otherFibs) = go (n - 1)
        newFib = previousFib + previousPreviousFib



-- ************* EXERCISE 3-5 *************

fib :: Natural -> Natural
fib n = last (fibseq n)


-- ************* EXERCISE 3-6 *************

fiblist :: Natural -> [(Natural, Natural)]
fiblist n = zip [0 .. n] (fibseq n)

-- ************* EXERCISE 3-7 *************

-- calculate the binomial coefficient, by the help of the Pascal's triangle
-- the implementation ist not optimal because or redundant recursive calls
c :: Natural -> Natural -> Natural
c n k
  | n < k = error "k must be equal / less than n"
  | n == k || k == 0 = 1
  | otherwise = c (n - 1) (k - 1) + c (n - 1) k



-- ************* EXERCISE 3-8 *************

interpolate :: Fractional a => [a] -> [a]
interpolate [] = []
interpolate [x] = [x]
interpolate (m : n : xs) = m : intermediate : interpolate (n : xs)
  where
    intermediate = (m + n) / 2