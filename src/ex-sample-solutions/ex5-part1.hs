import Data.Char (toUpper)

-- ************* EXERCISE 5-2 *************

keepEvens :: [Int] -> [Int]
keepEvens = filter even

-- ************* EXERCISE 5-3 *************

sumSquares :: [Int] -> Int
-- foldl gets the list of squares and then folds it with the (+) function (summing them up)
sumSquares = foldl (+) 0 . map (^ 2)