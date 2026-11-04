import Data.Char (toUpper)

-- ************* EXERCISE 5-4 *************

filterMinLength :: Int -> [String] -> [String]
-- ((>= n) . length): datapipline that takes a string (= list of characters) and returns a boolean,
-- true if the length of the string is greater than or equal to n, false otherwise
-- (>= n): comparison function that takes an integer and returns true if the integer is greater than or equal to n, false otherwise
filterMinLength n = filter ((>= n) . length)


-- ************* EXERCISE 5-5 *************

cleanAndUppercase :: [String] -> [String]
-- (map (filter (/= ' '))): mapping function that takes a list of strings and returns a list of strings with the spaces removed
-- (filter (/= ' ')): filtering function that takes a single string and returns that string with the spaces removed
-- (/= ' '): comparison function that takes a character and returns true if the character is not a space, false otherwise
-- (map (map toUpper)): mapping function that takes a list of strings and returns a list of strings with the uppercase version of the strings
-- (map toUpper): mapping function that takes a single string and returns a string with the uppercase version of that string
cleanAndUppercase = map (map toUpper) . map (filter (/= ' ')) 


-- ************* EXERCISE 5-6 *************

productOfPositives :: [Int] -> Int
-- (filter (> 0)): filtering function that takes a list of integers and returns a list of integers that are greater than 0
-- (> 0): comparison function that takes an integer and returns true if the integer is greater than 0, false otherwise
-- (foldl (*) 1): folding function that takes a list of integers and returns the product of the integers
-- (*): multiplication function that takes two integers and returns the product of the integers
-- 1: initial value for the product
productOfPositives = foldl (*) 1 . filter (> 0)


-- ************* EXERCISE 5-7 *************

countChar :: Char -> String -> Int
-- (filter (== c)): filtering function that takes a list of characters and returns a list of characters that are equal to c
-- (== c): comparison function that takes a character and returns true if the character is equal to c, false otherwise
-- (length): length function that takes a list and returns the length of the list
countChar c = length . filter (== c)

-- ************* EXERCISE 5-8 *************

processPoints :: [(Int, Int)] -> [Int]
-- (filter (\(x, y) -> x + y > 10)): filtering function
-- (\(x, y) -> x + y > 10): anonymous lambda function
-- (map (\(x, y) -> x  - y)): mapping function
-- (\(x, y) -> x  - y): anonymous lambda function
processPoints = map (\(x, y) -> x  - y) . filter (\(x, y) -> x + y > 10)

-- ************* EXERCISE 5-9 *************

average :: [Double] -> Double
average [] = error "Leere Liste hat keinen Mittelwert"
average xs = accSum / accCount
    where
        -- foldl: uses a pair holding two accumulators (accSum and accCount) to accumulate the sum and count of the list
        (accSum, accCount) = foldl (\(accSum, accCount) x -> (accSum + x, accCount + 1)) (0, 0) xs

-- ************* EXERCISE 5-10 *************

-- first argument is a list of tuples, where the first element is the value and the second element is the weight
weightedAverage :: [(Double, Double)] -> Double
weightedAverage [] = error "Leere Liste hat keinen Mittelwert"
weightedAverage xs = accSum / accWeights
    where
        -- foldl: uses a pair holding two accumulators (accSum and accWeights) to accumulate the weighted sum and weights
        (accSum, accWeights) = foldl (\(accSum, accWeights) (x, y) -> (accSum + x * y, accWeights + y)) (0, 0) xs