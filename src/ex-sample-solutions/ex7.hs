{-# LANGUAGE GADTs #-}

import Text.Read (readMaybe)
import Data.List (all)
import Data.Maybe (isJust)

data Vector where

  -- VALUE CONSTRUCTOR (sometimes called data constructor)
  -- name of VALUE CONSTRUCTOR: Vector
  -- arguments of VALUE CONSTRUCTOR: two Doubles representing x- and y-coordinates
  -- result of VALUE CONSTRUCTOR: Vector
  Vector :: Double -> Double -> Vector
  
  -- deriving clause: automatically create instance of Show type class
  -- type class Show: types whose values can be represented as strings
  -- default implementation of Show: convert value to string for printing
  deriving (Show)


-- ************* EXERCISE 7-1 *************

-- read numbers from a string and build vectors
readCoordinates :: String -> Either String [Vector] 
readCoordinates string
-- check if all numbers are valid doubles by folding the list of Maybe values and checking if all values are Just
  -- if all numbers are valid doubles, build vectors
  -- using list comprehension to extract the numbers from the Maybe values
  | all isJust values = buildVectors [x | Just x <- values]
  | otherwise = Left "One or more coordinates are invalid"
  where
    values = map readNumber (words string)


-- read a number from a string
readNumber :: String -> Maybe Double
readNumber "" = Nothing
readNumber string = value
  where
    value = case readMaybe string :: Maybe Double of
      Just number -> Just number
      Nothing -> Nothing


-- build vectors from a list of doubles
-- first element (and from there on every second element) is the x coordinate
-- second element (and from there on every second element) is the y coordinate
-- therefore the list of doubles must be even
buildVectors :: [Double] -> Either String [Vector]
buildVectors xs
  | even (length xs) = Right (pairing xs)
  | otherwise = Left "Number of coordinates is odd"
  where
    pairing :: [Double] -> [Vector]
    pairing [] = []
    pairing (x : y : zs) = Vector x y : pairing zs

