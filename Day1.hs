#!/usr/bin/env -S stack runghc

module Main (main) where

import Data.Function ((&))
import Data.List (scanl')

data Rotation = L Int | R Int

instance Read Rotation where
  readsPrec _ ('L':s) = [(L $ read s, "")]
  readsPrec _ ('R':s) = [(R $ read s, "")]
  readsPrec _ s = error $ "Read Rotation: parsing error: " <> s

type Position = Int

positions :: [Rotation] -> [Position]
positions = scanl' step 50
  where
    step pos (L i) = (pos - i) `mod` 100
    step pos (R i) = (pos + i) `mod` 100

main :: IO ()
main = do
  inp <- readFile "input_1.txt"
  inp
    & lines
    & map read
    & positions
    & filter (== 0)
    & length
    & print
