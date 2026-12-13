{-# LANGUAGE OverloadedStrings #-}

module Day1 where

import qualified Data.Multiset as MS
import Data.Text(Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Integer.Conversion(textToInteger)

descending_list lines =
  let
    (nums, counts) = unzip $ take 3 $ MS.toShrinkingGroupList $ MS.fromList lines
  in nums

part1 :: [Text] -> Integer
part1 lines =
  let
    (nums, counts) = unzip $ take 3 $ MS.toShrinkingGroupList $ MS.fromList lines
  in product $ map textToInteger $ nums

part2 :: [Text] -> Integer
part2 lines =
  let
    (nums, counts) = unzip $ take 3 $ MS.toGrowingGroupList $ MS.fromList lines
  in product $ map textToInteger $ nums


main :: IO ()
main = do
    contents <- TIO.readFile "./data/day1.txt"
    let lines = T.lines contents

    print $ "Part 1: " <> show ((part1 lines) :: Integer)
    print $ "Part 2: " <> show ((part2 lines) :: Integer)