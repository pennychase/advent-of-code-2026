{-# LANGUAGE OverloadedStrings #-}

module Day2 where

import Data.Text(Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

waypoints = cycle "roygbv"

-- Part I

findPath program waypoints = 
  go program waypoints 0
  where
    go prog wpts acc =
      if null prog 
      then acc
      else
        let
          (points, rest) = break (== (head prog)) wpts
          rest' = "_" ++ (tail rest)
        in go (tail prog) rest' (acc + length points)

main :: IO ()
main = do

  contents <- TIO.readFile "./data/day2.txt"
  let program = T.unpack $ T.strip contents

  print $ "Part 1: " <> (show $ findPath program waypoints)