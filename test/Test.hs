module Main (main) where

import AOC.Day1 qualified as Day1
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@=?))

main :: IO ()
main = defaultMain day1

day1 :: TestTree
day1 =
  testGroup
    "Day 1"
    [ testCase "Part 1" $ do
        inpt <- Day1.parse inptStr
        186276 @=? Day1.part1 inpt,
      testCase "Part 2" $ do
        inpt <- Day1.parse inptStr
        193050 @=? Day1.part2 inpt
    ]
  where
    inptStr = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"
