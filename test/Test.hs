module Main (main) where

import AOC.Day1 qualified as Day1
import AOC.Day2 qualified as Day2
import AOC.Day3 qualified as Day3
import AOC.Day4 qualified as Day4
import AOC.Day5 qualified as Day5
import AOC.Day6 qualified as Day6
import AOC.Day7 qualified as Day7
import AOC.Day8 qualified as Day8
import Data.Foldable (forM_)
import Data.Map qualified as M
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@=?))

main :: IO ()
main =
  defaultMain $
    testGroup
      "AOC"
      [ day1,
        day2,
        day3,
        day4,
        day5,
        day6,
        day7,
        day8
      ]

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

day2 :: TestTree
day2 =
  testGroup
    "Day 2"
    [ testCase "Part 1"
        $ forM_
          [("obbvb", 16), ("roygbv", 11), ("vbgyor", 30), ("vvvvvv", 35)]
        $ \(inStr, expected) -> do
          inpt <- Day2.parse inStr
          expected @=? Day2.part1 inpt,
      testCase "Part 2"
        $ forM_
          [("rrbbyy", 32), ("vrvbvg", 33), ("groovyyoyo", 55), ("roygbvroygbvroygbv", 103)]
        $ \(inStr, expected) -> do
          inpt <- Day2.parse inStr
          expected @=? Day2.part2 inpt
    ]

day3 :: TestTree
day3 =
  testGroup
    "Day 3"
    [ testCase "Part 1"
        $ forM_
          [ ("#...#\n.....\n.....\n.....\n#...#", 1),
            (".#..#\n.....\n.....\n.#..#\n.....", 1),
            (".....\n.....\n.##..\n.##..\n.....", 1),
            ("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 1),
            ("#..#\n.##.\n.##.\n#..#", 2),
            ("#...#\n.....\n..#.#\n.....\n#.#.#", 2),
            ("#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#", 2),
            (".##..\n.##.#\n.....\n#.##.\n..##.", 2),
            ("#.#.#\n.....\n#.#.#\n.....\n#.#.#", 5),
            ("#####\n#####\n#####\n#####\n#####", 30)
          ]
        $ \(inStr, expected) -> do
          inpt <- Day3.parse inStr
          expected @=? Day3.part1 inpt,
      testCase "Part 2"
        $ forM_
          [ ("#...#\n.....\n.....\n.....\n#...#", 1),
            (".#...\n....#\n.....\n#....\n...#.", 1),
            ("..#..\n.....\n#...#\n.....\n..#..", 1),
            ("....#..\n.......\n#......\n.......\n......#\n.......\n..#....", 1),
            ("#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#", 6),
            ("..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..", 6),
            ("#.###\n.##.#\n##.##\n.#.#.\n.##.#", 5),
            ("#######\n#######\n#######\n#######\n#######\n#######\n#######", 196)
          ]
        $ \(inStr, expected) -> do
          inpt <- Day3.parse inStr
          expected @=? Day3.part2 inpt
    ]

day4 :: TestTree
day4 =
  testGroup
    "Day 4"
    [ testCase "Part 1"
        $ forM_
          [ ("rgbrgbrgbr", 3),
            ("?rv", 2),
            ("o??v???y", 5),
            ("??bg?v??", 4),
            ("??b?????", 1),
            ("???", 1),
            ("rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???", 16)
          ]
        $ \(inStr, expected) -> do
          inpt <- Day4.parse inStr
          expected @=? Day4.part1 inpt,
      testCase "Part 2"
        $ forM_
          [ ("rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r", 16)
          ]
        $ \(inStr, expected) -> do
          inpt <- Day4.parse inStr
          expected @=? Day4.part2 inpt
    ]

day5 :: TestTree
day5 =
  testGroup
    "Day 5"
    [ testCase "Part 1" $ do
        buttons <- Day5.parse "[9] [*9] [/2] [1->9] [oct] [bksp]"
        4268 @=? Day5.part1 buttons,
      testCase "Part 2" $ do
        buttons <- Day5.parse "[9] [*9] [/2] [1->9] [oct] [bksp]"
        35332647 @=? Day5.part2 buttons
    ]

day6 :: TestTree
day6 =
  testGroup
    "Day 6"
    [ testCase "Part 1" $ do
        paths <- Day6.parse "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"
        toEnum 6 @=? Day6.part1 paths,
      testCase "Part 2" $ do
        paths <- Day6.parse "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"
        let reference =
              M.fromList
                [ (toEnum 1, Day6.V2 11 20),
                  (toEnum 2, Day6.V2 10 22),
                  (toEnum 3, Day6.V2 12 20)
                ]
        Just (Day6.V2 12 22) @=? Day6.part2 reference paths M.!? toEnum 7
    ]

day7 :: TestTree
day7 =
  testGroup
    "Day 7"
    [ testCase "Part 1" $ do
        cs <- Day7.parse "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B\n"
        Day7.V2 10185 13797 @=? Day7.part1 cs
    ]

day8 :: TestTree
day8 =
  testGroup
    "Day 8"
    [ testCase "Part 1" $ do
        cs <- Day8.parse "Seed: abcde\nPassword start: 60\nPassword length: 8\n"
        "dceacbed" @=? Day8.part1 cs,
      testCase "Part 2" $ do
        cs <- Day8.parse "Seed: abcde\nPassword start: 60\nPassword length: 8\n"
        "edebcaac" @=? Day8.part2 cs
    ]
