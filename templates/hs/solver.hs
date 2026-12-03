{-# LANGUAGE QuasiQuotes #-}

import Text.RawString.QQ
import Data.List
import AoC
import AoC.Utils
import AoC.CLI

type Parsed = [Int]
type Sol1 = Int
type Sol2 = Int

parse :: String -> Parsed
parse input = undefined

solve1 :: Parsed -> Sol1
solve1 parsed = undefined

solve2 :: Parsed -> Sol2
solve2 parsed = undefined


testcases_p1 = [[r||]]
testresults_p1 = [0]
testcases_p2 = testcases_p1
testresults_p2 = [0]
test1 = testMany (solve1 . parse) testcases_p1 testresults_p1
test2 = testMany (solve2 . parse) testcases_p2 testresults_p2

main = main' parse solve1 solve2 test1 test2
