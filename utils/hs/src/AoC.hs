module AoC where


getInput :: IO String
getInput = readFile "input.txt"


data TestResult a b = Ok | Fail a b b

instance (Show a, Show b) => Show (TestResult a b) where
    show Ok = "Test passed."
    show (Fail d r1 r2) = "Test failed! Expected " ++ show r1 ++ " but got " ++ show r2 ++ " for testcase " ++ show d

instance Semigroup (TestResult a b) where
    (Fail d a b) <> _ = Fail d a b
    _ <> (Fail d a b) = Fail d a b
    _ <> _ = Ok

instance Monoid (TestResult a b) where
    mempty = Ok


test :: (Eq b) => (a -> b) -> a -> b -> TestResult a b
test f x expected
    | out == expected = Ok
    | otherwise = Fail x expected out
    where
        out = f x

testMany :: (Eq b) => (a -> b) -> [a] -> [b] -> TestResult a b
testMany f testcases expecteds = mconcat $ zipWith (test f) testcases expecteds
