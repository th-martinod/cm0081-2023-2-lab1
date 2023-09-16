module Main where

--Here the regex-posix, regex-tdfa and HUnit libraries are imported to write
--the regular expressions and do their corresponding tests.

import Test.HUnit
import Text.Regex.Posix as Posix
import Text.Regex.TDFA as TDFA

--This function receives two string data, in this case it will receive a
--regular expression and a word. Finally it returns a boolean. Then, a function
--from the regex-posix library is used to determine whether or not a string
--belongs to the regular expression.
regexPosix :: String -> String -> Bool
regexPosix regex word = word Posix.=~ regex

--This function receives two string data, in this case it will receive a
--regular expression and a word. Finally it returns a boolean. Then, a
--function from the regex-tdfa library is used to determine whether or not a
--string belongs to the regular expression.
regexTDFA :: String -> String -> Bool
regexTDFA regex word = word TDFA.=~ regex

--First, tests are carried out for the regex-posix library, where a regular
--expression will be sent and it will be tested if the string belongs. If
--the expression is well constructed, the Test should return that the
--string belongs.

--For this test, a regular expression is constructed that represents the
--union of car license plates and cell phone numbers. So if you send him
--either of these two items, the test should be right. In this case it is
--tested with a plate.
p1 :: Test
p1 = TestCase (assertEqual "test p1" True (regexPosix
    "(^([[:upper:]]{3})([[:digit:]]{3})$)|3(^[[:digit:]]{9}$)" "TUM777"))

--For this test, a regular expression is constructed that represents license
--plates that begin exactly with the letters "SIM". In this case, the test is
--carried out with a plate with these initials that ends in the numbers "999".
p2 :: Test
p2 = TestCase (assertEqual "test p2" True (regexPosix
     "^SIM[[:digit:]]{3}$" "SIM999"))

--For this test, we construct a RegEx such that a regular expression that
--represents all decimal truncations of the number 15.6636363... that
--contain at least one decimal figure
p3 :: Test
p3 = TestCase (assertEqual "test p3" True (regexPosix
     "(^15,6(63)*$)|(^15,6(63)*6$)" "15,6636"))

--For this test, a regular expression is constructed that represents the set of
--landline numbers that begin with two. In this way, the string (2562563) is
--tested.
p4 :: Test
p4 = TestCase (assertEqual "test p4" True (regexPosix
     "^2[[:digit:]]{6}$" "2980414"))

--For this test, a regular expression is constructed that represents the set of
--house numbers, which is consolidated by the sign "#", followed by two numbers
--preceded by a hyphen and then by two other numbers.
p5 :: Test
p5 = TestCase (assertEqual "test p5" True (regexPosix
     "(^#[[:digit:]]{2})-([[:digit:]]{2}$)" "#51-12"))

----Finally, tests are carried out for the regex-tdfa library, where a regular
--expression will be sent and it will be tested if the string belongs. If
--the expression is well constructed, the Test should return that the
--string belongs.

--After posix testing, we shall start the tests with tdfa!

--For this test, a regular expression is constructed that represents the
--union of car license plates and cell phone numbers. So if you send him
--either of these two items, the test should be right. In this case it is
--tested with a plate.
t1 :: Test
t1 = TestCase (assertEqual "test t1" True (regexTDFA
     "(^([[:upper:]]{3})([[:digit:]]{3})$)|(^3[[:digit:]]{9}$)" "TUM888"))

--For this test, a regular expression is constructed that represents license
--plates that begin exactly with the letters "SIM". In this case, the test is
--carried out with a plate with these initials that ends in the numbers "999".
t2 :: Test
t2 = TestCase (assertEqual "test t2" True (regexTDFA
     "^SIM[[:digit:]]{3}$" "SIM999"))

--For this test, we construct a RegEx such that a regular expression that
--represents all decimal truncations of the number 15.6636363... that
--contain at least one decimal figure
t3 :: Test
t3 = TestCase (assertEqual "test t3" True (regexTDFA
     "^15,6(63)*$|(^15,6(63)*6$)" "15,663"))

--For this test, a regular expression is constructed that represents the set of
--landline numbers that begin with two. In this way, the string (2562563) is
--tested.
t4 :: Test
t4 = TestCase (assertEqual "test t4" True (regexTDFA
     "^2[[:digit:]]{6}$" "2980414"))

--For this test, a regular expression is constructed that represents the set of
--house numbers, which is consolidated by the sign "#", followed by two numbers
--preceded by a hyphen and then by two other numbers.
t5 :: Test
t5 = TestCase (assertEqual "test t5" True (regexTDFA
     "(^#[[:digit:]]{2})-([[:digit:]]{2}$)" "#51-12"))

--Finally, we define a list containing all the tests (one for each library)
testsPosix :: Test
testsPosix = TestList[p1, p2, p3, p4, p5]

testsTDFA :: Test
testsTDFA = TestList[t1, t2, t3, t4, t5]

--And in the main, we just call the functions above
main :: IO()
main = do
    _ <- runTestTT testsPosix
    _ <- runTestTT testsTDFA
    return ()
