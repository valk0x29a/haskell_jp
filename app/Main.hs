module Main where
import Audit
import Engine
import Query

main :: IO ()
main = do
    divisors (6 :: Integer)