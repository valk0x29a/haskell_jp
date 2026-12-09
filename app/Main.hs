module Main where
import Audit
import Engine
import Query

main :: IO ()
main = do
    let a = divisors 6
    putStrLn(show 6)