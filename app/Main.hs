module Main where

import System.Environment (getArgs)
import System.IO (hFlush, isEOF, stdout)
import Audit
import Engine
import Query
import VariantB

printAuditResult :: Reportable a => Audit a -> IO ()
printAuditResult auditAction = do
    let (res, logs) = runAudit auditAction
    putStrLn (toReport res)
    let nonEmptyLogs = filter (not . null) logs
    if null nonEmptyLogs
        then return ()
        else do
            putStrLn "Log audytu:"
            mapM_ (\msg -> putStrLn ("  - " ++ msg)) nonEmptyLogs

executeCommandLine :: String -> IO ()
executeCommandLine line = case parseCommand line of
    Left err -> putStrLn ("Blad: " ++ err)
    Right (CmdQuery q) -> printAuditResult (evalQuery q)
    Right (CmdLychrel maxK x) -> printAuditResult (runLychrel maxK x)
    Right (CmdAnalyze x) -> putStrLn (toReport (analyzeNumber x))

printHelp :: IO ()
printHelp = putStrLn $ unlines
    [ "Dostepne polecenia:"
    , "  <agg> take <k> <strumien> [ONP...]    (agg: list|count|sum|max, strumien: primes|fib|nat)"
    , "  <agg> upto <lim> <strumien> [ONP...]"
    , "    Predykaty ONP: prime, palindrome <b>, mod <m> <r>, circular, doublepal"
    , "    Operatory ONP: NOT, AND, OR"
    , "  lychrel <maxK> <x>                    (procedura Lychrel z logiem w Audit)"
    , "  analyze <x>                           (profil liczby z Engine)"
    , "  :help | :quit"
    ]

repl :: IO ()
repl = do
    putStr "hasklab> "
    hFlush stdout
    eof <- isEOF
    if eof
        then return ()
        else do
            line <- getLine
            case words line of
                []        -> repl
                [":quit"] -> return ()
                [":q"]    -> return ()
                [":help"] -> printHelp >> repl
                [":h"]    -> printHelp >> repl
                _         -> executeCommandLine line >> repl

main :: IO ()
main = do
    args <- getArgs
    if null args
        then do
            putStrLn "HaskLab CLI (wpisz :help po pomoc, :quit aby wyjsc)"
            repl
        else executeCommandLine (unwords args)
