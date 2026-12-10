module Main where

import System.Environment (getArgs)
import System.IO (hFlush, isEOF, stdout)
import Audit
import Engine
import Query
import VariantB

printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn auditAction = do
    let (res, logs) = runAudit auditAction
    putStrLn (toReport res)
    if traceOn
        then do
            let nonEmptyLogs = filter (not . null) logs
            if null nonEmptyLogs
                then return ()
                else do
                    putStrLn "Log audytu:"
                    mapM_ (\msg -> putStrLn ("  - " ++ msg)) nonEmptyLogs
        else return ()

executeCommandLine :: Bool -> String -> IO ()
executeCommandLine traceOn line = case parseCommand line of
    Left err -> putStrLn ("[BLAD] " ++ err)
    Right (CmdQuery q) -> printAudited traceOn (evalQuery q)
    Right (CmdLychrel maxK x) -> printAudited traceOn (runLychrel maxK x)
    Right (CmdAnalyze x) -> printAudited traceOn (analyzeNumber x)

printHelp :: IO ()
printHelp = putStrLn $ unlines
    [ "Dostepne polecenia:"
    , "  <agg> take <k> <strumien> [ONP...]    (agg: list|count|sum|max, strumien: primes|fib|nat)"
    , "  <agg> upto <lim> <strumien> [ONP...]"
    , "    Predykaty ONP: prime, palindrome <b>, mod <m> <r>, circular, doublepal"
    , "    Operatory ONP: NOT, AND, OR"
    , "  lychrel <maxK> <x>                    (procedura Lychrel z logiem w Audit)"
    , "  analyze <x>                           (profil liczby z Engine)"
    , "  :trace on | :trace off"
    , "  :help | :quit"
    ]

replLoop :: Bool -> IO ()
replLoop traceOn = do
    putStr "hasklab> "
    hFlush stdout
    eof <- isEOF
    if eof
        then return ()
        else do
            line <- getLine
            case words line of
                []        -> replLoop traceOn
                [":quit"] -> return ()
                [":q"]    -> return ()
                [":help"] -> printHelp >> replLoop traceOn
                [":h"]    -> printHelp >> replLoop traceOn
                [":trace", "on"]  -> putStrLn "Audyt wlaczony." >> replLoop True
                [":trace", "off"] -> putStrLn "Audyt wylaczony." >> replLoop False
                (":trace" : _) ->
                    putStrLn "[BLAD] Uzycie: :trace on | :trace off" >> replLoop traceOn
                _         -> executeCommandLine traceOn line >> replLoop traceOn

main :: IO ()
main = do
    args <- getArgs
    if null args
        then do
            putStrLn "HaskLab CLI (wpisz :help po pomoc, :quit aby wyjsc)"
            replLoop False
        else executeCommandLine False (unwords args)
