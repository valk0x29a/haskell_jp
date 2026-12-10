module Query where

import qualified Data.List as L
import Text.Read (readMaybe)
import Audit
import Engine
import VariantB

-- | Rodzaj nieskonczonego strumienia wejsciowego.
data StreamKind
    = StreamPrimes
    | StreamFib
    | StreamNat
    deriving (Show, Eq)

-- | Zrodlo elementow wraz z metoda ograniczenia strumienia.
data StreamSource
    = StreamTake Int StreamKind
    | StreamTakeWhile Integer StreamKind
    deriving (Show, Eq)

-- | Atomowe predykaty dostepne w wyrazeniach ONP.
data Predicate
    = PredPrime
    | PredPalindrome Integer
    | PredMod Integer Integer
    | PredCircular
    | PredDoublePal
    deriving (Show, Eq)

-- | Rekurencyjne drzewo AST filtrow logicznych.
data FilterExpr
    = AlwaysTrue
    | Pred Predicate
    | Not FilterExpr
    | And FilterExpr FilterExpr
    | Or FilterExpr FilterExpr
    deriving (Show, Eq)

-- | Sposob agregacji przefiltrowanego strumienia.
data Aggregation
    = AggList
    | AggCount
    | AggSum
    | AggMax
    deriving (Show, Eq)

-- | Pelna reprezentacja zapytania po parsowaniu.
data Query = Query
    { queryAgg    :: Aggregation
    , querySource :: StreamSource
    , queryFilter :: FilterExpr
    } deriving (Show, Eq)

-- | Wynik wykonania zapytania (z bezpiecznym Maybe Integer dla maksimum).
data QueryResult
    = ResList [Integer]
    | ResCount Integer
    | ResSum Integer
    | ResMax (Maybe Integer)
    deriving (Show, Eq)

instance Reportable QueryResult where
    toReport (ResList xs)      = "Lista (" ++ show (length xs) ++ "): " ++ show xs
    toReport (ResCount n)      = "Liczba elementow: " ++ show n
    toReport (ResSum s)        = "Suma: " ++ show s
    toReport (ResMax Nothing)  = "Maksimum: brak (pusty wynik)"
    toReport (ResMax (Just m)) = "Maksimum: " ++ show m

-- | Najwyzszy poziom polecen obslugiwanych przez parser.
data Command
    = CmdQuery Query
    | CmdLychrel Int Integer
    | CmdAnalyze Integer
    deriving (Show, Eq)

-- | Bezpieczne parsowanie liczby calkowitej Integer za pomoca readMaybe.
parseInteger :: String -> Either String Integer
parseInteger s = case readMaybe s of
    Just n  -> Right n
    Nothing -> Left ("Niepoprawna liczba calkowita: " ++ s)

-- | Bezpieczne parsowanie nieujemnej liczby Int za pomoca readMaybe.
parseNonNegInt :: String -> Either String Int
parseNonNegInt s = case readMaybe s of
    Just n | n >= 0 -> Right n
    _               -> Left ("Wymagana nieujemna liczba typu Int: " ++ s)

-- | Parsowanie nazwy agregacji.
parseAgg :: String -> Either String Aggregation
parseAgg "list"  = Right AggList
parseAgg "count" = Right AggCount
parseAgg "sum"   = Right AggSum
parseAgg "max"   = Right AggMax
parseAgg s       = Left ("Nieznana agregacja: " ++ s ++ ". Dozwolone: list, count, sum, max.")

-- | Parsowanie nazwy strumienia.
parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right StreamPrimes
parseStreamKind "fib"    = Right StreamFib
parseStreamKind "nat"    = Right StreamNat
parseStreamKind s        = Left ("Nieznany strumien: " ++ s ++ ". Dozwolone: primes, fib, nat.")

-- | Parsowanie klauzuli zrodla: take <k> <strumien> | upto <lim> <strumien>.
parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : kStr : sStr : rest) = do
    k  <- parseNonNegInt kStr
    sk <- parseStreamKind sStr
    return (StreamTake k sk, rest)
parseSource ("upto" : limStr : sStr : rest) = do
    lim <- parseInteger limStr
    sk  <- parseStreamKind sStr
    return (StreamTakeWhile lim sk, rest)
parseSource _ = Left "Uzycie: <list|count|sum|max> <take k s | upto lim s> [ONP]"

-- | Stosowy parser wyrazen w Odwrotnej Notacji Polskiej (ONP).
-- Uwaga: b to prawy operand, a to lewy operand zdejmowany ze stosu.
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [res] = Right res
parseRpn [] _     = Left "Niepoprawne wyrazenie ONP (zla liczba operatorow lub operandow)."
parseRpn ("NOT" : ts) (a : st)     = parseRpn ts (Not a : st)
parseRpn ("AND" : ts) (b : a : st) = parseRpn ts (And a b : st)
parseRpn ("OR"  : ts) (b : a : st) = parseRpn ts (Or a b : st)
parseRpn (op : _) _ | op `elem` ["NOT", "AND", "OR"] =
    Left ("Niepoprawne wyrazenie ONP (za malo argumentow dla operatora " ++ op ++ ").")
parseRpn (tok : ts) st             = parseAtom tok ts st

-- | Parsowanie atomowych predykatow wraz z ich argumentami pozycyjnymi.
parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" ts st =
    parseRpn ts (Pred PredPrime : st)
parseAtom "circular" ts st =
    parseRpn ts (Pred PredCircular : st)
parseAtom "doublepal" ts st =
    parseRpn ts (Pred PredDoublePal : st)
parseAtom "palindrome" (bStr : ts) st = do
    b <- parseInteger bStr
    if b < 2
        then Left "Podstawa systemu w predykacie palindrome <b> musi wynosic co najmniej 2."
        else parseRpn ts (Pred (PredPalindrome b) : st)
parseAtom "palindrome" [] _ =
    Left "Brakujacy argument podstawy dla predykatu palindrome <b>."
parseAtom "mod" (mStr : rStr : ts) st = do
    m <- parseInteger mStr
    r <- parseInteger rStr
    if m <= 0
        then Left "Dzielnik <m> w predykacie mod <m> <r> musi byc dodatni."
        else parseRpn ts (Pred (PredMod m r) : st)
parseAtom "mod" _ _ =
    Left "Brakujace argumenty dla predykatu mod <m> <r>."
parseAtom tok _ _ =
    Left ("Nieznany token w wyrazeniu ONP: " ++ tok)

-- | Parsowanie pelnego polecenia tekstowego do Command.
parseCommand :: String -> Either String Command
parseCommand input = case words input of
    [] -> Left "Puste polecenie."
    ["lychrel", maxKStr, xStr] -> do
        maxK <- parseNonNegInt maxKStr
        x    <- parseInteger xStr
        if x < 0
            then Left "Argument <x> w komendzie lychrel musi byc nieujemny."
            else Right (CmdLychrel maxK x)
    ("lychrel" : _) ->
        Left "Uzycie: lychrel <maxK> <x>"
    ["analyze", xStr] -> do
        x <- parseInteger xStr
        return (CmdAnalyze x)
    ("analyze" : _) ->
        Left "Uzycie: analyze <x>"
    (aggStr : restTokens) -> do
        agg <- parseAgg aggStr
        (src, rpnTokens) <- parseSource restTokens
        filt <- if null rpnTokens
            then Right AlwaysTrue
            else parseRpn rpnTokens []
        return (CmdQuery (Query agg src filt))

-- | Kompilacja pojedynczego predykatu do funkcji (Integer -> Bool).
compilePred :: Predicate -> (Integer -> Bool)
compilePred PredPrime          = isPrime
compilePred (PredPalindrome b) = \n -> n >= 0 && isPalindromeBase b n
compilePred (PredMod m r)      = (== r) . (`mod` m)
compilePred PredCircular       = isCircularPrime
compilePred PredDoublePal      = isDoublePalindrome

-- | Jednokrotna kompilacja drzewa AST do domkniecia (Integer -> Bool).
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred p)   = compilePred p
compileFilter (Not e)    = not . compileFilter e
compileFilter (And a b)  = let fa = compileFilter a; fb = compileFilter b in \x -> fa x && fb x
compileFilter (Or a b)   = let fa = compileFilter a; fb = compileFilter b in \x -> fa x || fb x

-- | Zwraca odpowiedni nieskonczony strumien liczb Integer.
streamValues :: StreamKind -> [Integer]
streamValues StreamPrimes = primes
streamValues StreamFib    = fibonacci
streamValues StreamNat    = [1 ..]

-- | Leniwy ewaluator zapytan w monadzie Audit z uzyciem L.foldl' dla agregacji.
evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg src filt) = do
    tellAudit ("Kompilacja filtru AST: " ++ show filt)
    let predFn = compileFilter filt
    selected <- case src of
        StreamTake k sk -> do
            tellAudit ("Pobieranie pierwszych " ++ show k ++ " pasujacych elementow ze strumienia " ++ show sk)
            return (take k (filter predFn (streamValues sk)))
        StreamTakeWhile lim sk -> do
            tellAudit ("Filtrowanie elementow <= " ++ show lim ++ " ze strumienia " ++ show sk)
            return (filter predFn (takeWhile (<= lim) (streamValues sk)))
    tellAudit ("Wykonywanie agregacji: " ++ show agg)
    let result = aggregate agg selected
    tellAudit ("Wynik zapytania: " ++ toReport result)
    return result
  where
    aggregate :: Aggregation -> [Integer] -> QueryResult
    aggregate AggList  xs = ResList xs
    aggregate AggCount xs = ResCount (L.foldl' (\acc _ -> acc + 1) 0 xs)
    aggregate AggSum   xs = ResSum (L.foldl' (+) 0 xs)
    aggregate AggMax   xs = ResMax (L.foldl' stepMax Nothing xs)

    stepMax :: Maybe Integer -> Integer -> Maybe Integer
    stepMax Nothing  x = x `seq` Just x
    stepMax (Just m) x = let m' = max m x in m' `seq` Just m'
