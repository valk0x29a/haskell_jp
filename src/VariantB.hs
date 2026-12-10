module VariantB where

import qualified Data.List as L
import Audit
import Engine

-- | Zamienia liste cyfr w danej podstawie z powrotem na liczbe Integer.
fromDigitsBase :: Integer -> [Integer] -> Integer
fromDigitsBase base = L.foldl' (\acc d -> acc * base + d) 0

-- | Zwraca wszystkie rotacje cykliczne listy (np. [1,9,7] -> [[1,9,7],[9,7,1],[7,1,9]]).
rotations :: [a] -> [[a]]
rotations [] = []
rotations xs = take (length xs) (iterate rotateLeft xs)
  where
    rotateLeft []       = []
    rotateLeft (y : ys) = ys ++ [y]

-- | Sprawdza, czy liczba jest kolowa liczba pierwsza (kazda rotacja jej cyfr dziesietnych jest pierwsza).
isCircularPrime :: Integer -> Bool
isCircularPrime n
    | n < 2     = False
    | otherwise = all (isPrime . fromDigitsBase 10) (rotations (toDigitsBase 10 n))

-- | Sprawdza, czy liczba jest podwojnym palindromem (w bazie 10 i 2).
isDoublePalindrome :: Integer -> Bool
isDoublePalindrome n
    | n < 0     = False
    | otherwise = isPalindromeBase 10 n && isPalindromeBase 2 n

-- | Odwraca cyfry dziesietne nieujemnej liczby calkowitej (kontrliczba).
reverseInteger :: Integer -> Integer
reverseInteger n
    | n < 0     = 0
    | otherwise = fromDigitsBase 10 (reverse (toDigitsBase 10 n))

-- | Wynik procedury Lychrel dla podanej liczby poczatkowej i limitu krokow.
data LychrelResult = LychrelResult
    { lychrelInput    :: Integer
    , lychrelMaxSteps :: Int
    , lychrelOutcome  :: Maybe (Int, Integer)
    } deriving (Show, Eq)

instance Reportable LychrelResult where
    toReport res = case lychrelOutcome res of
        Just (steps, pal) ->
            "Lychrel(" ++ show (lychrelInput res)
                ++ ", maxK=" ++ show (lychrelMaxSteps res)
                ++ "): znaleziono palindrom " ++ show pal
                ++ " po " ++ show steps ++ " krokach ("
                ++ show (Just (steps, pal)) ++ ")"
        Nothing ->
            "Lychrel(" ++ show (lychrelInput res)
                ++ ", maxK=" ++ show (lychrelMaxSteps res)
                ++ "): nie osiagnieto palindromu w limicie krokow (Nothing)"

-- | Wykonuje do maxK krokow sumowania liczby z jej kontrliczba w monadzie Audit,
-- rejestrujac kazdy krok w dzienniku audytu.
runLychrel :: Int -> Integer -> Audit LychrelResult
runLychrel maxK x = do
    tellAudit ("Rozpoczecie procedury Lychrel dla x = " ++ show x ++ ", maxK = " ++ show maxK)
    outcome <- go 0 x
    return (LychrelResult x maxK outcome)
  where
    go :: Int -> Integer -> Audit (Maybe (Int, Integer))
    go step cur
        | cur < 0 = do
            tellAudit "Liczba ujemna nie jest obslugiwana w procedurze Lychrel."
            return Nothing
        | isPalindromeBase 10 cur = do
            tellAudit ("Krok " ++ show step ++ ": " ++ show cur ++ " jest palindromem.")
            return (Just (step, cur))
        | step >= maxK = do
            tellAudit ("Osiagnieto limit " ++ show maxK ++ " krokow bez znalezienia palindromu (ostatnia wartosc: " ++ show cur ++ ").")
            return Nothing
        | otherwise = do
            let rev = reverseInteger cur
                nextVal = cur + rev
            tellAudit ("Krok " ++ show (step + 1) ++ ": " ++ show cur ++ " + " ++ show rev ++ " = " ++ show nextVal)
            go (step + 1) nextVal
