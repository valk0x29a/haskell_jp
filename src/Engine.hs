module Engine where
import Audit

divisors :: Integer -> [Integer]
divisors n
    | n <= 0    = []
    | otherwise = small ++ reverse large
  where
    small = [d | d <- takeWhile (\x -> x * x <= n) [1..], n `mod` d == 0]
    large = [n `div` d | d <- small, d * d /= n]

properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

data NumberClass = Deficient | Perfect | Abundant deriving (Show, Eq)
classifyNumber :: Integer -> NumberClass
classifyNumber n = case compare (aliquotSum n) n of
    LT -> Deficient
    EQ -> Perfect
    GT -> Abundant

primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
        all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

isPrime :: Integer -> Bool
isPrime n
    | n < 2                    = False
    | n == 2 || n == 3         = True
    | even n || n `mod` 3 == 0 = False
    | otherwise                = go 5
  where
    go d
        | d * d > n                              = True
        | n `mod` d == 0 || n `mod` (d + 2) == 0 = False
        | otherwise                              = go (d + 6)

primeFactors :: Integer -> [(Integer, Int)]
primeFactors n
    | n < 2     = []
    | otherwise = go n primes
  where
    go 1 _ = []
    go m (p:restPs)
        | p * p > m      = [(m, 1)]
        | m `mod` p == 0 = let (e, m') = stripFactor m p 0
                           in (p, e) : go m' restPs
        | otherwise      = go m restPs
    go _ [] = []

    stripFactor m p acc
        | m `mod` p == 0 = stripFactor (m `div` p) p (acc + 1)
        | otherwise      = (acc, m)

toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
    | b < 2     = error "Podstawa systemu musi wynosic co najmniej 2"
    | n == 0    = [0]
    | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds

fibonacci :: [Integer]
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

data NumberProfile = NumberProfile
    { numberValue :: Integer
    , numberClass :: NumberClass
    , numberPrimeFactors :: [(Integer, Int)]
    , isPalindromeBase2 :: Bool
    , isPalindromeBase10 :: Bool
    } deriving (Show, Eq)

instance Reportable NumberProfile where
    toReport ns = 
        "Liczba " ++ show (numberValue ns) ++ " | Klasa: " ++ show (numberClass ns) ++ " | Liczby pierwsze: " ++ show (numberPrimeFactors ns) ++ " | czy jest Palindromem dwójkowo: " ++ show (isPalindromeBase2 ns) ++ " | czy jest Palindromem dziesiętnie: " ++ show (isPalindromeBase10 ns)

analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber x = do
    tellAudit ("Rozpoczecie analizy liczby: " ++ show x)
    let profile = NumberProfile {
            numberValue = x,
            numberClass = classifyNumber x,
            numberPrimeFactors = primeFactors x,
            isPalindromeBase2 = isPalindromeBase 2 x,
            isPalindromeBase10 = isPalindromeBase 10 x
        }
    tellAudit ("Zakonczenie analizy liczby: " ++ show x)
    return profile