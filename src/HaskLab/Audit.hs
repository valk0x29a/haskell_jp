module Audit where

data Audit a = Audit [String] a deriving (Show, Eq)

tellAudit :: String -> Audit ()
tellAudit msg value = Audit msg value

runAudit :: Audit a -> (a, [String])

evalAudit :: Audit a -> a

class Reportable a where toReport :: a -> String

instance Functor Audit where
    fmap f (Audit tellAudit value) = Audit tellAudit (f value)

instance Applicative Audit where
    pure value = Audit "" value
    (Audit logF f) <*> (Audit logA a) = Audit (logF ++ logA) (f a)

instance Monad Audit where
    return = pure
    (Audit logA valueA) >>= functionB =
        let Audit logB valueB = functionB valueA
        in Audit (logA ++ logB) valueB