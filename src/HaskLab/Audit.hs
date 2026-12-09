module Audit where

data Audit a = Audit [String] a

class Reportable a where toReport :: a -> String