{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegEmptyKey (badEmpty) where

import LH.ParserSpec

{-@ reflect kAdd @-}
kAdd :: [Int]
kAdd = [97, 100, 100]

badEmpty :: PrefixSafeSpec Int
badEmpty = mkPrefixSafeSpec [kAdd, []]
