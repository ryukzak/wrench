{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegRiscRegOrder (badRegs) where

import LH.ParserSpec

{-@ reflect kS0 @-}
kS0 :: [Int]
kS0 = [115, 48]

{-@ reflect kS1 @-}
kS1 :: [Int]
kS1 = [115, 49]

{-@ reflect kS10 @-}
kS10 :: [Int]
kS10 = [115, 49, 48]

badRegs :: PrefixSafeSpec Int
badRegs = mkPrefixSafeSpec [kS0, kS1, kS10]
