{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegPrefixShadowCodes (badPrefix) where

import LH.ParserSpec

{-@ reflect kAdd @-}
kAdd :: [Int]
kAdd = [97, 100, 100]

{-@ reflect kAddi @-}
kAddi :: [Int]
kAddi = [97, 100, 100, 105]

badPrefix :: PrefixSafeSpec Int
badPrefix = mkPrefixSafeSpec [kAdd, kAddi]
