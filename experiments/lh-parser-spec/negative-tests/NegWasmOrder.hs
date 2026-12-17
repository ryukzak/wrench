{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegWasmOrder (badWasm) where

import LH.ParserSpec

{-@ reflect kEq @-}
kEq :: [Int]
kEq = [101, 113]

{-@ reflect kEqz @-}
kEqz :: [Int]
kEqz = [101, 113, 122]

badWasm :: PrefixSafeSpec Int
badWasm = mkPrefixSafeSpec [kEq, kEqz]
