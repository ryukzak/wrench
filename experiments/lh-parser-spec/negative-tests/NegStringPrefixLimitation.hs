{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegStringPrefixLimitation (testRawString) where

import LH.ParserSpec

-- Fails with UNSAFE: PLE does not unfold unpackCString# for string literals.
testRawString :: PrefixSafeSpec Char
testRawString = mkPrefixSafeSpec ["addi", "add"]
