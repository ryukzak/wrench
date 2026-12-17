{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module NegDuplicateStr (badDup) where

import LH.ParserSpec

badDup :: UniqueSpec String
badDup = mkUniqueSpec ["add", "sub", "add"]
