module Wrench.Translator.Parser.Checked.Test (tests) where

import Hedgehog (forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Relude
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testPropertyNamed)
import Wrench.Translator.Parser.Checked (
    ParserConflict (..),
    checkPrefixSafe,
    checkUniqueKeys,
    formatParserConflict,
 )

tests :: TestTree
tests =
    testGroup
        "Parser conflict checks"
        [ testCase "checkPrefixSafe accepts longest-first prefix pairs" $ do
            checkPrefixSafe ["s10", "s11", "s1"] @?= Right ()
            checkPrefixSafe ["i32.eqz", "i32.eq", "i32.load8_u", "i32.load8_s", "i32.load"] @?= Right ()
            checkPrefixSafe ["mulh", "mul", "addi", "add"] @?= Right ()
        , testCase "checkPrefixSafe rejects empty keys" $
            checkPrefixSafe ["add", ""] @?= Left (EmptyKey 1)
        , testCase "checkPrefixSafe rejects duplicate keys" $
            checkPrefixSafe ["add", "sub", "add"] @?= Left (DuplicateKey "add" 0 2)
        , testCase "checkPrefixSafe rejects register prefix shadowing (s1 before s10)" $
            checkPrefixSafe ["s1", "s10", "s11"] @?= Left (PrefixShadow "s1" 0 "s10" 1)
        , testCase "checkPrefixSafe rejects mnemonic prefix shadowing (mul before mulh)" $
            checkPrefixSafe ["mul", "mulh"] @?= Left (PrefixShadow "mul" 0 "mulh" 1)
        , testCase "checkPrefixSafe rejects wasm32 prefix shadowing (i32.eq before i32.eqz)" $
            checkPrefixSafe ["i32.eq", "i32.eqz"] @?= Left (PrefixShadow "i32.eq" 0 "i32.eqz" 1)
        , testCase "checkUniqueKeys allows prefixes in any order while rejecting duplicates" $ do
            checkUniqueKeys ["mul", "mulh", "add", "addi"] @?= Right ()
            checkUniqueKeys ["mul", "mulh", "mul"] @?= Left (DuplicateKey "mul" 0 2)
            checkUniqueKeys [""] @?= Left (EmptyKey 0)
        , testCase "formatParserConflict names both conflicting keys and indices" $
            formatParserConflict (PrefixShadow "s1" 0 "s10" 1)
                @?= "parser conflict: prefix \"s1\" (index 0) shadows \"s10\" (index 1)"
        , testPropertyNamed
            "Descending-length ordering of unique non-empty keys is always prefix-safe"
            "prop_descendingLengthIsPrefixSafe"
            $ property
            $ do
                ks <-
                    forAll $
                        Gen.list (Range.linear 0 30) $
                            Gen.string (Range.linear 1 8) Gen.alphaNum
                let ordered = sortOn (Down . length) (ordNub ks)
                checkPrefixSafe ordered === Right ()
        ]
