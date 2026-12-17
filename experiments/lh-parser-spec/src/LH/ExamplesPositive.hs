{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module LH.ExamplesPositive (
    okDistinctStr,
    okPrefixForwardStr,
    okPrefixReverseStr,
    okWasmShortFirstStr,
    okRiscRegsAlphaStr,
    okRiscIvAllStr,
    okDistinctCodes,
    okPrefixLongFirstCodes,
    okRiscRegsSafeCodes,
    okWasmSafeCodes,
) where

import LH.ParserSpec

okDistinctStr :: UniqueSpec String
okDistinctStr = mkUniqueSpec ["add", "sub"]

okPrefixForwardStr :: UniqueSpec String
okPrefixForwardStr = mkUniqueSpec ["add", "addi", "mul", "mulh", "halt"]

okPrefixReverseStr :: UniqueSpec String
okPrefixReverseStr = mkUniqueSpec ["halt", "mulh", "mul", "addi", "add"]

okWasmShortFirstStr :: UniqueSpec String
okWasmShortFirstStr =
    mkUniqueSpec
        [ "i32.eq"
        , "i32.eqz"
        , "i32.load"
        , "i32.load8_u"
        , "i32.load8_s"
        , "i32.store"
        , "i32.store8"
        , "br"
        , "br_if"
        ]

okRiscRegsAlphaStr :: UniqueSpec String
okRiscRegsAlphaStr = mkUniqueSpec ["s0", "s1", "s10", "s11"]

okRiscIvAllStr :: UniqueSpec String
okRiscIvAllStr =
    mkUniqueSpec
        [ "add"
        , "addi"
        , "slti"
        , "sub"
        , "mul"
        , "mulh"
        , "div"
        , "rem"
        , "sll"
        , "slli"
        , "srl"
        , "srli"
        , "sra"
        , "srai"
        , "and"
        , "andi"
        , "or"
        , "ori"
        , "xor"
        , "xori"
        , "mv"
        , "sw"
        , "sb"
        , "lui"
        , "lw"
        , "lb"
        , "j"
        , "jal"
        , "jalr"
        , "beq"
        , "beqz"
        , "bne"
        , "bnez"
        , "blt"
        , "bltu"
        , "bge"
        , "bgeu"
        , "halt"
        ]

{-@ reflect kAdd @-}
kAdd :: [Int]
kAdd = [97, 100, 100]

{-@ reflect kAddi @-}
kAddi :: [Int]
kAddi = [97, 100, 100, 105]

{-@ reflect kSub @-}
kSub :: [Int]
kSub = [115, 117, 98]

{-@ reflect kS0 @-}
kS0 :: [Int]
kS0 = [115, 48]

{-@ reflect kS1 @-}
kS1 :: [Int]
kS1 = [115, 49]

{-@ reflect kS10 @-}
kS10 :: [Int]
kS10 = [115, 49, 48]

{-@ reflect kS11 @-}
kS11 :: [Int]
kS11 = [115, 49, 49]

{-@ reflect kEq @-}
kEq :: [Int]
kEq = [101, 113]

{-@ reflect kEqz @-}
kEqz :: [Int]
kEqz = [101, 113, 122]

okDistinctCodes :: PrefixSafeSpec Int
okDistinctCodes = mkPrefixSafeSpec [kAdd, kSub]

okPrefixLongFirstCodes :: PrefixSafeSpec Int
okPrefixLongFirstCodes = mkPrefixSafeSpec [kAddi, kAdd]

okRiscRegsSafeCodes :: PrefixSafeSpec Int
okRiscRegsSafeCodes = mkPrefixSafeSpec [kS0, kS10, kS11, kS1]

okWasmSafeCodes :: PrefixSafeSpec Int
okWasmSafeCodes = mkPrefixSafeSpec [kEqz, kEq]
