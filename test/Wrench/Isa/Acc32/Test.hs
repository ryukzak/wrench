module Wrench.Isa.Acc32.Test (tests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Default
import Data.List (isInfixOf)
import Relude
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Wrench.Isa.Acc32
import Wrench.Machine.Memory
import Wrench.Machine.Types
import Wrench.Report.View (CheckEnv (..), compileTemplate, renderTemplate)
import Wrench.Translator (translate)

tests :: TestTree
tests =
    testGroup
        "ISA"
        [ testCase "flags view: clear flags as dashes, bits with :bin" $ do
            let st = mkState Halt 0
                render t =
                    (`renderTemplate` StateEnv{seLabels = mempty, seState = st, seFinal = st}) . snd
                        <$> compileTemplate (CheckEnv 0 []) views t
            render "{flags} {flags:sym} {flags:bin} {V}{C}" @?= Right "-- -- 00 00"
        , testCase "bgtz taken (acc > 0)" $ do
            runBranch (Bgz 100) 5 @?= 100
        , testCase "bgtz not taken (acc == 0)" $ do
            runBranch (Bgz 100) 0 @?= 10
        , testCase "bgtz not taken (acc < 0)" $ do
            runBranch (Bgz 100) (-1) @?= 10
        , testCase "bltz taken (acc < 0)" $ do
            runBranch (Blz 100) (-1) @?= 100
        , testCase "bltz not taken (acc == 0)" $ do
            runBranch (Blz 100) 0 @?= 10
        , testCase "bltz not taken (acc > 0)" $ do
            runBranch (Blz 100) 5 @?= 10
        , testCase "bgez taken (acc == 0)" $ do
            runBranch (Bgez 100) 0 @?= 100
        , testCase "bgez taken (acc > 0)" $ do
            runBranch (Bgez 100) 5 @?= 100
        , testCase "bgez not taken (acc < 0)" $ do
            runBranch (Bgez 100) (-1) @?= 10
        , testCase "div and rem by zero stop the simulation with an error" $
            for_ [Div 9, Rem 9] $ \instr -> do
                divisionOutcome instr 7 0 @?= Just "division by zero"
                divisionOutcome instr 7 2 @?= Nothing
        , testCase "a quotient that does not fit stops the simulation with an error" $ do
            divisionOutcome (Div 9) minBound (-1) @?= Just "integer overflow"
            divisionOutcome (Rem 9) minBound (-1) @?= Nothing
        , testCase "a divisor that cannot be read is the error, not a division by zero" $
            for_ [Div 100, Rem 100] $ \instr ->
                fmap (("out of memory" `isInfixOf`) . toString) (divisionOutcome instr 7 0) @?= Just True
        , testGroup
            "Absolute address field"
            [ testCase "an address that fits is accepted" $ do
                accepted ".text\n_start:\n    add cell\n    halt\n\n    .data\ncell:    .word 7\n"
            , testCase "rejection names the position, the mnemonic, the field and the range" $ do
                rejected
                    ".text\n_start:\n    add 0x10000\n    halt\n"
                    "test.s:3:9: add: address 65536 is not in 0..65535"
            , -- An address is unsigned, so the operand is not a signed 16-bit field:
              -- a negative one used to survive `signBitAnd` and read backwards.
              testCase "a negative address is rejected" $ do
                rejected
                    ".text\n_start:\n    sub -1\n    halt\n"
                    "test.s:3:9: sub: address -1 is not in 0..65535"
            , testCase "every arithmetic and bitwise operand is checked" $ do
                for_ ["add", "sub", "mul", "div", "rem", "shiftl", "shiftr", "and", "or", "xor"] $ \mnemonic -> do
                    outcome <- translateProgram $ ".text\n_start:\n    " <> mnemonic <> " 0x10000\n    halt\n"
                    case outcome of
                        Right n -> assertFailure $ mnemonic <> " should be rejected, got " <> show n <> " characters"
                        Left err -> do
                            assertBool (mnemonic <> " in: " <> err) $ (mnemonic <> ": address") `isInfixOf` err
                            assertBool ("range in: " <> err) $ "0..65535" `isInfixOf` err
            ]
        , testGroup
            "Relative offset field"
            [ testCase "an address in reach is accepted" $ do
                accepted ".text\n_start:\n    load cell\n    halt\n\n    .data\ncell:    .word 7\n"
            , testCase "a constant is an address, the same as a label" $ do
                let program operand =
                        translateProgramShow $
                            ".text\n_start:\n    load_imm 0\n    load "
                                <> operand
                                <> "\n    halt\n\n    .data\n    .org 0x10\ncell:    .word 7\n"
                program "0x10" @?= program "cell"
            , -- The offset is counted from the instruction, so what fails is the
              -- distance, not the address written in the source.
              testCase "an address out of reach is rejected by its distance" $ do
                rejected
                    ".text\n_start:\n    load_imm 0\n    load 200\n    halt\n"
                    "test.s:4:10: load: relative offset 195 is not in -128..127"
            , testCase "an address behind the instruction" $ do
                accepted ".text\n    .org 0x100\n_start:\n    store 0x80\n    halt\n"
                rejected
                    ".text\n    .org 0x100\n_start:\n    store 0x7f\n    halt\n"
                    "test.s:4:11: store: relative offset -129 is not in -128..127"
            , testCase "a label out of reach is rejected by its distance" $ do
                rejected
                    ".text\n_start:\n    store far\n    halt\n\n    .data\n    .org 0x200\nfar:    .word 0\n"
                    "test.s:3:11: store: relative offset 512 is not in -128..127"
            ]
        , testCase "the absolute operands still take a full machine word" $ do
            accepted ".text\n_start:\n    load_addr 0x12345678\n    halt\n"
        ]

-- | Translate a whole program the way the CLI does, forcing the result so that
-- a field guard firing in 'derefMnemonic' lands here instead of staying a thunk.
translateProgram :: String -> IO (Either String Int)
translateProgram src = do
    outcome <-
        try @ErrorCall
            $ evaluate
            $ length (translateProgramShow src)
    return $ case outcome of
        Left (ErrorCall msg) -> Left msg
        Right n -> Right n

translateProgramShow :: String -> String
translateProgramShow = show . translate @Acc32Isa @Int32 [] 1000 (repeat 0) "test.s"

accepted :: String -> IO ()
accepted src = do
    outcome <- translateProgram src
    case outcome of
        Right _ -> return ()
        Left err -> assertFailure $ "should be accepted, got: " <> err

rejected :: String -> String -> IO ()
rejected src expected = do
    outcome <- translateProgram src
    case outcome of
        Right n -> assertFailure $ "should be rejected, got " <> show n <> " characters"
        Left err -> err @?= expected

-- | Build an initial state with a LoadImm at address 0 (5 bytes) followed by
-- the branch instruction at address 5 (5 bytes). After two instructionStep
-- calls, the acc is set and the branch is evaluated.
mkState :: Acc32Isa Int32 Int32 -> Int32 -> Acc32St Int32
mkState branchInstr accVal =
    let loadInstr = LoadImm accVal
        mem =
            mkIoMem
                def
                ( Mem
                    { memoryData =
                        fromList $
                            [(0, Instruction loadInstr)]
                                <> [(i, InstructionPart) | i <- [1 .. 4]]
                                <> [(5, Instruction branchInstr)]
                                <> [(i, InstructionPart) | i <- [6 .. 9]]
                    , memorySize = 10
                    }
                )
     in initState def 0 mem (mkStdGen 0)

-- | The error, if any, after @load_imm dividend@ and @instr@ on a divisor at 9, before @halt@.
divisionOutcome :: Acc32Isa Int32 Int32 -> Int32 -> Int32 -> Maybe Text
divisionOutcome instr dividend divisor =
    let mem =
            mkIoMem
                def
                ( Mem
                    { memoryData =
                        fromList $
                            [(0, Instruction (LoadImm dividend))]
                                <> [(i, InstructionPart) | i <- [1 .. 4]]
                                <> [(5, Instruction instr), (6, InstructionPart), (7, InstructionPart), (8, Instruction Halt)]
                                <> zip [9 ..] (map Value (wordSplit divisor))
                    , memorySize = 13
                    }
                )
        st :: Acc32St Int32
        st = initState def 0 mem (mkStdGen 0)
     in leftToMaybe $ evalState (instructionStep >> instructionStep >> instructionFetch) st

runBranch :: Acc32Isa Int32 Int32 -> Int32 -> Int
runBranch instr accVal =
    let st = mkState instr accVal
        st' = execState (instructionStep >> instructionStep) st
     in programCounter st'
