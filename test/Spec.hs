import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Default
import Data.Text (isInfixOf, replace, toTitle)
import Data.Text qualified as T
import Relude
import System.FilePath
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit
import Test.Tasty.Ingredients.Rerun (defaultMainWithRerun)
import Text.Pretty.Simple (pShowNoColor)
import Wrench.Config
import Wrench.Highlight.Test qualified
import Wrench.Isa.Acc32 (Acc32St)
import Wrench.Isa.Acc32 qualified as Acc32
import Wrench.Isa.Acc32.Test qualified
import Wrench.Isa.F32a (F32aSt)
import Wrench.Isa.F32a qualified as F32a
import Wrench.Isa.F32a.Test qualified
import Wrench.Isa.M68k (M68kSt)
import Wrench.Isa.M68k qualified as M68k
import Wrench.Isa.M68k.Test qualified
import Wrench.Isa.RiscIv (RiscIvSt)
import Wrench.Isa.RiscIv qualified as RiscIv
import Wrench.Isa.RiscIv.Test qualified
import Wrench.Isa.Test qualified
import Wrench.Isa.VliwIv (VliwIvSt)
import Wrench.Isa.VliwIv qualified as VliwIv
import Wrench.Isa.VliwIv.Test qualified
import Wrench.Isa.Wasm32 qualified as Wasm32
import Wrench.Isa.Wasm32.LocalNames (resolveLocalNames)
import Wrench.Isa.Wasm32.State (Wasm32St)
import Wrench.Isa.Wasm32.Test qualified
import Wrench.Machine.BitPack.Test qualified
import Wrench.Machine.Memory
import Wrench.Machine.Memory.Test qualified
import Wrench.Machine.Types
import Wrench.Machine.Types.Test qualified
import Wrench.Report.Test qualified
import Wrench.Translator
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types
import Wrench.Wrench

main :: IO ()
main = defaultMainWithRerun tests

tests :: TestTree
tests =
    testGroup
        "Wrench"
        [ testGroup
            "Config"
            [ goldenConfig "test/golden/config/bad_no_limit.yaml"
            , goldenConfig "test/golden/config/bad_no_memory_size.yaml"
            , goldenConfig "test/golden/config/bad_too_much_limit.yaml"
            , goldenConfig "test/golden/config/bad_unknown_field.yaml"
            , goldenConfig "test/golden/config/only_strict.yaml"
            , goldenConfig "test/golden/config/smoke.yaml"
            ]
        , testGroup
            "Translator diagnostics"
            [ testCase "Unresolved label reports the line it is referenced on" $ do
                let src = toString $ unlines ["    .text", "_start:", "    j        nowhere"]
                outcome <-
                    try @ErrorCall
                        $ evaluate
                        $ forceTranslation
                        $ translate @RiscIv.RiscIvIsa @Int32 [] 1000 (repeat 0) "typo.s" src
                case outcome of
                    Right _ -> assertFailure "translation unexpectedly succeeded on an unresolved label"
                    Left (ErrorCallWithLocation msg _location) -> do
                        let msg' = toText msg
                        assertBool ("no source position in: " <> msg) ("typo.s:3:" `isInfixOf` msg')
                        assertBool ("no label name in: " <> msg) ("nowhere" `isInfixOf` msg')
            , testCase "Word initializers resolve absolute data and code addresses" $ do
                let src =
                        toString $
                            unlines
                                [ ".data"
                                , ".org 32"
                                , "buffer: .word 'ab'"
                                , "cursor: .word buffer, later, cursor, 'XY', -1, entry"
                                , "later: .word 0"
                                , ".text"
                                , ".org 128"
                                , "entry:"
                                , "halt"
                                ]
                case translate @RiscIv.RiscIvIsa @Int32 [] 256 (repeat 0) "data.s" src of
                    Left err -> assertFailure (toString err)
                    Right TranslatorResult{dump} ->
                        traverse (fmap snd . readWord dump) [40, 44 .. 64]
                            @?= Right [32, 68, 40, 88, 89, -1, 128]
            , testCase "Undefined data initializer reports operand position" $ do
                let src = ".data\nptr: .word 0, missing\n"
                case translate @RiscIv.RiscIvIsa @Int32 [] 256 (repeat 0) "data.s" src of
                    Right _ -> assertFailure "unexpectedly resolved missing"
                    Left err ->
                        assertBool (toString err) $
                            "data.s:2:15" `isInfixOf` err && "missing" `isInfixOf` err
            , testCase "A data value too wide for the word reports its position" $ do
                let src = toString $ unlines ["    .data", "big: .word 0xFFFFFFFF, 4294967297"]
                case translate @RiscIv.RiscIvIsa @Int32 [] 1000 (repeat 0) "data.s" src of
                    Right _ -> assertFailure "translation unexpectedly succeeded on a too-wide .word"
                    Left err -> do
                        assertBool ("no source position in: " <> toString err) $ "data.s:2:24" `isInfixOf` err
                        assertBool ("no machine word in: " <> toString err) $ "machine word" `isInfixOf` err
            , testCase "A data value too wide for a byte reports its position" $ do
                let src = toString $ unlines ["    .data", "small: .byte 300"]
                case translate @RiscIv.RiscIvIsa @Int32 [] 1000 (repeat 0) "data.s" src of
                    Right _ -> assertFailure "translation unexpectedly succeeded on a too-wide .byte"
                    Left err -> do
                        assertBool ("no source position in: " <> toString err) $ "data.s:2:14" `isInfixOf` err
                        assertBool ("no byte range in: " <> toString err) $ "expected -128..255" `isInfixOf` err
            ]
        , spaceTests
        , Wrench.Isa.Test.tests
        , testGroup "Report" [Wrench.Report.Test.tests]
        , Wrench.Highlight.Test.tests
        , Wrench.Machine.Types.Test.tests
        , Wrench.Machine.Memory.Test.tests
        , Wrench.Machine.BitPack.Test.tests
        , testGroup
            "RiscIv IV 32"
            [ testGroup
                "Translator"
                [ goldenTranslate RiscIv "test/golden/risc-iv-32/count.s"
                , goldenTranslate RiscIv "test/golden/risc-iv-32/factorial.s"
                , goldenTranslate RiscIv "test/golden/risc-iv-32/hello.s"
                , goldenTranslate RiscIv "test/golden/risc-iv-32/all.s"
                , goldenTranslate RiscIv "test/golden/risc-iv-32/lui_addi.s"
                , goldenTranslate RiscIv "test/golden/risc-iv-32/imm_sign_extend.s"
                ]
            , Wrench.Isa.RiscIv.Test.tests
            , testGroup
                "Simulator"
                [ goldenSimulate RiscIv "test/golden/risc-iv-32/all.s" "test/golden/risc-iv-32/all.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/count.s" "test/golden/risc-iv-32/count.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/get_put_char.s" "test/golden/risc-iv-32/get_put_char_87.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/get_put_char.s" "test/golden/risc-iv-32/get_put_char_abcd.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/get_put_char.s" "test/golden/risc-iv-32/get_put_char_null.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/get_put_char.s" "test/golden/risc-iv-32/get_put_char_nothing.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/bge_bgeu.s" "test/golden/risc-iv-32/bge_bgeu.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/lui_addi.s" "test/golden/risc-iv-32/lui_addi.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/imm_sign_extend.s" "test/golden/risc-iv-32/imm_sign_extend.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/sb.s" "test/golden/risc-iv-32/sb.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/multi_sections.s" "test/golden/risc-iv-32/multi_sections.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/reordered_sections.s" "test/golden/risc-iv-32/reordered_sections.yaml"
                , goldenSimulate RiscIv "test/golden/risc-iv-32/memory_init.s" "test/golden/risc-iv-32/memory_init.yaml"
                , testGroup
                    "Factorial"
                    [ goldenSimulate RiscIv "test/golden/risc-iv-32/factorial.s" "test/golden/risc-iv-32/factorial_input_5.yaml"
                    , goldenSimulateFail
                        RiscIv
                        "test/golden/risc-iv-32/factorial.s"
                        "test/golden/risc-iv-32/factorial_input_5_fail_assert.yaml"
                    , goldenSimulate RiscIv "test/golden/risc-iv-32/factorial.s" "test/golden/risc-iv-32/factorial_input_7.yaml"
                    ]
                , testGroup
                    "Factorial Rec"
                    [ goldenSimulate
                        RiscIv
                        "test/golden/risc-iv-32/factorial_rec.s"
                        "test/golden/risc-iv-32/factorial_rec_input_5.yaml"
                    ]
                , testGroup
                    "Generated tests"
                    [ generatedTest RiscIv "factorial" 11
                    , generatedTest' RiscIv "factorial_rec" "factorial" 11
                    , generatedTest RiscIv "get_put_char" 12
                    , generatedTest RiscIv "hello" 1
                    , generatedTest RiscIv "logical_not" 2
                    ]
                ]
            ]
        , testGroup
            "F32a"
            [ Wrench.Isa.F32a.Test.tests
            , testGroup
                "Translator"
                [ goldenTranslate F32a "test/golden/f32a/all.s"
                , goldenTranslate F32a "test/golden/f32a/logical_not.s"
                , goldenTranslate F32a "test/golden/f32a/hello.s"
                , goldenTranslate F32a "test/golden/f32a/div.s"
                , goldenTranslate F32a "test/golden/f32a/factorial.s"
                , goldenTranslate F32a "test/golden/f32a/jmp_and_call.s"
                ]
            , testGroup
                "Simulator"
                [ goldenSimulate F32a "test/golden/f32a/all.s" "test/golden/f32a/all.yaml"
                , goldenSimulate F32a "test/golden/f32a/div.s" "test/golden/f32a/div_27_4.yaml"
                , goldenSimulate F32a "test/golden/f32a/div.s" "test/golden/f32a/div_3_2.yaml"
                , goldenSimulateFail F32a "test/golden/f32a/div.s" "test/golden/f32a/div_2_3.yaml"
                , goldenSimulate F32a "test/golden/f32a/carry.s" "test/golden/f32a/carry.yaml"
                , goldenSimulate F32a "test/golden/f32a/factorial.s" "test/golden/f32a/factorial.yaml"
                , goldenSimulate F32a "test/golden/f32a/jmp_and_call.s" "test/golden/f32a/jmp_and_call.yaml"
                , goldenSimulate F32a "test/golden/f32a/get_put_char.s" "test/golden/f32a/get_put_char_nothing.yaml"
                ]
            , testGroup
                "Generated tests"
                [ generatedTest F32a "factorial" 11
                , generatedTest F32a "get_put_char" 12
                , generatedTest F32a "hello" 1
                , generatedTest F32a "logical_not" 2
                ]
            ]
        , testGroup
            "Acc32"
            [ Wrench.Isa.Acc32.Test.tests
            , testGroup
                "Translator"
                [ goldenTranslate Acc32 "test/golden/acc32/logical_not.s"
                , goldenTranslate Acc32 "test/golden/acc32/hello.s"
                , goldenTranslate Acc32 "test/golden/acc32/get_put_char.s"
                , goldenTranslate Acc32 "test/golden/acc32/factorial.s"
                , goldenTranslate Acc32 "test/golden/acc32/all.s"
                , goldenTranslate Acc32 "test/golden/acc32/relative.s"
                , goldenTranslate Acc32 "test/golden/acc32/label_like_instr.s"
                ]
            , testGroup
                "Acc32"
                [ goldenSimulate Acc32 "test/golden/acc32/all.s" "test/golden/acc32/all.yaml"
                , goldenSimulate Acc32 "test/golden/acc32/error_sym.s" "test/golden/acc32/error_sym.yaml"
                , goldenSimulate Acc32 "test/golden/acc32/overflow.s" "test/golden/acc32/overflow.yaml"
                , goldenSimulate Acc32 "test/golden/acc32/shift_count.s" "test/golden/acc32/shift_count.yaml"
                , goldenSimulate Acc32 "test/golden/acc32/get_put_char.s" "test/golden/acc32/get_put_char_nothing.yaml"
                ]
            , testGroup
                "Generated tests"
                [ generatedTest Acc32 "factorial" 11
                , generatedTest Acc32 "get_put_char" 12
                , generatedTest Acc32 "hello" 1
                , generatedTest Acc32 "logical_not" 2
                , generatedTest Acc32 "dup" 1
                ]
            ]
        , testGroup
            "M68k"
            [ testGroup
                "Translator"
                [ goldenTranslate M68k "test/golden/m68k/all.s"
                , goldenTranslate M68k "test/golden/m68k/factorial.s"
                , goldenTranslate M68k "test/golden/m68k/get_put_char.s"
                , goldenTranslate M68k "test/golden/m68k/hello.s"
                , goldenTranslate M68k "test/golden/m68k/logical_not.s"
                , goldenTranslate M68k "test/golden/m68k/shift_commands.s"
                ]
            , Wrench.Isa.M68k.Test.tests
            , testGroup
                "Simulator"
                [ goldenSimulate M68k "test/golden/m68k/all.s" "test/golden/m68k/all.yaml"
                , goldenSimulate M68k "test/golden/m68k/shift_commands.s" "test/golden/m68k/shift_commands.yaml"
                , goldenSimulate M68k "test/golden/m68k/hello-byte.s" "test/golden/m68k/hello.yaml"
                , goldenSimulate M68k "test/golden/m68k/factorial_recursive.s" "test/golden/m68k/factorial_recursive.yaml"
                ]
            , testGroup
                "Generated tests"
                [ generatedTest M68k "factorial" 11
                , generatedTest M68k "get_put_char" 12
                , generatedTest M68k "hello" 1
                , generatedTest M68k "logical_not" 2
                ]
            ]
        , testGroup
            "VLIW-IV"
            [ testGroup
                "Translator"
                [ goldenTranslate VliwIv "test/golden/vliw-iv/count.s"
                , goldenTranslate VliwIv "test/golden/vliw-iv/factorial.s"
                , goldenTranslate VliwIv "test/golden/vliw-iv/hello.s"
                , goldenTranslate VliwIv "test/golden/vliw-iv/all.s"
                , goldenTranslate VliwIv "test/golden/vliw-iv/lui_addi.s"
                , goldenTranslate VliwIv "test/golden/vliw-iv/imm_sign_extend.s"
                ]
            , Wrench.Isa.VliwIv.Test.tests
            , testGroup
                "Simulator"
                [ goldenSimulate VliwIv "test/golden/vliw-iv/all.s" "test/golden/vliw-iv/all.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/count.s" "test/golden/vliw-iv/count.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/get_put_char.s" "test/golden/vliw-iv/get_put_char_87.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/get_put_char.s" "test/golden/vliw-iv/get_put_char_abcd.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/get_put_char.s" "test/golden/vliw-iv/get_put_char_null.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/get_put_char.s" "test/golden/vliw-iv/get_put_char_nothing.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/bge_bgeu.s" "test/golden/vliw-iv/bge_bgeu.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/lui_addi.s" "test/golden/vliw-iv/lui_addi.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/imm_sign_extend.s" "test/golden/vliw-iv/imm_sign_extend.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/sb.s" "test/golden/vliw-iv/sb.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/hello.s" "test/golden/vliw-iv/hello.yaml"
                , goldenSimulate VliwIv "test/golden/vliw-iv/halt.s" "test/golden/vliw-iv/halt.yaml"
                , testGroup
                    "Factorial"
                    [ goldenSimulate VliwIv "test/golden/vliw-iv/factorial.s" "test/golden/vliw-iv/factorial_input_5.yaml"
                    , goldenSimulateFail
                        VliwIv
                        "test/golden/vliw-iv/factorial.s"
                        "test/golden/vliw-iv/factorial_input_5_fail_assert.yaml"
                    , goldenSimulate VliwIv "test/golden/vliw-iv/factorial.s" "test/golden/vliw-iv/factorial_input_7.yaml"
                    ]
                , testGroup
                    "Factorial Rec"
                    [ goldenSimulate
                        VliwIv
                        "test/golden/vliw-iv/factorial_rec.s"
                        "test/golden/vliw-iv/factorial_rec_input_5.yaml"
                    ]
                , testGroup
                    "Generated tests"
                    [ generatedTest VliwIv "factorial" 11
                    , generatedTest' VliwIv "factorial_rec" "factorial" 11
                    , generatedTest VliwIv "get_put_char" 12
                    , generatedTest VliwIv "hello" 1
                    , generatedTest VliwIv "logical_not" 2
                    ]
                ]
            ]
        , testGroup
            "Wasm32"
            [ Wrench.Isa.Wasm32.Test.tests
            , testGroup
                "Translator"
                [ goldenTranslate Wasm32 "test/golden/wasm32/arithmetic.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/bitwise.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/signed_vs_unsigned.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/loop.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/break_continue.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/if_else.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/sum.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/factorial.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/divmod.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/hello.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/get-put-char.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/nested_scopes.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/locals.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/stack_root.s"
                , goldenTranslate Wasm32 "test/golden/wasm32/frames.s"
                ]
            , testGroup
                "Simulator"
                [ goldenSimulate Wasm32 "test/golden/wasm32/arithmetic.s" "test/golden/wasm32/arithmetic.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/bitwise.s" "test/golden/wasm32/bitwise.yaml"
                , goldenSimulate
                    Wasm32
                    "test/golden/wasm32/signed_vs_unsigned.s"
                    "test/golden/wasm32/signed_vs_unsigned.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/loop.s" "test/golden/wasm32/loop.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/break_continue.s" "test/golden/wasm32/break_continue.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/if_else.s" "test/golden/wasm32/if_else.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/sum.s" "test/golden/wasm32/sum.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/factorial.s" "test/golden/wasm32/factorial.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/divmod.s" "test/golden/wasm32/divmod.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/hello.s" "test/golden/wasm32/hello.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/get-put-char.s" "test/golden/wasm32/get-put-char-65.yaml"
                , goldenSimulate
                    Wasm32
                    "test/golden/wasm32/get-put-char.s"
                    "test/golden/wasm32/get-put-char-88.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/nested_scopes.s" "test/golden/wasm32/nested_scopes.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/locals.s" "test/golden/wasm32/locals.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/stack_root.s" "test/golden/wasm32/stack_root.yaml"
                , goldenSimulate Wasm32 "test/golden/wasm32/frames.s" "test/golden/wasm32/frames.yaml"
                ]
            ]
        ]

spaceTests :: TestTree
spaceTests =
    testGroup
        ".space"
        [ testCase "fills exactly the requested bytes and advances labels across sections" $ do
            let src =
                    toString $
                        unlines
                            [ ".org 2"
                            , "scratch: .space 2 ; leave memory untouched"
                            , "empty: .space 0"
                            , "buffer: .space 0x2, 0xFF"
                            , "last: .space 1, -128"
                            , "zero: .space 1, 0"
                            , ".data"
                            , "ptr: .word buffer, ptr"
                            ]
            case translateData src of
                Left err -> assertFailure (toString err)
                Right TranslatorResult{dump, dumpStats} -> do
                    traverse (fmap snd . readByte dump) [0 .. 7] @?= Right [0, 1, 2, 3, 255, 255, 128, 0]
                    traverse (fmap snd . readWord dump) [8, 12] @?= Right [4, 8]
                    dsDataSectionsBytes dumpStats @?= 14
        , testCase "accepts a character or an escape as the fill byte" $
            case translateData "pad: .space 2, '_'\nlines: .space 3, '\\n'" of
                Left err -> assertFailure (toString err)
                Right TranslatorResult{dump} ->
                    traverse (fmap snd . readByte dump) [0 .. 4] @?= Right [95, 95, 10, 10, 10]
        , testCase "rejects a string or a character wider than a byte" $ do
            rejected "buf: .space 4, 'ab'" ["data.s:2:18"]
            rejected "buf: .space 4, '\\x100'" ["character doesn't fit a byte"]
        , testCase "reports the size at its source position" $
            for_ ["-1", "0x80000000"] $ \n ->
                rejected ("buf: .space " <> n) ["data.s:2:13", "expected 0..2147483647"]
        , testCase "reports the fill at its source position" $
            for_ ["-129", "256"] $ \n ->
                rejected ("buf: .space 4, " <> n) ["data.s:2:16", "expected -128..255"]
        , testCase "requires a size and exactly one fill after a comma" $ do
            rejected "buf: .space " ["data.s:2:13"]
            rejected "buf: .space 4," ["data.s:2:15"]
            rejected "buf: .space 4, 0, 0" ["data.s:2:17"]
        , testCase "rejects a buffer one byte past the end of memory" $
            rejected ".org 4\nbuf: .space 13" ["it needs 17 bytes", "memory_size is 16 bytes"]
        , testCase "rejects a layout past the word range before resolving labels" $ do
            rejected "buf: .space 0x7FFFFFFF\nend: .byte 0\n.text\n_start: j _start" ["does not fit in memory"]
            rejected ".org 0x80000000\nx: .byte 1\n.text\n_start: j _start" ["does not fit in memory"]
        , testCase "rejects a negative .org" $
            rejected ".org -4\nbuf: .space 13" ["data.s:2:6", "expected 0.."]
        , testCase "rejects a buffer overlapping the next section" $
            rejected "buf: .space 8\n.data\n.org 7\nx: .byte 1" ["sections overlap"]
        ]
    where
        translateData src = translate @RiscIv.RiscIvIsa @Int32 [] 16 [0 .. 15] "data.s" (".data\n" <> src <> "\n")
        rejected src expected = case translateData src of
            Right _ -> assertFailure $ "unexpectedly accepted " <> src
            Left err -> for_ expected $ \msg -> assertBool (toString err) (msg `isInfixOf` err)

isaPath :: (IsString a) => Isa -> a
isaPath isa = case isa of
    RiscIv -> "risc-iv-32"
    F32a -> "f32a"
    Acc32 -> "acc32"
    M68k -> "m68k"
    VliwIv -> "vliw-iv"
    Wasm32 -> "wasm32"

generatedTest' :: Isa -> String -> String -> Int -> TestTree
generatedTest' isa sname vname n = testGroup sname testCases
    where
        testCases =
            [ goldenSimulate
                isa
                ("test/golden/" <> isaPath isa <> "/" <> sname <> ".s")
                ("test/golden/generated/" <> vname <> "/" <> show i <> ".yaml")
            | i <- [1 .. n]
            ]

generatedTest :: Isa -> String -> Int -> TestTree
generatedTest isa name = generatedTest' isa name name

forceTranslation :: (ByteSize isa, Show isa) => Either Text (TranslatorResult (Mem isa Int32) Int32) -> Int
forceTranslation (Right (TranslatorResult dump labels _stats)) =
    T.length $ prettyDump True show labels $ dumpCells dump
forceTranslation (Left err) = T.length err

goldenConfig :: FilePath -> TestTree
goldenConfig fn =
    goldenVsString (fn2name fn) (fn <> ".result") $ do
        conf <- either pShowNoColor pShowNoColor <$> readConfig fn
        return $ encodeUtf8 (conf <> "\n")

fn2name :: FilePath -> String
fn2name fn =
    toString
        $ toTitle
        $ replace "_" " "
        $ replace "-" " "
        $ toText
        $ dropExtension
        $ takeFileName fn

goldenTranslate :: Isa -> FilePath -> TestTree
goldenTranslate RiscIv fn = goldenTranslate' @RiscIv.RiscIvIsa RiscIv [] fn
goldenTranslate F32a fn = goldenTranslate' @F32a.F32aIsa F32a [] fn
goldenTranslate Acc32 fn = goldenTranslate' @Acc32.Acc32Isa Acc32 [] fn
goldenTranslate M68k fn = goldenTranslate' @M68k.M68kIsa M68k [] fn
goldenTranslate VliwIv fn = goldenTranslate' @VliwIv.VliwIvIsa VliwIv [] fn
goldenTranslate Wasm32 fn = goldenTranslate' @Wasm32.Wasm32Isa Wasm32 [resolveLocalNames] fn

goldenTranslate' ::
    forall (isa :: Type -> Type -> Type).
    ( ByteSize (isa Int32 (Ref Int32))
    , ByteSize (isa Int32 Int32)
    , DerefMnemonic (isa Int32) Int32
    , MnemonicParser (isa Int32 (Ref Int32))
    , Show (isa Int32 Int32)
    ) =>
    Isa
    -> [Preprocessor]
    -> FilePath
    -> TestTree
goldenTranslate' isa preprocessors fn =
    goldenVsString (fn2name fn) (fn <> "." <> isaPath isa <> ".result") $ do
        src <- decodeUtf8 <$> readFileBS fn
        case translate @isa @Int32 preprocessors 1000 (repeat 0) fn src of
            Right (TranslatorResult dump labels _stats) ->
                let addrShow = hexAddr (hexAddrWidth (memorySize dump))
                 in return
                        $ encodeUtf8
                        $ T.intercalate
                            "\n---\n"
                            [prettyLabels addrShow labels, prettyDump True addrShow labels $ dumpCells dump, ""]
            Left err ->
                error $ "Translation failed: " <> show err

goldenSimulate :: Isa -> FilePath -> FilePath -> TestTree
goldenSimulate = goldenSimulate' False

goldenSimulateFail :: Isa -> FilePath -> FilePath -> TestTree
goldenSimulateFail = goldenSimulate' True

goldenSimulate' :: Bool -> Isa -> FilePath -> FilePath -> TestTree
goldenSimulate' shouldFail isa =
    case isa of
        RiscIv -> goldenSimulateInner (wrench @(RiscIvSt Int32) []) ".risc-iv-32.result" shouldFail
        F32a -> goldenSimulateInner (wrench @(F32aSt Int32) []) ".f32a.result" shouldFail
        Acc32 -> goldenSimulateInner (wrench @(Acc32St Int32) []) ".acc32.result" shouldFail
        M68k -> goldenSimulateInner (wrench @(M68kSt Int32) []) ".m68k.result" shouldFail
        VliwIv -> goldenSimulateInner (wrench @(VliwIvSt Int32) []) ".vliw-iv.result" shouldFail
        Wasm32 -> goldenSimulateInner (wrench @(Wasm32St Int32) [resolveLocalNames]) ".wasm32.result" shouldFail
    where
        goldenSimulateInner wrench' ext shouldFail' fn confFn =
            let testName = "Test case: " <> fn2name confFn
                goldenPath = dropExtension confFn <> ext
                action = do
                    src <- decodeUtf8 <$> readFileBS fn
                    conf <- either (error . toText) id <$> readConfig confFn
                    return $ wrench' def{input = fn} conf src
                stringAction = do
                    result <- action
                    return $ encodeUtf8 $ case result of
                        Right Result{rTrace, rWarnings} -> T.concat ["warning: " <> w <> "\n" | w <- rWarnings] <> rTrace
                        Left e -> "error: " <> e
             in testGroup
                    testName
                    [ testCase "Check simulation report" $ do
                        result <- action
                        assertBool "Simulation report received" $ isRight result
                        case result of
                            Right Result{rSuccess}
                                | shouldFail' -> assertBool "Simulation report success" $ not rSuccess
                                | otherwise -> assertBool "Simulation report success" rSuccess
                            Left _ -> return ()
                    , goldenVsString "golden check" goldenPath stringAction
                    ]
