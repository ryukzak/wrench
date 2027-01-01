module Wrench.Isa.VliwIv.Test (tests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Default
import Data.List (isInfixOf)
import Data.List qualified as List
import Data.Text qualified as T
import Relude
import Relude.Extra
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Text.Megaparsec (parse)
import Text.Megaparsec.Error (errorBundlePretty)
import Wrench.Config (Config, parseConfig)
import Wrench.Isa.VliwIv
import Wrench.Machine.Memory
import Wrench.Machine.Types
import Wrench.Report (renderIsaView)
import Wrench.Translator.Parser.Types (MnemonicParser (..))
import Wrench.Translator.Types (DerefMnemonic (..), Ref (..))

tests :: TestTree
tests =
    testGroup
        "ISA"
        [ timingTests
        , testCase "An error in the bundle of halt is the outcome, not the halt" $ do
            let st = simulate "/ / lw t0, 0(t3) / halt" (withRegs [(T3, 5000)])
             in fmap (("out of memory" `isInfixOf`) . toString) (leftToMaybe (evalState instructionFetch st)) @?= Just True
        , testCase "Bundle with single ALU operation: Addi" $ do
            let VliwIvSt{regs} =
                    simulate
                        "addi a1, a0, 3 / nop / nop / nop"
                        (withRegs [(A0, 5)])
             in (regs !? A1) @?= Just 8
        , testCase "Bundle with two ALU operations: Add and Sub" $ do
            let VliwIvSt{regs} =
                    simulate
                        "add a2, a0, a1 / sub a3, a0, a1 / nop / nop"
                        (withRegs [(A0, 10), (A1, 3)])
             in do
                    (regs !? A2) @?= Just 13
                    (regs !? A3) @?= Just 7
        , testCase "Shift operations: Sll" $ do
            let VliwIvSt{regs} =
                    simulate
                        "sll a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 3), (A1, 2)])
             in (regs !? A2) @?= Just 12 -- 3 << 2 = 12
        , -- The docs promise "the number of bits specified in the lower 5 bits of the
          -- second source register", and without the mask a count outside 0..31 took
          -- `shiftL` out of range and aborted the simulator with `arithmetic overflow`.
          testCase "Sll masks the shift amount to 5 bits" $ do
            let VliwIvSt{regs} =
                    simulate
                        "sll a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 1), (A1, 33)])
             in (regs !? A2) @?= Just 2
        , testCase "Sll with a negative shift amount masks to 31" $ do
            let VliwIvSt{regs} =
                    simulate
                        "sll a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 1), (A1, -1)])
             in (regs !? A2) @?= Just (-2147483648)
        , testCase "Srl masks the shift amount too" $ do
            let VliwIvSt{regs} =
                    simulate
                        "srl a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 16), (A1, 33)])
             in (regs !? A2) @?= Just 8
        , testCase "Sra masks the shift amount too" $ do
            let VliwIvSt{regs} =
                    simulate
                        "sra a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, -16), (A1, -1)])
             in (regs !? A2) @?= Just (-1)
        , testCase "Srl: unsigned right shift" $ do
            let VliwIvSt{regs} =
                    simulate
                        "srl a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, -16), (A1, 2)])
             in (regs !? A2) @?= Just 1073741820
        , testCase "Sra: arithmetic right shift" $ do
            let VliwIvSt{regs} =
                    simulate
                        "sra a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, -16), (A1, 2)])
             in (regs !? A2) @?= Just (-4)
        , testCase "Memory operations: Lw" $ do
            let st1 = withRegs [(A0, 0)]
                mem1 = either error id $ do
                    m1 <- writeByte (mem st1) 20 0x12
                    m2 <- writeByte m1 21 0x34
                    m3 <- writeByte m2 22 0x56
                    writeByte m3 23 0x78
                VliwIvSt{regs} = simulate "nop / nop / lw a1, 20(a0) / nop" st1{mem = mem1}
             in (regs !? A1) @?= Just 0x78563412
        , testCase "Memory operations: Sw" $ do
            let VliwIvSt{mem} =
                    simulate
                        "nop / nop / sw a1, 20(a0) / nop"
                        (withRegs [(A0, 0), (A1, -559038737)]) -- 0xDEADBEEF as Int32
            case readWord mem 20 of
                Right (_, w) -> w @?= -559038737
                Left err -> assertFailure $ "Memory read failed: " <> toString err
        , testCase "Memory operations: Sb" $ do
            let VliwIvSt{mem} =
                    simulate
                        "nop / nop / sb a1, 20(a0) / nop"
                        (withRegs [(A0, 0), (A1, 0x12345678)])
            case readByte mem 20 of
                Right (_, b) -> b @?= 0x78
                Left err -> assertFailure $ "Memory read failed: " <> toString err
        , testCase "Memory operations: Lb (positive byte)" $ do
            let st1 = withRegs [(A0, 0)]
                mem1 = either error id $ do
                    writeByte (mem st1) 20 0x41
                VliwIvSt{regs} = simulate "nop / nop / lb a1, 20(a0) / nop" st1{mem = mem1}
             in (regs !? A1) @?= Just 0x41
        , testCase "Memory operations: Lb (sign extension for negative byte)" $ do
            let st1 = withRegs [(A0, 0)]
                mem1 = either error id $ do
                    writeByte (mem st1) 20 0x80
                VliwIvSt{regs} = simulate "nop / nop / lb a1, 20(a0) / nop" st1{mem = mem1}
             in (regs !? A1) @?= Just (-128)
        , testCase "Memory operations: Lb with offset (sign extension from 0xFF)" $ do
            let st1 = withRegs [(A0, 0)]
                mem1 = either error id $ do
                    writeByte (mem st1) 25 0xFF
                VliwIvSt{regs} = simulate "nop / nop / lb a1, 25(a0) / nop" st1{mem = mem1}
             in (regs !? A1) @?= Just (-1)
        , testCase "Control flow: J (jump)" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / j 100"
                        st0
             in pc @?= 100
        , testCase "Control flow: Jal (jump and link)" $ do
            let VliwIvSt{ctrl = Ctrl{pc}, regs} =
                    simulate
                        "nop / nop / nop / jal ra, 100"
                        st0{ctrl = (ctrl st0){pc = 50}}
             in do
                    pc @?= 150
                    (regs !? Ra) @?= Just 64 -- 50 + 14 (bundle size)
        , testCase "Control flow: Jalr (jump and link register)" $ do
            let VliwIvSt{ctrl = Ctrl{pc}, regs} =
                    simulate
                        "nop / nop / nop / jalr ra, a0, 4"
                        (withRegs [(A0, 200)]){ctrl = (ctrl st0){pc = 50}}
             in do
                    pc @?= 204
                    (regs !? Ra) @?= Just 64 -- 50 + 14 (bundle size)
        , testCase "Control flow: Beqz (branch if equal to zero) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / beqz a0, 50"
                        (withRegs [(A0, 0)])
             in pc @?= 50
        , testCase "Control flow: Beqz - not taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / beqz a0, 50"
                        (withRegs [(A0, 5)])
             in pc @?= 14 -- Advanced by bundle size
        , testCase "Control flow: Bnez (branch if not equal to zero) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / bnez a0, 50"
                        (withRegs [(A0, 5)])
             in pc @?= 50
        , testCase "Control flow: Blt (branch if less than) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / blt a0, a1, 50"
                        (withRegs [(A0, 5), (A1, 10)])
             in pc @?= 50
        , testCase "Control flow: Blt - not taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / blt a0, a1, 50"
                        (withRegs [(A0, 10), (A1, 5)])
             in pc @?= 14
        , testCase "Control flow: Bge (branch if greater than or equal) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / bge a0, a1, 50"
                        (withRegs [(A0, 10), (A1, 10)])
             in pc @?= 50
        , testCase "Control flow: Bltu (branch if less than, unsigned) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / bltu a0, a1, 50"
                        (withRegs [(A0, 5), (A1, -1)])
             in pc @?= 50
        , testCase "Control flow: Bgeu (branch if greater than or equal, unsigned) - taken" $ do
            let VliwIvSt{ctrl = Ctrl{pc}} =
                    simulate
                        "nop / nop / nop / bgeu a0, a1, 50"
                        (withRegs [(A0, -1), (A1, 5)])
             in pc @?= 50
        , testCase "Control flow: Halt" $ do
            let VliwIvSt{ctrl = Ctrl{stopped}} =
                    simulate
                        "nop / nop / nop / halt"
                        st0
             in stopped @?= True
        , testCase "Logical operations: And and Or" $ do
            let VliwIvSt{regs} =
                    simulate
                        "and a2, a0, a1 / or a3, a0, a1 / nop / nop"
                        (withRegs [(A0, 0xFF00), (A1, 0x0FF0)])
             in do
                    (regs !? A2) @?= Just 0x0F00
                    (regs !? A3) @?= Just 0xFFF0
        , testCase "Logical operations: Xor" $ do
            let VliwIvSt{regs} =
                    simulate
                        "xor a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 0xFF00), (A1, 0x0FF0)])
             in (regs !? A2) @?= Just 0xF0F0
        , testCase "Arithmetic operations: Mul and Div" $ do
            let VliwIvSt{regs} =
                    simulate
                        "mul a2, a0, a1 / div a3, a0, a1 / nop / nop"
                        (withRegs [(A0, 6), (A1, 3)])
             in do
                    (regs !? A2) @?= Just 18
                    (regs !? A3) @?= Just 2
        , testCase "Arithmetic operations: Rem (remainder)" $ do
            let VliwIvSt{regs} =
                    simulate
                        "rem a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 17), (A1, 5)])
             in (regs !? A2) @?= Just 2
        , testCase "Div rounds toward zero, rem keeps the sign of the dividend: -7 / 2" $ do
            let VliwIvSt{regs} =
                    simulate
                        "div a2, a0, a1 / rem a3, a0, a1 / nop / nop"
                        (withRegs [(A0, -7), (A1, 2)])
             in do
                    (regs !? A2) @?= Just (-3)
                    (regs !? A3) @?= Just (-1)
        , testCase "Div and rem by zero: 42 / 0 = -1, 42 % 0 = 42" $ do
            let VliwIvSt{regs} =
                    simulate
                        "div a2, a0, a1 / rem a3, a0, a1 / nop / nop"
                        (withRegs [(A0, 42), (A1, 0)])
             in do
                    (regs !? A2) @?= Just (-1)
                    (regs !? A3) @?= Just 42
        , testCase "Div and rem overflow: minBound / -1 = minBound, minBound % -1 = 0" $ do
            let VliwIvSt{regs} =
                    simulate
                        "div a2, a0, a1 / rem a3, a0, a1 / nop / nop"
                        (withRegs [(A0, minBound), (A1, -1)])
             in do
                    (regs !? A2) @?= Just minBound
                    (regs !? A3) @?= Just 0
        , testCase "Div by -1: 6 / -1 = -6" $ do
            let VliwIvSt{regs} =
                    simulate
                        "div a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 6), (A1, -1)])
             in (regs !? A2) @?= Just (-6)
        , testCase "Mulh: high-order multiplication result" $ do
            let VliwIvSt{regs} =
                    simulate
                        "mulh a2, a0, a1 / nop / nop / nop"
                        (withRegs [(A0, 0x10000000), (A1, 0x10)])
             in (regs !? A2) @?= Just 1
        , testCase "Slti: set less than immediate" $ do
            let VliwIvSt{regs} =
                    simulate
                        "slti a1, a0, 10 / slti a2, a0, 3 / nop / nop"
                        (withRegs [(A0, 5)])
             in do
                    (regs !? A1) @?= Just 1 -- 5 < 10
                    (regs !? A2) @?= Just 0 -- 5 >= 3
        , testCase "Lui: load upper immediate" $ do
            let VliwIvSt{regs} =
                    simulate
                        "lui a0, 0xABCDE / nop / nop / nop"
                        st0
             in (regs !? A0) @?= Just (-1412571136) -- 0xABCDE000 as Int32
        , testCase "Mv: move register" $ do
            let VliwIvSt{regs} =
                    simulate
                        "mv a1, a0 / nop / nop / nop"
                        (withRegs [(A0, 42)])
             in (regs !? A1) @?= Just 42
        , testCase "Translator: parsing various instructions" $ do
            translate "addi a1, a0, 3 / nop / nop / nop" @?= True
            translate "nop / nop / lw a1, 20(a0) / j 100" @?= True
            translate "add a2, a0, a1 / sub a3, a0, a1 / sw a1, 0(a0) / halt" @?= True
        , testCase "Translator: blank slots (single space) are equivalent to nop" $ do
            translate "addi a1, a0, 3 /  /  /  " @?= True
            translate " /  / lw a1, 20(a0) / j 100" @?= True
            translate "add a2, a0, a1 / sub a3, a0, a1 / sw a1, 0(a0) / halt" @?= True
        , testCase "Blank slot behaves exactly like an explicit nop" $ do
            let VliwIvSt{regs = regsBlank} =
                    simulate
                        "addi a1, a0, 3 /  /  /  "
                        (withRegs [(A0, 5)])
                VliwIvSt{regs = regsNop} =
                    simulate
                        "addi a1, a0, 3 / nop / nop / nop"
                        (withRegs [(A0, 5)])
             in regsBlank @?= regsNop
        , testGroup
            "Operand fields"
            -- A slot is 24 or 32 bits with the opcode and registers already spent, so
            -- every immediate and displacement is narrower than the machine word. One
            -- that does not fit used to be reduced to the low bits of its field and
            -- sign-extended, with nothing reported.
            [ testCase "widest ALU immediate that fits" $ do
                accepted "addi a0, zero, 65535 / nop / nop / nop"
            , testCase "ALU immediate above the 17-bit field" $ do
                rejected "addi a0, zero, 65536 / nop / nop / nop" "-65536..65535"
            , testCase "ALU immediate that used to truncate to -1" $ do
                rejected "addi a0, zero, 0x1FFFF / nop / nop / nop" "-65536..65535"
            , testCase "slti carries the same field" $ do
                rejected "slti a0, zero, -65537 / nop / nop / nop" "-65536..65535"
            , testCase "widest lui immediate that fits" $ do
                accepted "lui a0, 0xfffff / nop / nop / nop"
            , testCase "lui immediate above the usable field" $ do
                rejected "lui a0, 0x100000 / nop / nop / nop" "0..1048575"
            , testCase "lui is unsigned, so a negative immediate is rejected" $ do
                rejected "lui a0, -1 / nop / nop / nop" "0..1048575"
            , testCase "widest memory offset that fits" $ do
                accepted "nop / nop / lw a1, 1023(a0) / nop"
            , testCase "memory offset that used to truncate to 0" $ do
                rejected "nop / nop / lw a1, 0x800(a0) / nop" "-1024..1023"
            , testCase "store offset below the field" $ do
                rejected "nop / nop / sw a1, -1025(a0) / nop" "-1024..1023"
            , testCase "widest branch displacement that fits" $ do
                accepted "nop / nop / nop / beq a0, a1, 511"
            , testCase "branch displacement that used to truncate to 1" $ do
                rejected "nop / nop / nop / beq a0, a1, 0x401" "-512..511"
            , testCase "jalr shares the narrow branch field" $ do
                accepted "nop / nop / nop / jalr zero, a0, 511"
            , testCase "jalr immediate above its field" $ do
                rejected "nop / nop / nop / jalr zero, a0, 512" "-512..511"
            , testCase "beqz and jal share a wider displacement" $ do
                accepted "nop / nop / nop / jal a0, 16383"
            , testCase "beqz displacement above its field" $ do
                rejected "nop / nop / nop / beqz a0, 16384" "-16384..16383"
            , testCase "j has the widest displacement of the three" $ do
                accepted "nop / nop / nop / j 524287"
            , testCase "j displacement above its field" $ do
                rejected "nop / nop / nop / j 524288" "-524288..524287"
            , testCase "a constant is an address, the same as a label" $ do
                let resolved :: String -> Either String String
                    resolved code = case parse mnemonic "-" (code <> "\n") of
                        Left err -> Left (errorBundlePretty err)
                        Right (m :: VliwIvIsa Int32 (Ref Int32)) ->
                            Right $ show $ derefMnemonic (\case "target" -> Just 108; _ -> Nothing) (100 :: Int32) m
                resolved "nop / nop / nop / beq a0, a1, 108" @?= resolved "nop / nop / nop / beq a0, a1, target"
                resolved "nop / nop / nop / j 108" @?= resolved "nop / nop / nop / j target"
            , testCase "rejection names the position, the mnemonic, the field and the range" $ do
                outcome <- fieldOutcome "nop / nop / nop / beq a0, a1, 1025"
                case outcome of
                    Right m -> assertFailure $ "should be rejected, got: " <> show m
                    Left err -> do
                        assertBool ("source position in: " <> err) $ "1:" `isInfixOf` err
                        assertBool ("mnemonic in: " <> err) $ "beq" `isInfixOf` err
                        assertBool ("field in: " <> err) $ "CTRL disp" `isInfixOf` err
                        assertBool ("displacement in: " <> err) $ "1025" `isInfixOf` err
                        assertBool ("range in: " <> err) $ "-512..511" `isInfixOf` err
            , testCase "the memory offset is reported under the operand, while parsing" $ do
                outcome <- fieldOutcome "nop / nop / lw a1, 0x800(a0) / nop"
                case outcome of
                    Right m -> assertFailure $ "should be rejected, got: " <> show m
                    Left err -> do
                        assertBool ("field width in: " <> err) $ "11-bit" `isInfixOf` err
                        assertBool ("carrier in: " <> err) $ "14 byte bundle" `isInfixOf` err
                        assertBool ("range in: " <> err) $ "-1024..1023" `isInfixOf` err
            ]
        ]

-- | Parse one bundle and resolve its operands, which is where the field guards
-- live. A guard that fires calls 'error', so it lands in 'Left' here; the
-- memory offset is checked while parsing, so it lands in 'Left' too.
fieldOutcome :: String -> IO (Either String (VliwIvIsa Int32 Int32))
fieldOutcome code =
    case parse mnemonic "-" (code <> "\n") of
        Left err -> return $ Left (errorBundlePretty err)
        Right (m :: VliwIvIsa Int32 (Ref Int32)) -> do
            -- Walking @show@ forces every resolved operand, the same way
            -- 'Wrench.Translator.Types.derefSection' does.
            let m' = derefMnemonic (const (Just 0)) 0 m
            outcome <- try @ErrorCall $ evaluate $ length (show m' :: String)
            return $ case outcome of
                Left (ErrorCallWithLocation msg _location) -> Left msg
                Right _ -> Right m'

accepted :: String -> IO ()
accepted code = do
    outcome <- fieldOutcome code
    case outcome of
        Right _ -> return ()
        Left err -> assertFailure $ code <> " should be accepted, got: " <> err

rejected :: String -> String -> IO ()
rejected code range = do
    outcome <- fieldOutcome code
    case outcome of
        Right m -> assertFailure $ code <> " should be rejected, got: " <> show m
        Left err -> assertBool ("expected range " <> range <> " in: " <> err) $ range `isInfixOf` err

-- Test helper: Initial state for most tests
st0 :: VliwIvSt Int32
st0 = initialState def

initialState :: Config -> VliwIvSt Int32
initialState conf = initState conf 0 (mkIoMem def (Mem 1000 def)) (mkStdGen 0)

withRegs :: [(Register, Int32)] -> VliwIvSt Int32
withRegs pairs = st0{regs = fromList pairs}

translate :: String -> Bool
translate code =
    case parse mnemonic "-" (code <> "\n") of
        Left _ -> False
        Right (_ :: VliwIvIsa Int32 (Ref Int32)) -> True

simulate ::
    String
    -> VliwIvSt Int32
    -> VliwIvSt Int32
simulate code st =
    let instr =
            either
                (error . toText . errorBundlePretty)
                (derefMnemonic (error "labels not defined") def)
                (parse mnemonic "-" (code <> "\n"))
     in execState (instructionExecute (programCounter st) instr) st

timingTests :: TestTree
timingTests =
    testGroup
        "Multi-cycle execution"
        [ testCase "control sees both ALU writes after the seeded shuffle" $
            forM_ [0 .. 31] $ \seed -> do
                let s = timed{randomGen = mkStdGen seed}
                    done = step "addi a0, zero, 7 / addi a1, zero, 7 / / beq a0, a1, 42" s
                programCounter done @?= 42
        , testCase "an empty vliw section leaves every operation single-cycle" $ do
            let s = step "mul a2, a0, a1 / div a3, a0, a1 / / halt" (configured "{}")
            map (reg s) [A2, A3] @?= [72, 8]
            isHalted s @?= True
        , testCase "pending counts down across both ALUs in completion order" $ do
            let pending st = renderIsaView mempty st "vliw:pending"
                s1 = step "div a2, a0, a1 / mul a3, a0, a1 / /" timed
                s2 = step "div a4, a0, a1 / / /" s1
            pending timed @?= Right "-"
            pending s1 @?= Right "a3:1, a2:7"
            pending s2 @?= Right "a2:6, a4:7"
            pending (waitFor 6 s2) @?= Right "a4:1"
            pending (waitFor 7 s2) @?= Right "-"
        , testCase "an interval alone keeps the default latency" $ do
            let s = step "div a2, a0, a1 / / /" (configured "{initiation_interval: {div: 2}}")
            reg s A2 @?= 8
            rejects "busy for div until cycle 2" "div a3, a0, a1 / / /" s
        , testCase "dividers accept new work and retire results independently" $ do
            let initial = configured "{latency: {div: 4}, initiation_interval: {div: 2}}"
                s1 = step "div a2, a0, a1 / / /" initial
                s2 = step "/ div a3, a0, a0 / /" s1
                s3 = step "div a4, a1, a1 / / /" s2
                s4 = step "/ div a5, a0, zero / /" s3
                values s = map (reg s) [A2, A3, A4, A5]
            rejects "ALU1 busy for div until cycle 2" "div a4, a0, a1 / / /" s1
            rejects "ALU2 busy for div until cycle 3" "/ div a5, a0, a1 / /" s2
            rejects "a3 pending from ALU2 div until cycle 5" "div a6, a3, a0 / / /" s4
            values s4 @?= [8, 0, 0, 0]
            values (waitFor 1 s4) @?= [8, 1, 0, 0]
            values (waitFor 2 s4) @?= [8, 1, 1, 0]
            values (waitFor 3 s4) @?= [8, 1, 1, -1]
        , testCase "a free slot can overwrite a source, writeback uses the original operands" $ do
            let s1 = step "/ mul a0, a0, a1 / /" timed
                s2 = step "addi a1, zero, 9 / / /" s1
                s3 = step "/ add a2, a0, a1 / /" s2
            reg s1 A0 @?= 24
            reg s2 A0 @?= 72
            reg s3 A2 @?= 81
            programCounter s3 @?= 42
        , testCase "a busy ALU rejects work even without a register dependency" $
            rejects "ALU2 busy for add until cycle 2" "/ add a5, a0, a1 / /" (step "/ mul a2, a0, a1 / /" timed)
        , testCase "zero discards the result but the unit stays occupied" $ do
            let s = step "mul zero, a0, a1 / / /" timed
            rejects "ALU1 busy" "mv a2, a0 / / /" s
            reg (step "/ addi a2, zero, 1 / /" s) A2 @?= 1
        , testCase "memory and control slots progress during a multiplication" $ do
            let s = step "mul a2, a0, a1 / / /" timed
                done = step "/ / sw a1, 0(a0) / jalr ra, a0, 46" s
            programCounter done @?= 70
            reg done Ra @?= 28
            reg done A2 @?= 72
            reg (step "/ / lw a3, 0(a0) /" done) A3 @?= 3
        , testCase "a pending destination blocks every slot, including stores and link registers" $ do
            let s = step "mul a2, a0, a1 / / /" timed
            forM_
                [ "/ add a3, a2, a0 / /"
                , "/ mv a2, a0 / /"
                , "/ / sw a2, 0(a0) /"
                , "/ / sb a0, 0(a2) /"
                , "/ / lw a2, 0(a0) /"
                , "/ / lb a3, 0(a2) /"
                , "/ / / bne a0, a2, 28"
                , "/ / / beqz a2, 28"
                , "/ / / jal a2, 28"
                , "/ / / jalr a2, a0, 0"
                , "/ / / jalr a0, a2, 0"
                ]
                $ \bundle -> rejects "a2 pending from ALU1 mul until cycle 2" bundle s
        , testCase "invalid bundles cannot consume input or execute a sibling slot" $ do
            let io = (mem timed){mIoStreams = fromList [(24, ([77], []))]}
                s = step "/ mul a2, a0, a1 / /" timed{mem = io}
                failed = simulate "addi a4, zero, 9 / mv a3, a0 / lw a5, 0(a0) / halt" s
            ioStreams failed @?= ioStreams s
            regs failed @?= regs s
            vliwLoad failed @?= vliwLoad s
            randomGen failed @?= randomGen s
            ctrl failed @?= ctrl s
            assertBool "expected a timing fault" (isJust $ internalError failed)
        , testCase "same-bundle conflicts with a delayed destination are independent of seed" $
            forM_ [0 .. 10] $ \seed ->
                forM_
                    [ "mul a2, a0, a1 / mv a4, a2 / /"
                    , "mv a2, a0 / mul a2, a0, a1 / /"
                    , "mul a2, a0, a1 / / sw a2, 0(a0) /"
                    , "mul a2, a0, a1 / / / beqz a2, 0"
                    ]
                    $ \bundle ->
                        rejects "a2 used in the same bundle" bundle timed{randomGen = mkStdGen seed}
        , testCase "the default interval occupies the unit for the full latency" $ do
            let s = step "/ div a2, a0, a1 / /" (configured "{latency: {div: 8}}")
            rejects "ALU2 busy for div until cycle 8" "/ div a3, a0, a1 / /" (waitFor 6 s)
            reg (step "/ div a3, a2, a1 / /" (waitFor 7 s)) A2 @?= 8
        , testCase "pipelined divisions retire separately in cycles 8, 9 and 10" $ do
            let s1 = step "/ div a2, a0, a1 / /" timed
                s2 = step "/ div a3, a0, a0 / /" s1
                s3 = step "/ div a4, a0, zero / /" s2
                s7 = waitFor 4 s3
                s8 = step "/ / /" s7
                s9 = step "mv a5, a2 / / /" s8
                s10 = step "mv a6, a3 / / /" s9
                values s = map (reg s) [A2, A3, A4]
            values s7 @?= [0, 0, 0]
            values s8 @?= [8, 0, 0]
            values s9 @?= [8, 1, 0]
            values s10 @?= [8, 1, -1]
            map (reg s10) [A5, A6] @?= [8, 1]
            rejects "a2 pending" "/ div a2, a0, a1 / /" s1
            rejects "a2 pending" "/ div a5, a2, a0 / /" s7
            rejects "ALU2 busy for add until cycle 10" "/ add t0, a0, a1 / /" s9
        , testCase "an interval of 2 permits the next division exactly two cycles later" $ do
            let s = step "div a2, a0, a1 / / /" (configured "{latency: {div: 5}, initiation_interval: {div: 2}}")
            rejects "ALU1 busy for div until cycle 2" "div a3, a0, a1 / / /" s
            let issued = step "div a3, a0, a0 / / /" (step "/ / /" s)
            map (reg $ waitFor 2 issued) [A2, A3] @?= [8, 0]
            map (reg $ waitFor 4 issued) [A2, A3] @?= [8, 1]
        , testCase "the nth division writes at n * interval + latency" $
            forM_ [(l, i) | l <- [1 .. 9], i <- [1 .. 10]] $ \(latency, interval) -> do
                let opts = "{latency: {div: " <> show latency <> "}, initiation_interval: {div: " <> show interval <> "}}"
                    destinations = [(A2, "a2"), (A3, "a3"), (A4, "a4"), (A5, "a5")]
                    program = concatMap (\(_, name) -> ("div " <> name <> ", a0, a1 / / /") : replicate (interval - 1) "/ / /") destinations
                    states = List.scanl' (flip step) (configured opts) (program <> replicate latency "/ / /")
                forM_ (zip [0 ..] states) $ \(t, st) ->
                    forM_ (zip [0 ..] destinations) $ \(n, (r, _)) ->
                        reg st r @?= if t >= n * interval + latency then 8 else 0
        , testCase "a longer initiation interval survives an intervening single-cycle add" $ do
            let s1 = step "div a2, a0, a1 / / /" (configured "{latency: {div: 1}, initiation_interval: {div: 3}}")
                s2 = step "add a3, a2, a1 / / /" s1
            reg s2 A3 @?= 11
            rejects "busy for div until cycle 3" "div a4, a3, a1 / / /" s2
            reg (step "div a4, a3, a1 / / /" $ waitFor 1 s2) A4 @?= 3
        , testCase "both ALUs can write back at once, including at the end of halt" $ do
            let s1 = step "div a2, a0, a1 / div a3, a0, a0 / /" timed
                end = step "/ / / halt" (waitFor 6 s1)
            rejects "halt before ALU completion at cycle 8" "/ / / halt" s1
            rejects "halt before ALU completion" "mul a2, a0, a1 / / / halt" timed
            isHalted end @?= True
            map (reg end) [A2, A3] @?= [8, 1]
        , testCase "only div pipelines, even with custom add and rem latencies" $ do
            let s = step "add a2, a0, a1 / rem a3, a0, a1 / /" (configured "{latency: {add: 3, rem: 4}, initiation_interval: {div: 1}}")
            rejects "ALU1 busy for add until cycle 3" "add a4, a0, a1 / / /" s
            rejects "ALU2 busy for div until cycle 4" "/ div a5, a0, a1 / /" s
            reg (waitFor 2 s) A2 @?= 27
        , testCase "timing options reject unknown fields, invalid mnemonics and nonpositive or fractional values"
            $ forM_
                [ "{latency: {mul: 0}}"
                , "{latency: {add: -1}}"
                , "{latency: {div: 1.5}}"
                , "{initiation_interval: {div: 0}}"
                , "{initiation_interval: {div: -1}}"
                , "{latency: {mull: 2}}"
                , "{initiation_interval: {mul: 1}}"
                , "{initiation_interval: {div: 1, rem: 1}}"
                , "{initiation_interval: {div: null}}"
                , "{initiation_interval: 2}"
                , "{initiation_interval: null}"
                , "{latencies: {div: 8}}"
                , "{latency: null}"
                , "{latency: {div: null}}"
                , "{initiation_interval: {div: 1.5}}"
                ]
            $ \opts ->
                assertBool (toString opts) (isLeft $ parseTiming opts)
        ]
    where
        timed = configured "{latency: {mul: 2, div: 8}, initiation_interval: {div: 1}}"
        parseTiming opts = parseConfig $ encodeUtf8 ("limit: 100\nmemory_size: 1000\nvliw: " <> opts :: Text)
        configured opts =
            let st = initialState $ either (error . toText) id (parseTiming opts)
             in st{regs = insert A0 24 $ insert A1 3 $ regs st}
        step code st =
            let result = simulate code st
             in maybe result error (internalError result)
        waitFor n st = foldl' (\s _ -> step "/ / /" s) st [1 .. n :: Int]
        reg s r = fromMaybe (error "missing register") (regs s !? r)
        rejects expected code st =
            let actual = internalError (simulate code st)
             in assertBool (code <> " gave " <> show actual) (maybe False (T.isInfixOf expected) actual)
