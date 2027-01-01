{-# LANGUAGE DeriveGeneric #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | Inspired by VLIW architectures and RISC-V
module Wrench.Isa.VliwIv (
    VliwIvIsa (..),
    VliwIvSt (..),
    Ctrl (..),
    Register (..),
    VliwLoadAcc,
    emptyVliwLoad,
) where

import Data.Bits (bit, shiftL, shiftR, (.&.), (.|.))
import Data.Default
import Data.IntMap.Strict qualified as IM
import Data.List (partition)
import Data.Text qualified as T
import Relude
import Relude.Extra
import System.Random (StdGen, uniformR)
import Text.Megaparsec (choice, getOffset, setOffset)
import Text.Megaparsec.Char (char, hspace, string)
import Wrench.Config (Config (..))
import Wrench.Isa.VliwIv.Config
import Wrench.Machine.Memory
import Wrench.Machine.Types (
    ByteSizeT (..),
    InitState (..),
    Inspectable (..),
    IoMem (..),
    Machine (..),
    MemOf,
    StateEnv (..),
    fromSign,
    halted,
 )
import Wrench.Machine.Word (fitSigned, i10, i15, i17, i20, lShiftR, u20)
import Wrench.Report
import Wrench.Report.View (Stat (..), withRenames)
import Wrench.Translator.Parser.Misc (comma, eol', reference, referenceWithDirective, wordLiteral)
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types

-- * Registers

data Register
    = Zero
    | Ra
    | Sp
    | Gp
    | Tp
    | T0
    | T1
    | T2
    | S0Fp
    | S1
    | A0
    | A1
    | A2
    | A3
    | A4
    | A5
    | A6
    | A7
    | S2
    | S3
    | S4
    | S5
    | S6
    | S7
    | S8
    | S9
    | S10
    | S11
    | T3
    | T4
    | T5
    | T6
    deriving (Enum, Eq, Generic, Read, Show)

allRegisters =
    [ Zero
    , Ra
    , Sp
    , Gp
    , Tp
    , T0
    , T1
    , T2
    , S0Fp
    , S1
    , A0
    , A1
    , A2
    , A3
    , A4
    , A5
    , A6
    , A7
    , S2
    , S3
    , S4
    , S5
    , S6
    , S7
    , S8
    , S9
    , S10
    , S11
    , T3
    , T4
    , T5
    , T6
    ]

instance Hashable Register where
    hashWithSalt salt = hashWithSalt salt . fromEnum

instance (Default w) => Default (HashMap Register w) where
    def = fromList $ map (,def) allRegisters

-- * Slot Operations

data MemoryOp w l
    = Lw {lwRd :: Register, lwOffsetRs1 :: MemRef w}
    | Lb {lbRd :: Register, lbOffsetRs1 :: MemRef w}
    | Sw {swRs2 :: Register, swOffsetRs1 :: MemRef w}
    | Sb {sbRs2 :: Register, sbOffsetRs1 :: MemRef w}
    | NopM
    deriving (Show)

data AluOp w l
    = Addi {addiRd, addiRs1 :: Register, addiK :: l}
    | Add {addRd, addRs1, addRs2 :: Register}
    | Sub {subRd, subRs1, subRs2 :: Register}
    | Mul {mulRd, mulRs1, mulRs2 :: Register}
    | Mulh {mulhRd, mulhRs1, mulhRs2 :: Register}
    | Div {divRd, divRs1, divRs2 :: Register}
    | Rem {remRd, remRs1, remRs2 :: Register}
    | Sll {sllRd, sllRs1, sllRs2 :: Register}
    | Srl {srlRd, srlRs1, srlRs2 :: Register}
    | Sra {sraRd, sraRs1, sraRs2 :: Register}
    | And {andRd, andRs1, andRs2 :: Register}
    | Or {orRd, orRs1, orRs2 :: Register}
    | Xor {xorRd, xorRs1, xorRs2 :: Register}
    | Slti {sltiRd, sltiRs1 :: Register, sltiK :: l}
    | Lui {luiRd :: Register, luiK :: l}
    | Mv {mvRd, mvRs :: Register}
    | NopA
    deriving (Show)

data ControlOp w l
    = J {jK :: l}
    | Jal {jalRd :: Register, jalK :: l}
    | Jalr {jalrRd, jalrRs1 :: Register, jalrK :: l}
    | Beqz {beqzRs1 :: Register, beqzK :: l}
    | Bnez {bnezRs1 :: Register, bnezK :: l}
    | Blt {bltRs1, bltRs2 :: Register, bltK :: l}
    | Bge {bgeRs1, bgeRs2 :: Register, bgeK :: l}
    | Bltu {bltuRs1, bltuRs2 :: Register, bltuK :: l}
    | Bgeu {bgeuRs1, bgeuRs2 :: Register, bgeuK :: l}
    | Beq {beqRs1, beqRs2 :: Register, beqK :: l}
    | Bne {bneRs1, bneRs2 :: Register, bneK :: l}
    | Halt
    | NopC
    deriving (Show)

-- * ISA Bundle

data VliwIvIsa w l = VliwIvIsa
    { memOp :: MemoryOp w l
    , alu1Op :: AluOp w l
    , alu2Op :: AluOp w l
    , ctrlOp :: ControlOp w l
    }
    deriving (Show)

-- * Load-level accumulator

-- | Per-run histogram of how many slots were active in each executed bundle.
--   @vlByLoad@ maps active-slot count (0..4) to the number of bundles with
--   that load. Used by the @vliw:*@ report variables to summarise how well
--   the program exploits the four-wide pipeline.
newtype VliwLoadAcc = VliwLoadAcc {vlByLoad :: IntMap Int}
    deriving (Eq, Show)

emptyVliwLoad :: VliwLoadAcc
emptyVliwLoad = VliwLoadAcc mempty

isMemActive :: MemoryOp w l -> Bool
isMemActive NopM = False
isMemActive _ = True

isAluActive :: AluOp w l -> Bool
isAluActive NopA = False
isAluActive _ = True

isCtrlActive :: ControlOp w l -> Bool
isCtrlActive NopC = False
isCtrlActive _ = True

bundleActiveCount :: VliwIvIsa w l -> Int
bundleActiveCount VliwIvIsa{memOp, alu1Op, alu2Op, ctrlOp} =
    bool 0 1 (isMemActive memOp)
        + bool 0 1 (isAluActive alu1Op)
        + bool 0 1 (isAluActive alu2Op)
        + bool 0 1 (isCtrlActive ctrlOp)

recordBundle :: VliwIvIsa w l -> VliwLoadAcc -> VliwLoadAcc
recordBundle isa (VliwLoadAcc m) =
    VliwLoadAcc $ IM.insertWith (+) (bundleActiveCount isa) 1 m

vliwLoadPercent :: VliwLoadAcc -> Int
vliwLoadPercent (VliwLoadAcc m) =
    let total = sum m
        active = sum [k * n | (k, n) <- toPairs m]
     in if total == 0 then 0 else (active * 100) `div` (total * 4)

-- | Average number of active slots (processing units) used per executed
--   bundle, rendered with two decimal places. An empty histogram renders as
--   @"0.00"@.
vliwAvgLoad :: VliwLoadAcc -> Text
vliwAvgLoad (VliwLoadAcc m) =
    let total = sum m
        active = sum [k * n | (k, n) <- toPairs m]
     in if total == 0
            then "0.00"
            else
                let scaled = (active * 100) `div` total
                    whole = scaled `div` 100
                    frac = scaled `mod` 100
                 in show whole <> "." <> (if frac < 10 then "0" else "") <> show frac

-- | Render the per-load histogram as @"K:N (P%)"@ pairs separated by commas,
--   one per non-empty bucket. @K@ is the active-slot count, @N@ is the
--   number of bundles in that bucket, @P@ is its percent share of executed
--   bundles. Empty buckets are omitted; an empty histogram renders as @"-"@.
renderBundlesByLoad :: VliwLoadAcc -> Text
renderBundlesByLoad (VliwLoadAcc m) =
    let nonZero = [(k, n) | k <- [0 .. 4 :: Int], let n = lookupDefault 0 k m, n > 0]
        total = sum (map snd nonZero)
        pct n = if total == 0 then 0 else (n * 100) `div` total
        fmt (k, n) =
            (show k :: Text) <> ":" <> show n <> " (" <> show (pct n) <> "%)"
     in if null nonZero then "-" else T.intercalate ", " (map fmt nonZero)

-- * Parser Helpers

-- | Assembly names of the registers, in parser order (@s10@ before @s1@).
registerNames :: [(Text, Register)]
registerNames =
    [ ("zero", Zero)
    , ("a0", A0)
    , ("a1", A1)
    , ("a2", A2)
    , ("a3", A3)
    , ("a4", A4)
    , ("a5", A5)
    , ("a6", A6)
    , ("a7", A7)
    , ("s2", S2)
    , ("s3", S3)
    , ("ra", Ra)
    , ("s4", S4)
    , ("s5", S5)
    , ("s6", S6)
    , ("s7", S7)
    , ("s8", S8)
    , ("s9", S9)
    , ("s10", S10)
    , ("s11", S11)
    , ("t3", T3)
    , ("t4", T4)
    , ("sp", Sp)
    , ("t5", T5)
    , ("t6", T6)
    , ("gp", Gp)
    , ("tp", Tp)
    , ("t0", T0)
    , ("t1", T1)
    , ("t2", T2)
    , ("s0fp", S0Fp)
    , ("s1", S1)
    ]

register :: Parser Register
register = choice [string (toString name) >> return r | (name, r) <- registerNames]

data MemRef w = MemRef {mrOffset :: w, mrReg :: Register} deriving (Show)

-- | Check the offset against the field it is encoded into while parsing, so the
-- caret lands under the operand. The memory slot takes a bare number rather
-- than a label, so there is nothing to resolve first.
requireSignedField :: (IsWord w) => Int -> Int -> w -> Parser w
requireSignedField fieldBits operandPos value
    | value == fitSigned fieldBits value = return value
    | otherwise = do
        setOffset operandPos
        fail $
            concat
                [ "offset "
                , show value
                , " doesn't fit the "
                , show fieldBits
                , "-bit signed field of a 14 byte bundle, expected "
                , show lo
                , ".."
                , show hi
                ]
    where
        hi = bit (fieldBits - 1) - 1 :: Integer
        lo = negate (bit (fieldBits - 1)) :: Integer

memRef :: (IsWord w) => Parser (MemRef w)
memRef = choice [regWithOffset, register <&> MemRef 0]
    where
        memRefOffsetBits = 11
        regWithOffset = do
            operandPos <- getOffset
            offset <- wordLiteral
            void $ char '('
            mrReg <- register
            void $ char ')'
            mrOffset <- requireSignedField memRefOffsetBits operandPos offset
            return MemRef{mrOffset, mrReg}

instance CommentStart (VliwIvIsa _a _b) where
    commentStart = ";"

parseMemOp :: (IsWord w) => Parser (MemoryOp w (Ref w))
parseMemOp =
    choice
        [ cmd2args "lw" Lw register memRef
        , cmd2args "lb" Lb register memRef
        , cmd2args "sw" Sw register memRef
        , cmd2args "sb" Sb register memRef
        , string "nop" >> return NopM
        , pure NopM
        ]

parseAluOp :: (IsWord w) => Parser (AluOp w (Ref w))
parseAluOp =
    choice
        [ cmd3args "addi" Addi register register referenceWithDirective
        , cmd3args "add" Add register register register
        , cmd3args "sub" Sub register register register
        , cmd3args "mul" Mul register register register
        , cmd3args "mulh" Mulh register register register
        , cmd3args "div" Div register register register
        , cmd3args "rem" Rem register register register
        , cmd3args "sll" Sll register register register
        , cmd3args "srl" Srl register register register
        , cmd3args "sra" Sra register register register
        , cmd3args "and" And register register register
        , cmd3args "or" Or register register register
        , cmd3args "xor" Xor register register register
        , cmd3args "slti" Slti register register referenceWithDirective
        , cmd2args "lui" Lui register referenceWithDirective
        , cmd2args "mv" Mv register register
        , string "nop" >> return NopA
        , pure NopA
        ]

parseCtrlOp :: (IsWord w) => Parser (ControlOp w (Ref w))
parseCtrlOp =
    choice
        [ cmd1args "j" J reference
        , cmd2args "jal" Jal register reference
        , cmd3args "jalr" Jalr register register referenceWithDirective
        , cmd2args "beqz" Beqz register reference
        , cmd2args "bnez" Bnez register reference
        , cmd3args "blt" Blt register register reference
        , cmd3args "bge" Bge register register reference
        , cmd3args "bltu" Bltu register register reference
        , cmd3args "bgeu" Bgeu register register reference
        , cmd3args "beq" Beq register register reference
        , cmd3args "bne" Bne register register reference
        , string "halt" >> return Halt
        , string "nop" >> return NopC
        , pure NopC
        ]

instance (IsWord w) => MnemonicParser (VliwIvIsa w (Ref w)) where
    mnemonic = do
        hspace
        alu1Op <- parseAluOp
        hspace >> string "/" >> hspace
        alu2Op <- parseAluOp
        hspace >> string "/" >> hspace
        memOp <- parseMemOp
        hspace >> string "/" >> hspace
        ctrlOp <- parseCtrlOp
        eol' (commentStart @(VliwIvIsa _ _))
        return VliwIvIsa{memOp, alu1Op, alu2Op, ctrlOp}

aluImmErr :: Text -> Text -> Text
aluImmErr m x = m <> ": ALU imm " <> x <> " is not in -65536..65535"

instance DerefMnemonic (MemoryOp w) w where
    derefMnemonic _ _ NopM = NopM
    derefMnemonic _ _ (Lw lwRd lwOffsetRs1) = Lw lwRd lwOffsetRs1
    derefMnemonic _ _ (Lb lbRd lbOffsetRs1) = Lb lbRd lbOffsetRs1
    derefMnemonic _ _ (Sw swRs2 swOffsetRs1) = Sw swRs2 swOffsetRs1
    derefMnemonic _ _ (Sb sbRs2 sbOffsetRs1) = Sb sbRs2 sbOffsetRs1

luiImmErr :: Text -> Text -> Text
luiImmErr m x = m <> ": U-type imm " <> x <> " is not in 0..1048575"

instance (IsWord w) => DerefMnemonic (AluOp w) w where
    derefMnemonic f _ (Addi addiRd addiRs1 addiK) = Addi addiRd addiRs1 $ resolveRef (i17 (aluImmErr "addi")) f addiK
    derefMnemonic f _ (Slti sltiRd sltiRs1 sltiK) = Slti sltiRd sltiRs1 $ resolveRef (i17 (aluImmErr "slti")) f sltiK
    derefMnemonic f _ (Lui luiRd luiK) = Lui luiRd $ resolveRef (u20 (luiImmErr "lui")) f luiK
    derefMnemonic _ _ (Add addRd addRs1 addRs2) = Add addRd addRs1 addRs2
    derefMnemonic _ _ (Sub subRd subRs1 subRs2) = Sub subRd subRs1 subRs2
    derefMnemonic _ _ (Mul mulRd mulRs1 mulRs2) = Mul mulRd mulRs1 mulRs2
    derefMnemonic _ _ (Mulh mulhRd mulhRs1 mulhRs2) = Mulh mulhRd mulhRs1 mulhRs2
    derefMnemonic _ _ (Div divRd divRs1 divRs2) = Div divRd divRs1 divRs2
    derefMnemonic _ _ (Rem remRd remRs1 remRs2) = Rem remRd remRs1 remRs2
    derefMnemonic _ _ (Sll sllRd sllRs1 sllRs2) = Sll sllRd sllRs1 sllRs2
    derefMnemonic _ _ (Srl srlRd srlRs1 srlRs2) = Srl srlRd srlRs1 srlRs2
    derefMnemonic _ _ (Sra sraRd sraRs1 sraRs2) = Sra sraRd sraRs1 sraRs2
    derefMnemonic _ _ (And andRd andRs1 andRs2) = And andRd andRs1 andRs2
    derefMnemonic _ _ (Or orRd orRs1 orRs2) = Or orRd orRs1 orRs2
    derefMnemonic _ _ (Xor xorRd xorRs1 xorRs2) = Xor xorRd xorRs1 xorRs2
    derefMnemonic _ _ (Mv mvRd mvRs) = Mv mvRd mvRs
    derefMnemonic _ _ NopA = NopA

branchDispErr, linkDispErr, jumpDispErr, ctrlImmErr :: Text -> Text -> Text
branchDispErr m x = m <> ": CTRL disp " <> x <> " is not in -512..511"
ctrlImmErr m x = m <> ": CTRL imm " <> x <> " is not in -512..511"
linkDispErr m x = m <> ": CTRL disp " <> x <> " is not in -16384..16383"
jumpDispErr m x = m <> ": CTRL disp " <> x <> " is not in -524288..524287"

instance (IsWord w) => DerefMnemonic (ControlOp w) w where
    derefMnemonic f offset (J jK) = J $ resolveRef (i20 (jumpDispErr "j") . subtract offset) f jK
    derefMnemonic f offset (Jal jalRd jalK) = Jal jalRd $ resolveRef (i15 (linkDispErr "jal") . subtract offset) f jalK
    derefMnemonic f _ (Jalr jalrRd jalrRs1 jalrK) = Jalr jalrRd jalrRs1 $ resolveRef (i10 (ctrlImmErr "jalr")) f jalrK
    derefMnemonic f offset (Beqz beqzRs1 beqzK) = Beqz beqzRs1 $ resolveRef (i15 (linkDispErr "beqz") . subtract offset) f beqzK
    derefMnemonic f offset (Bnez bnezRs1 bnezK) = Bnez bnezRs1 $ resolveRef (i15 (linkDispErr "bnez") . subtract offset) f bnezK
    derefMnemonic f offset (Blt bltRs1 bltRs2 bltK) = Blt bltRs1 bltRs2 $ resolveRef (i10 (branchDispErr "blt") . subtract offset) f bltK
    derefMnemonic f offset (Bge bgeRs1 bgeRs2 bgeK) = Bge bgeRs1 bgeRs2 $ resolveRef (i10 (branchDispErr "bge") . subtract offset) f bgeK
    derefMnemonic f offset (Bltu bltuRs1 bltuRs2 bltuK) = Bltu bltuRs1 bltuRs2 $ resolveRef (i10 (branchDispErr "bltu") . subtract offset) f bltuK
    derefMnemonic f offset (Bgeu bgeuRs1 bgeuRs2 bgeuK) = Bgeu bgeuRs1 bgeuRs2 $ resolveRef (i10 (branchDispErr "bgeu") . subtract offset) f bgeuK
    derefMnemonic f offset (Beq beqRs1 beqRs2 beqK) = Beq beqRs1 beqRs2 $ resolveRef (i10 (branchDispErr "beq") . subtract offset) f beqK
    derefMnemonic f offset (Bne bneRs1 bneRs2 bneK) = Bne bneRs1 bneRs2 $ resolveRef (i10 (branchDispErr "bne") . subtract offset) f bneK
    derefMnemonic _ _ Halt = Halt
    derefMnemonic _ _ NopC = NopC

instance (IsWord w) => DerefMnemonic (VliwIvIsa w) w where
    derefMnemonic f offset i@VliwIvIsa{memOp, alu1Op, alu2Op, ctrlOp} =
        i
            { memOp = derefMnemonic f offset memOp
            , alu1Op = derefMnemonic f offset alu1Op
            , alu2Op = derefMnemonic f offset alu2Op
            , ctrlOp = derefMnemonic f offset ctrlOp
            }

instance ByteSize (VliwIvIsa w l) where
    byteSize _ = 14

cmdMnemonic mnemonic = string (mnemonic <> " ") <|> string (mnemonic <> "\t")

cmd1args mnemonic constructor a =
    constructor <$> (cmdMnemonic mnemonic *> hspace *> a)

cmd2args mnemonic constructor a b =
    constructor
        <$> (cmdMnemonic mnemonic *> hspace *> a)
        <*> (comma *> b)

cmd3args mnemonic constructor a b c =
    constructor
        <$> (cmdMnemonic mnemonic *> hspace *> a)
        <*> (comma *> b)
        <*> (comma *> c)

-- * Machine

data Write w = Write
    { destination :: !Register
    , readyAt :: !Cycle
    , operation :: !Text
    , result :: !w
    }
    deriving (Show)

data Alu w = Alu
    { idleAt :: !Cycle
    , divideAt :: !Cycle
    , pending :: ![Write w]
    }
    deriving (Show)

instance Default (Alu w) where
    def = Alu{idleAt = 0, divideAt = 0, pending = []}

data Ctrl = Ctrl
    { pc :: !Int
    , stopped :: !Bool
    , cycleNumber :: !Cycle
    }
    deriving (Eq, Show)

data VliwIvSt w = VliwIvSt
    { alu1, alu2 :: !(Alu w)
    , mem :: IoMem (VliwIvIsa w w) w
    , ctrl :: !Ctrl
    , regs :: HashMap Register w
    , config :: !VLIWConfig
    , internalError :: Maybe Text
    , randomGen :: !StdGen
    , vliwLoad :: !VliwLoadAcc
    }
    deriving (Show)

type Execute w = State (VliwIvSt w) ()

pendingWrites :: VliwIvSt w -> Text
pendingWrites VliwIvSt{alu1, alu2, ctrl = Ctrl{cycleNumber}} =
    case sortOn readyAt (pending alu1 <> pending alu2) of
        [] -> "-"
        writes -> T.intercalate ", " (map render writes)
    where
        render Write{destination, readyAt} = T.toLower (show destination) <> ":" <> show (readyAt - cycleNumber)

getRandoms :: forall w. Int -> State (VliwIvSt w) [Int]
getRandoms n = do
    st@VliwIvSt{randomGen} <- get
    let (xs, gen) = runState (replicateM n (state (uniformR (0, maxBound)))) randomGen
    put st{randomGen = gen}
    return xs

raiseInternalError :: Text -> State (VliwIvSt w) ()
raiseInternalError msg = modify $ \st -> st{internalError = Just msg}

getReg r = do
    VliwIvSt{regs} <- get
    case regs !? r of
        Just value -> return value
        Nothing -> do
            raiseInternalError $ "wrong register: " <> show r
            return def

setReg Zero _ = return ()
setReg r value = modify $ \st@VliwIvSt{regs} -> st{regs = insert r value regs}

getWord addr = do
    st@VliwIvSt{mem} <- get
    case readWord mem addr of
        Right (mem', w) -> do
            put st{mem = mem'}
            return w
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return def

setWord addr w = do
    st@VliwIvSt{mem} <- get
    case writeWord mem addr w of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

getByte addr = do
    st@VliwIvSt{mem} <- get
    case readByte mem addr of
        Right (mem', b) -> do
            put st{mem = mem'}
            return b
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return 0

setByte addr byte = do
    st@VliwIvSt{mem} <- get
    case writeByte mem addr byte of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

type instance MemOf (VliwIvSt w) = IoMem (VliwIvIsa w w) w

instance (IsWord w) => InitState (VliwIvSt w) where
    initState Config{cVliw} pc dump randomGen =
        VliwIvSt
            { alu1 = def
            , alu2 = def
            , mem = dump{mInstrFetchReads = const 1}
            , ctrl = Ctrl{pc, stopped = False, cycleNumber = 0}
            , regs = def
            , config = fromMaybe def cVliw
            , internalError = Nothing
            , randomGen
            , vliwLoad = emptyVliwLoad
            }

instance (IsWord w) => Inspectable (VliwIvSt w) where
    type WordOf (VliwIvSt w) = w
    type IsaOf (VliwIvSt w) = VliwIvIsa w w

    programCounter = pc . ctrl
    memoryDump VliwIvSt{mem} = mem
    ioStreams VliwIvSt{mem = IoMem{mIoStreams}} = mIoStreams
    isHalted = stopped . ctrl

    views =
        flagView
            "vliw:pending"
            "Pending writes in completion order as `register:cycles remaining`."
            (pendingWrites . seState)
            : withRenames
                [(show r, name) | r <- allRegisters, name : _ <- [asmNames r]]
                [ valueView name ("Register `" <> T.intercalate "`/`" (asmNames r) <> "`.") (fromMaybe 0 . (!? r) . regs . seState)
                | r <- allRegisters
                , name <- asmNames r
                ]
        where
            asmNames r = [n | (n, r') <- registerNames, r' == r]

    isaStats =
        [ Stat "vliw:load-percent" "Average slot use over the run, in percent of the four slots." $ \StateEnv{seFinal} ->
            show (vliwLoadPercent (vliwLoad seFinal)) <> "%"
        , Stat "vliw:avg-load" "Average active slots per executed bundle, `0.00`-`4.00`." (vliwAvgLoad . vliwLoad . seFinal)
        , Stat
            "vliw:bundles-by-load"
            "Executed bundles by active slot count: `K:N (P%)`."
            (renderBundlesByLoad . vliwLoad . seFinal)
        ]

-- Read operands in the seeded slot order, after validating the whole bundle.
data AluAction w = AluAction
    { instruction :: AluOp w w
    , opName :: Text
    , latency :: Cycle
    , rd :: Register
    , sources :: [Register]
    , compute :: State (VliwIvSt w) w
    }

decodeAlu :: forall w. (IsWord w) => AluLatency -> AluOp w w -> Maybe (AluAction w)
decodeAlu times instruction = case instruction of
    NopA -> Nothing
    Addi rd a k -> unary "addi" rd a (+ k)
    Add rd a b -> binary "add" rd a b (+)
    Sub rd a b -> binary "sub" rd a b (-)
    Mul rd a b -> binary "mul" rd a b (*)
    Mulh rd a b -> binary "mulh" rd a b $ \x y ->
        fromInteger $ (toInteger x * toInteger y) `shiftR` (8 * byteSizeT @w)
    Div rd a b -> binary "div" rd a b $ \x y -> case y of
        0 -> -1
        -1 | x == minBound -> x
        _ -> quot x y
    Rem rd a b -> binary "rem" rd a b $ \x y -> case y of
        0 -> x
        -1 | x == minBound -> 0
        _ -> rem x y
    Sll rd a b -> binary "sll" rd a b $ \x y -> x `shiftL` (fromEnum y .&. 0x1F)
    Srl rd a b -> binary "srl" rd a b $ \x y -> lShiftR x (y .&. 0x1F)
    Sra rd a b -> binary "sra" rd a b $ \x y -> x `shiftR` (fromEnum y .&. 0x1F)
    And rd a b -> binary "and" rd a b (.&.)
    Or rd a b -> binary "or" rd a b (.|.)
    Xor rd a b -> binary "xor" rd a b xor
    Slti rd a k -> unary "slti" rd a $ \x -> if x < k then 1 else 0
    Lui rd k -> action "lui" rd [] (return $ k `shiftL` 12)
    Mv rd a -> unary "mv" rd a id
    where
        action opName rd sources compute =
            Just AluAction{instruction, opName, latency = latencyFor times opName, rd, sources, compute}
        unary name rd a f = action name rd [a] (f <$> getReg a)
        binary name rd a b f = action name rd [a, b] (f <$> getReg a <*> getReg b)

memoryRegs :: MemoryOp w l -> [Register]
memoryRegs = \case
    NopM -> []
    Lw rd ref -> [rd, mrReg ref]
    Lb rd ref -> [rd, mrReg ref]
    Sw rs ref -> [rs, mrReg ref]
    Sb rs ref -> [rs, mrReg ref]

controlRegs :: ControlOp w l -> [Register]
controlRegs = \case
    NopC -> []
    Halt -> []
    J _ -> []
    Jal rd _ -> [rd]
    Jalr rd rs _ -> [rd, rs]
    Beqz rs _ -> [rs]
    Bnez rs _ -> [rs]
    Blt a b _ -> [a, b]
    Bge a b _ -> [a, b]
    Bltu a b _ -> [a, b]
    Bgeu a b _ -> [a, b]
    Beq a b _ -> [a, b]
    Bne a b _ -> [a, b]

checkAccess :: Text -> Alu w -> Register -> Either Text ()
checkAccess unit Alu{pending} r =
    forM_ pending $ \Write{destination, operation, readyAt} ->
        when (destination == r)
            $ Left
            $ T.toLower (show r) <> " pending from " <> unit <> " " <> operation <> " until cycle " <> show readyAt

reserveAlu :: Cycle -> Maybe Cycle -> Text -> Alu w -> Maybe (AluAction w) -> [Register] -> Either Text (Alu w)
reserveAlu _ _ _ alu Nothing _ = Right alu
reserveAlu now interval unit alu@Alu{idleAt, divideAt} (Just AluAction{instruction, opName, latency, rd}) siblings = do
    let ready = now + latency
        (available, nextDiv) = case instruction of
            Div{} -> (divideAt, now + fromMaybe latency interval)
            _ -> (idleAt, max divideAt ready)
    when (now < available)
        $ Left
        $ unit <> " busy for " <> opName <> " until cycle " <> show available
    when (ready > now + 1 && rd /= Zero && rd `elem` siblings)
        $ Left
        $ T.toLower (show rd) <> " used in the same bundle as " <> unit <> " result due at cycle " <> show ready
    return alu{idleAt = ready, divideAt = nextDiv}

prepareBundle :: (IsWord w) => VliwIvSt w -> VliwIvIsa w w -> Either Text (Execute w, Execute w)
prepareBundle VliwIvSt{ctrl, alu1, alu2, config} VliwIvIsa{alu1Op, alu2Op, memOp, ctrlOp} = do
    let a = decodeAlu (vLatency config) alu1Op
        b = decodeAlu (vLatency config) alu2Op
        touched = maybe [] (\AluAction{rd, sources} -> rd : sources)
        other = memoryRegs memOp <> controlRegs ctrlOp
    forM_ (touched a <> touched b <> other) $ \r -> do
        checkAccess "ALU1" alu1 r
        checkAccess "ALU2" alu2 r
    let reserve = reserveAlu (cycleNumber ctrl) (divisionInterval $ vInitiationInterval config)
    alu1' <- reserve "ALU1" alu1 a (touched b <> other)
    alu2' <- reserve "ALU2" alu2 b (touched a <> other)
    let end = max (idleAt alu1') (idleAt alu2')
        run1 = aluProcess alu1' a >>= \alu1 -> modify' $ \st -> st{alu1}
        run2 = aluProcess alu2' b >>= \alu2 -> modify' $ \st -> st{alu2}
    case ctrlOp of
        Halt | end > cycleNumber ctrl + 1 -> Left $ "halt before ALU completion at cycle " <> show end
        _ -> return (run1, run2)

aluProcess :: Alu w -> Maybe (AluAction w) -> State (VliwIvSt w) (Alu w)
aluProcess alu Nothing = return alu
aluProcess alu@Alu{idleAt, pending} (Just AluAction{opName, latency, rd, compute}) = do
    !result <- compute
    if latency == 1 || rd == Zero
        then setReg rd result >> return alu
        else do
            let write = Write{destination = rd, readyAt = idleAt, operation = opName, result}
            return alu{pending = write : pending}

writeBack :: Cycle -> Alu w -> State (VliwIvSt w) (Alu w)
writeBack now alu@Alu{pending} = do
    let (done, rest) = partition ((<= now) . readyAt) pending
    forM_ done $ \Write{destination, result} -> setReg destination result
    return alu{pending = rest}

memProcess :: (IsWord w) => MemoryOp w w -> Execute w
memProcess NopM = return ()
memProcess (Lw rd ref) = do
    addr <- memAddress ref
    getWord addr >>= setReg rd
memProcess (Lb rd ref) = do
    addr <- memAddress ref
    b <- getByte addr
    setReg rd $ fromIntegral (fromIntegral b :: Int8)
memProcess (Sw rs ref) = do
    value <- getReg rs
    addr <- memAddress ref
    setWord addr value
memProcess (Sb rs ref) = do
    value <- getReg rs
    addr <- memAddress ref
    setByte addr (fromIntegral value)

memAddress :: (IsWord w) => MemRef w -> State (VliwIvSt w) Int
memAddress MemRef{mrOffset, mrReg} = do
    base <- getReg mrReg
    return $ fromEnum (base + mrOffset)

ctrlProcess :: (IsWord w) => Ctrl -> ControlOp w w -> Execute w
ctrlProcess ctrl@Ctrl{pc} op = case op of
    NopC -> advance
    Halt -> modify' $ \st -> st{ctrl = ctrl{stopped = True}}
    J k -> jump k
    Jal rd k -> link rd >> jump k
    Jalr rd rs k -> do
        base <- getReg rs
        link rd
        setPc $ fromEnum (base + k)
    Beqz rs k -> getReg rs >>= branch k . (== 0)
    Bnez rs k -> getReg rs >>= branch k . (/= 0)
    Blt a b k -> compareRegs a b k (<)
    Bge a b k -> compareRegs a b k (>=)
    Bltu a b k -> compareRegs a b k ((<) `on` fromSign)
    Bgeu a b k -> compareRegs a b k ((>=) `on` fromSign)
    Beq a b k -> compareRegs a b k (==)
    Bne a b k -> compareRegs a b k (/=)
    where
        setPc addr = modify' $ \st -> st{ctrl = ctrl{pc = addr}}
        advance = setPc (pc + 14)
        link rd = setReg rd (toEnum pc + 14)
        jump k = setPc (pc + fromEnum k)
        branch k taken = if taken then jump k else advance
        compareRegs a b k cond = (cond <$> getReg a <*> getReg b) >>= branch k

instance (IsWord w) => Machine (VliwIvSt w) (VliwIvIsa w w) w where
    instructionFetch = do
        st <- get
        case st of
            VliwIvSt{internalError = Just err} -> return $ Left err
            VliwIvSt{ctrl = Ctrl{stopped = True}} -> return $ Left halted
            VliwIvSt{ctrl = Ctrl{pc}, mem} ->
                case readInstruction mem pc of
                    Left err -> return $ Left err
                    Right (mem', instruction) -> do
                        put st{mem = mem'}
                        return $ Right (pc, instruction)

    instructionExecute address bundle@VliwIvIsa{memOp, ctrlOp} = do
        st@VliwIvSt{ctrl = control@Ctrl{cycleNumber}, vliwLoad} <- get
        case prepareBundle st bundle of
            Left err -> raiseInternalError $ "cycle " <> show cycleNumber <> ", pc " <> show address <> ": " <> err
            Right (run1, run2) -> do
                slots <- shuffleList [memProcess memOp, run1, run2]
                sequence_ slots
                ctrlProcess control ctrlOp
                let next = cycleNumber + 1
                alu1 <- gets alu1 >>= writeBack next
                alu2 <- gets alu2 >>= writeBack next
                modify' $ \s -> s{alu1, alu2, ctrl = (ctrl s){cycleNumber = next}, vliwLoad = recordBundle bundle vliwLoad}
        where
            shuffleList :: [a] -> State (VliwIvSt w) [a]
            shuffleList [] = return []
            shuffleList [x] = return [x]
            shuffleList xs = do
                indices <- getRandoms (length xs)
                return $ shuffle xs (map (`mod` length xs) indices)

            shuffle :: [a] -> [Int] -> [a]
            shuffle [] _ = []
            shuffle [x] _ = [x]
            shuffle xs (idx : rest) =
                case splitAt idx xs of
                    (before, item : after) -> item : shuffle (before ++ after) rest
                    _ -> xs
            shuffle xs [] = xs
