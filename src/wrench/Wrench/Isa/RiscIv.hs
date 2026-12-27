{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | Inspired by https://riscv.org/wp-content/uploads/2017/05/riscv-spec-v2.2.pdf
module Wrench.Isa.RiscIv (
    RiscIvIsa (..),
    RiscIvSt (..),
    Register (..),
    MemRef (..),
) where

import Data.Bits (bit, shiftL, shiftR, (.&.), (.|.))
import Data.Default
import Data.Text qualified as T
import Relude
import Relude.Extra
import Text.Megaparsec (choice, getOffset, setOffset)
import Text.Megaparsec.Char (char, hspace, string)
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
import Wrench.Machine.Word (fitSigned, i12, i13, i21, lShiftR, u20, u5)
import Wrench.Report
import Wrench.Report.View (withRenames)
import Wrench.Translator.Parser.Checked (checkedPrefixTable, checkedUniqueDispatch)
import Wrench.Translator.Parser.Misc (comma, constantRef, eol', reference, referenceWithDirective, wordLiteral)
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types

-- * ISA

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

data RiscIvIsa w l
    = -- | Add immediate: rd = rs1 + k
      Addi {rd, rs1 :: Register, k :: l}
    | -- | Add: rd = rs1 + rs2
      Add {rd, rs1, rs2 :: Register}
    | -- | Subtract: rd = rs1 - rs2
      Sub {rd, rs1, rs2 :: Register}
    | -- | Multiply: rd = rs1 * rs2
      Mul {rd, rs1, rs2 :: Register}
    | -- | Multiply high: rd = (rs1 * rs2) >> (word size)
      Mulh {rd, rs1, rs2 :: Register}
    | -- | Divide: rd = rs1 / rs2
      Div {rd, rs1, rs2 :: Register}
    | -- | Remainder: rd = rs1 % rs2
      Rem {rd, rs1, rs2 :: Register}
    | -- | Logical shift left: rd = rs1 << rs2 (5 bit)
      Sll {rd, rs1, rs2 :: Register}
    | -- | Logical shift right: rd = rs1 >> rs2 (5 bit)
      Srl {rd, rs1, rs2 :: Register}
    | -- | Arithmetic shift right: rd = rs1 >> rs2 (5 bit)
      Sra {rd, rs1, rs2 :: Register}
    | -- | Bitwise AND: rd = rs1 & rs2
      And {rd, rs1, rs2 :: Register}
    | -- | Bitwise OR: rd = rs1 | rs2
      Or {rd, rs1, rs2 :: Register}
    | -- | Bitwise XOR: rd = rs1 ^ rs2
      Xor {rd, rs1, rs2 :: Register}
    | -- | Set less than immediate: rd = (rs1 < k) ? 1 : 0
      Slti {rd, rs1 :: Register, k :: l}
    | -- | Logical shift left immediate: rd = rs1 << k (5 bit)
      Slli {rd, rs1 :: Register, k :: l}
    | -- | Logical shift right immediate: rd = rs1 >>> k (5 bit)
      Srli {rd, rs1 :: Register, k :: l}
    | -- | Arithmetic shift right immediate: rd = rs1 >> k (5 bit)
      Srai {rd, rs1 :: Register, k :: l}
    | -- | Bitwise AND immediate: rd = rs1 & k
      Andi {rd, rs1 :: Register, k :: l}
    | -- | Bitwise OR immediate: rd = rs1 | k
      Ori {rd, rs1 :: Register, k :: l}
    | -- | Bitwise XOR immediate: rd = rs1 ^ k
      Xori {rd, rs1 :: Register, k :: l}
    | -- | Move: rd = rs
      Mv {rd, rs :: Register}
    | -- | Store word: M[offsetRs1] = rs2
      Sw {rs2 :: Register, offsetRs1 :: MemRef w}
    | -- | Store byte: M[offsetRs1] = rs2 (lower 8 bits)
      Sb {rs2 :: Register, offsetRs1 :: MemRef w}
    | -- | Load upper immediate: rd = k << 12
      Lui {rd :: Register, k :: l}
    | -- | Load word: rd = M[offsetRs1]
      Lw {rd :: Register, offsetRs1 :: MemRef w}
    | -- | Load byte (sign-extended): rd = signext(M[offsetRs1][7:0])
      Lb {rd :: Register, offsetRs1 :: MemRef w}
    | -- | Jump: PC = PC + k
      J {k :: l}
    | -- | Jump and Link: rd = PC + 4, PC += k
      Jal {rd :: Register, k :: l}
    | -- | Jump and link register: rd = PC + 4, PC = rs1 + k
      Jalr {rd, rs1 :: Register, k :: l}
    | -- | Branch if equal to zero: if rs1 == 0 then PC += k
      Beqz {rs1 :: Register, k :: l}
    | -- | Branch if not equal to zero: if rs1 /= 0 then PC += k
      Bnez {rs1 :: Register, k :: l}
    | -- | Branch if less than: if rs1 < rs2 then PC += k
      Blt {rs1, rs2 :: Register, k :: l}
    | -- | Branch if greater than or equal: if rs1 >= rs2 then PC += k
      Bge {rs1, rs2 :: Register, k :: l}
    | -- | Branch if less than (unsigned): if rs1 < rs2 then PC += k
      Bltu {rs1, rs2 :: Register, k :: l}
    | -- | Branch if greater than or equal (unsigned): if rs1 >= rs2 then PC += k
      Bgeu {rs1, rs2 :: Register, k :: l}
    | -- | Branch if equal: if rs1 == rs2 then PC += k
      Beq {rs1, rs2 :: Register, k :: l}
    | -- | Branch if not equal: if rs1 /= rs2 then PC += k
      Bne {rs1, rs2 :: Register, k :: l}
    | -- | Halt the machine
      Halt
    deriving (Show)

-- * Parser

-- | Assembly names of the registers, in parser order (@s10@ before @s1@).
registerNames :: [(Text, Register)]
registerNames =
    $( checkedPrefixTable
        [ ("zero", [|Zero|])
        , ("ra", [|Ra|])
        , ("sp", [|Sp|])
        , ("gp", [|Gp|])
        , ("tp", [|Tp|])
        , ("t0", [|T0|])
        , ("t1", [|T1|])
        , ("t2", [|T2|])
        , ("s0", [|S0Fp|])
        , ("fp", [|S0Fp|])
        , ("s10", [|S10|])
        , ("s11", [|S11|])
        , ("s1", [|S1|])
        , ("a0", [|A0|])
        , ("a1", [|A1|])
        , ("a2", [|A2|])
        , ("a3", [|A3|])
        , ("a4", [|A4|])
        , ("a5", [|A5|])
        , ("a6", [|A6|])
        , ("a7", [|A7|])
        , ("s2", [|S2|])
        , ("s3", [|S3|])
        , ("s4", [|S4|])
        , ("s5", [|S5|])
        , ("s6", [|S6|])
        , ("s7", [|S7|])
        , ("s8", [|S8|])
        , ("s9", [|S9|])
        , ("t3", [|T3|])
        , ("t4", [|T4|])
        , ("t5", [|T5|])
        , ("t6", [|T6|])
        ]
     )

register :: Parser Register
register = choice [string (toString name) >> return r | (name, r) <- registerNames]

data MemRef w = MemRef {mrOffset :: w, mrReg :: Register} deriving (Show)

-- | Width of the signed offset field shared by the I-type (@lw@, @lb@) and
-- S-type (@sw@, @sb@) encodings.
memRefOffsetBits :: Int
memRefOffsetBits = 12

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
                , "-bit signed field of a 4 byte instruction, expected "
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
        regWithOffset = do
            operandPos <- getOffset
            offset <- wordLiteral
            void $ char '('
            mrReg <- register
            void $ char ')'
            mrOffset <- requireSignedField memRefOffsetBits operandPos offset
            return MemRef{mrOffset, mrReg}

instance CommentStart (RiscIvIsa _a _b) where
    commentStart = ";"

instance (IsWord w) => MnemonicParser (RiscIvIsa w (Ref w)) where
    mnemonic =
        hspace *> cmd <* eol' (commentStart @(RiscIvIsa _ _))
        where
            cmd =
                $( checkedUniqueDispatch
                    [ ("addi", [|\m -> cmd3args m Addi register register referenceWithDirective|])
                    , ("slti", [|\m -> cmd3args m Slti register register referenceWithDirective|])
                    , ("add", [|\m -> cmd3args m Add register register register|])
                    , ("sub", [|\m -> cmd3args m Sub register register register|])
                    , ("mul", [|\m -> cmd3args m Mul register register register|])
                    , ("mulh", [|\m -> cmd3args m Mulh register register register|])
                    , ("div", [|\m -> cmd3args m Div register register register|])
                    , ("rem", [|\m -> cmd3args m Rem register register register|])
                    , ("slli", [|\m -> cmd3args m Slli register register constantRef|])
                    , ("sll", [|\m -> cmd3args m Sll register register register|])
                    , ("srli", [|\m -> cmd3args m Srli register register constantRef|])
                    , ("srl", [|\m -> cmd3args m Srl register register register|])
                    , ("srai", [|\m -> cmd3args m Srai register register constantRef|])
                    , ("sra", [|\m -> cmd3args m Sra register register register|])
                    , ("andi", [|\m -> cmd3args m Andi register register referenceWithDirective|])
                    , ("and", [|\m -> cmd3args m And register register register|])
                    , ("ori", [|\m -> cmd3args m Ori register register referenceWithDirective|])
                    , ("or", [|\m -> cmd3args m Or register register register|])
                    , ("xori", [|\m -> cmd3args m Xori register register referenceWithDirective|])
                    , ("xor", [|\m -> cmd3args m Xor register register register|])
                    , ("mv", [|\m -> cmd2args m Mv register register|])
                    , ("sw", [|\m -> cmd2args m Sw register memRef|])
                    , ("sb", [|\m -> cmd2args m Sb register memRef|])
                    , ("lui", [|\m -> cmd2args m Lui register referenceWithDirective|])
                    , ("lw", [|\m -> cmd2args m Lw register memRef|])
                    , ("lb", [|\m -> cmd2args m Lb register memRef|])
                    , ("j", [|\m -> cmd1args m J reference|])
                    , ("jal", [|\m -> cmd2args m Jal register reference|])
                    , ("jalr", [|\m -> cmd3args m Jalr register register referenceWithDirective|])
                    , ("beqz", [|\m -> cmd2args m Beqz register reference|])
                    , ("bnez", [|\m -> cmd2args m Bnez register reference|])
                    , ("blt", [|\m -> cmd3args m Blt register register reference|])
                    , ("bge", [|\m -> cmd3args m Bge register register reference|])
                    , ("bltu", [|\m -> cmd3args m Bltu register register reference|])
                    , ("bgeu", [|\m -> cmd3args m Bgeu register register reference|])
                    , ("beq", [|\m -> cmd3args m Beq register register reference|])
                    , ("bne", [|\m -> cmd3args m Bne register register reference|])
                    , ("halt", [|\m -> string m >> return Halt|])
                    ]
                 )

instance (IsWord w) => DerefMnemonic (RiscIvIsa w) w where
    derefMnemonic f offset i =
        let iTypeErr m x = m <> ": I-type imm " <> x <> " is not in -2048..2047"
            shamtErr m x = m <> ": shift amount " <> x <> " is not in 0..31"
            uTypeErr m x = m <> ": U-type imm " <> x <> " is not in 0..1048575"
            bTypeErr m x = m <> ": B-type disp " <> x <> " is not in -4096..4095"
            jTypeErr m x = m <> ": J-type disp " <> x <> " is not in -1048576..1048575"
         in case i of
                J{k} -> J $ resolveRef (i21 (jTypeErr "j") . subtract offset) f k
                Jal{rd, k} -> Jal rd $ resolveRef (i21 (jTypeErr "jal") . subtract offset) f k
                Jalr{rd, rs1, k} -> Jalr{rd, rs1, k = resolveRef (i12 (iTypeErr "jalr")) f k}
                Addi{rd, rs1, k} -> Addi{rd, rs1, k = resolveRef (i12 (iTypeErr "addi")) f k}
                Slti{rd, rs1, k} -> Slti{rd, rs1, k = resolveRef (i12 (iTypeErr "slti")) f k}
                Slli{rd, rs1, k} -> Slli{rd, rs1, k = resolveRef (u5 (shamtErr "slli")) f k}
                Srli{rd, rs1, k} -> Srli{rd, rs1, k = resolveRef (u5 (shamtErr "srli")) f k}
                Srai{rd, rs1, k} -> Srai{rd, rs1, k = resolveRef (u5 (shamtErr "srai")) f k}
                Andi{rd, rs1, k} -> Andi{rd, rs1, k = resolveRef (i12 (iTypeErr "andi")) f k}
                Ori{rd, rs1, k} -> Ori{rd, rs1, k = resolveRef (i12 (iTypeErr "ori")) f k}
                Xori{rd, rs1, k} -> Xori{rd, rs1, k = resolveRef (i12 (iTypeErr "xori")) f k}
                Add{rd, rs1, rs2} -> Add{rd, rs1, rs2}
                Sub{rd, rs1, rs2} -> Sub{rd, rs1, rs2}
                Mul{rd, rs1, rs2} -> Mul{rd, rs1, rs2}
                Mulh{rd, rs1, rs2} -> Mulh{rd, rs1, rs2}
                Div{rd, rs1, rs2} -> Div{rd, rs1, rs2}
                Rem{rd, rs1, rs2} -> Rem{rd, rs1, rs2}
                Sll{rd, rs1, rs2} -> Sll{rd, rs1, rs2}
                Srl{rd, rs1, rs2} -> Srl{rd, rs1, rs2}
                Sra{rd, rs1, rs2} -> Sra{rd, rs1, rs2}
                And{rd, rs1, rs2} -> And{rd, rs1, rs2}
                Or{rd, rs1, rs2} -> Or{rd, rs1, rs2}
                Xor{rd, rs1, rs2} -> Xor{rd, rs1, rs2}
                Mv{rd, rs} -> Mv{rd, rs}
                Sw{rs2, offsetRs1} -> Sw{rs2, offsetRs1}
                Sb{rs2, offsetRs1} -> Sb{rs2, offsetRs1}
                Lui{rd, k} -> Lui{rd, k = resolveRef (u20 (uTypeErr "lui")) f k}
                Lw{rd, offsetRs1} -> Lw{rd, offsetRs1}
                Lb{rd, offsetRs1} -> Lb{rd, offsetRs1}
                Beqz{rs1, k} -> Beqz rs1 $ resolveRef (i13 (bTypeErr "beqz") . subtract offset) f k
                Bnez{rs1, k} -> Bnez rs1 $ resolveRef (i13 (bTypeErr "bnez") . subtract offset) f k
                Blt{rs1, rs2, k} -> Blt rs1 rs2 $ resolveRef (i13 (bTypeErr "blt") . subtract offset) f k
                Bge{rs1, rs2, k} -> Bge rs1 rs2 $ resolveRef (i13 (bTypeErr "bge") . subtract offset) f k
                Bltu{rs1, rs2, k} -> Bltu rs1 rs2 $ resolveRef (i13 (bTypeErr "bltu") . subtract offset) f k
                Bgeu{rs1, rs2, k} -> Bgeu rs1 rs2 $ resolveRef (i13 (bTypeErr "bgeu") . subtract offset) f k
                Beq{rs1, rs2, k} -> Beq rs1 rs2 $ resolveRef (i13 (bTypeErr "beq") . subtract offset) f k
                Bne{rs1, rs2, k} -> Bne rs1 rs2 $ resolveRef (i13 (bTypeErr "bne") . subtract offset) f k
                Halt -> Halt

instance ByteSize (RiscIvIsa w l) where
    byteSize _ = 4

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

data RiscIvSt w = RiscIvSt
    { pc :: Int
    , mem :: IoMem (RiscIvIsa w w) w
    , regs :: HashMap Register w
    , stopped :: Bool
    , internalError :: Maybe Text
    }
    deriving (Show)

setPc :: forall w. Int -> State (RiscIvSt w) ()
setPc addr = modify $ \st -> st{pc = addr}

nextPc :: forall w. (ByteSizeT w) => State (RiscIvSt w) ()
nextPc = do
    RiscIvSt{pc} <- get
    setPc (pc + byteSizeT @w)

raiseInternalError :: Text -> State (RiscIvSt w) ()
raiseInternalError msg = modify $ \st -> st{internalError = Just msg}

getReg r = do
    RiscIvSt{regs} <- get
    case regs !? r of
        Just value -> return value
        Nothing -> do
            raiseInternalError $ "wrong register: " <> show r
            return def

setReg Zero _ = return ()
setReg r value = modify $ \st@RiscIvSt{regs} -> st{regs = insert r value regs}

getWord addr = do
    st@RiscIvSt{mem} <- get
    case readWord mem addr of
        Right (mem', w) -> do
            put st{mem = mem'}
            return w
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return def

setWord addr w = do
    st@RiscIvSt{mem} <- get
    case writeWord mem addr w of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

getByte addr = do
    st@RiscIvSt{mem} <- get
    case readByte mem addr of
        Right (mem', b) -> do
            put st{mem = mem'}
            return b
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return 0

setByte addr byte = do
    st@RiscIvSt{mem} <- get
    case writeByte mem addr byte of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

type instance MemOf (RiscIvSt w) = IoMem (RiscIvIsa w w) w

instance (IsWord w) => InitState (RiscIvSt w) where
    initState pc dump _randomGen =
        RiscIvSt
            { pc
            , mem = dump
            , regs = def
            , stopped = False
            , internalError = Nothing
            }

instance (IsWord w) => Inspectable (RiscIvSt w) where
    type WordOf (RiscIvSt w) = w
    type IsaOf (RiscIvSt w) = RiscIvIsa w w

    programCounter RiscIvSt{pc} = pc
    memoryDump RiscIvSt{mem} = mem
    ioStreams RiscIvSt{mem = IoMem{mIoStreams}} = mIoStreams
    isHalted RiscIvSt{stopped} = stopped

    views =
        withRenames
            [(show r, name) | r <- allRegisters, name : _ <- [asmNames r]]
            [ valueView name ("Register `" <> T.intercalate "`/`" (asmNames r) <> "`.") (fromMaybe 0 . (!? r) . regs . seState)
            | r <- allRegisters
            , name <- asmNames r
            ]
        where
            asmNames r = [n | (n, r') <- registerNames, r' == r]

instance (IsWord w) => Machine (RiscIvSt w) (RiscIvIsa w w) w where
    instructionFetch = do
        st <- get
        case st of
            RiscIvSt{stopped = True} -> return $ Left halted
            RiscIvSt{internalError = Just err} -> return $ Left err
            RiscIvSt{pc, mem} ->
                case readInstruction mem pc of
                    Left err -> return $ Left err
                    Right (mem', instruction) -> do
                        put st{mem = mem'}
                        return $ Right (pc, instruction)

    instructionExecute _pc instruction =
        case instruction of
            Addi{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' + k)
                nextPc
            Slti{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (if rs1' < k then 1 else 0)
                nextPc
            Slli{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' `shiftL` fromEnum k)
                nextPc
            Srli{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (lShiftR rs1' k)
                nextPc
            Srai{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' `shiftR` fromEnum k)
                nextPc
            Andi{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' .&. k)
                nextPc
            Ori{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' .|. k)
                nextPc
            Xori{rd, rs1, k} -> do
                rs1' <- getReg rs1
                setReg rd (rs1' `xor` k)
                nextPc
            Add{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (+)
            Sub{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (-)
            Mul{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (*)
            Mulh{rd, rs1, rs2} ->
                rOperation
                    rs1
                    rs2
                    rd
                    fromIntegral
                    fromIntegral
                    ( \(r1 :: Integer) r2 ->
                        let x = r1 * r2
                            shift = 8 * byteSizeT @w
                         in fromIntegral (x `shiftR` shift)
                    )
            Div{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id $ \r1 r2 -> case r2 of
                0 -> -1
                -1 | r1 == minBound -> r1
                _ -> quot r1 r2
            Rem{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id $ \r1 r2 -> case r2 of
                0 -> r1
                -1 | r1 == minBound -> 0
                _ -> rem r1 r2
            Sll{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (\r1 r2 -> r1 `shiftL` (fromEnum r2 .&. 0x1F))
            Srl{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (\r1 r2 -> lShiftR r1 (r2 .&. 0x1F))
            Sra{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (\r1 r2 -> r1 `shiftR` (fromEnum r2 .&. 0x1F))
            And{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (.&.)
            Or{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id (.|.)
            Xor{rd, rs1, rs2} -> rOperation rs1 rs2 rd id id xor
            Mv{rd, rs} -> do
                rs' <- getReg rs
                setReg rd rs'
                nextPc
            Sw{rs2, offsetRs1 = MemRef{mrOffset, mrReg}} -> do
                rs2' <- getReg rs2
                mrReg' <- getReg mrReg
                setWord (fromEnum (mrReg' + mrOffset)) rs2'
                nextPc
            Sb{rs2, offsetRs1 = MemRef{mrOffset, mrReg}} -> do
                rs2' <- getReg rs2
                mrReg' <- getReg mrReg
                setByte (fromEnum (mrReg' + mrOffset)) $ fromIntegral rs2'
                nextPc
            Lui{rd, k} -> do
                setReg rd (k `shiftL` 12)
                nextPc
            Lw{rd, offsetRs1 = MemRef{mrOffset, mrReg}} -> do
                rs1' <- getReg mrReg
                w <- getWord $ fromEnum (mrOffset + rs1')
                setReg rd w
                nextPc
            Lb{rd, offsetRs1 = MemRef{mrOffset, mrReg}} -> do
                rs1' <- getReg mrReg
                b <- getByte $ fromEnum (mrOffset + rs1')
                setReg rd (fromIntegral (fromIntegral b :: Int8))
                nextPc
            J{k} -> do
                RiscIvSt{pc} <- get
                setPc (pc + fromEnum k)
            Jal{rd, k} -> do
                RiscIvSt{pc} <- get
                setReg rd (toEnum pc + 4)
                setPc (pc + fromEnum k)
            Jalr{rd, rs1, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                setReg rd (toEnum pc + 4)
                setPc (fromEnum (rs1' + k))
            Beqz{rs1, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                if rs1' == 0
                    then setPc (pc + fromEnum k)
                    else nextPc
            Bnez{rs1, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                if rs1' /= 0
                    then setPc (pc + fromEnum k)
                    else nextPc
            Blt{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                rs2' <- getReg rs2
                if rs1' < rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Bge{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                rs2' <- getReg rs2
                if rs1' >= rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Bltu{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- fromSign <$> getReg rs1
                rs2' <- fromSign <$> getReg rs2
                if rs1' < rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Bgeu{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- fromSign <$> getReg rs1
                rs2' <- fromSign <$> getReg rs2
                if rs1' >= rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Beq{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                rs2' <- getReg rs2
                if rs1' == rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Bne{rs1, rs2, k} -> do
                RiscIvSt{pc} <- get
                rs1' <- getReg rs1
                rs2' <- getReg rs2
                if rs1' /= rs2'
                    then setPc (pc + fromEnum k)
                    else nextPc
            Halt -> modify $ \st -> st{stopped = True}
        where
            rOperation rs1 rs2 rd f1 f2 fd = do
                r1 <- f1 <$> getReg rs1
                r2 <- f2 <$> getReg rs2
                setReg rd (fd r1 r2)
                nextPc
