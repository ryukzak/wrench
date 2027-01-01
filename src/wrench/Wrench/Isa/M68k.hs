{-# LANGUAGE MultiWayIf #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- NOTE: http://wpage.unina.it/rcanonic/didattica/ce1/docs/68000.pdf

module Wrench.Isa.M68k (
    M68kIsa (..),
    Argument (..),
    Mode (..),
    M68kSt (..),
    IndexRegister (..),
    DataReg (..),
    dataRegisters,
    AddrReg (..),
) where

import Data.Bits (bit, complement, finiteBitSize, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.Default (Default, def)
import Relude
import Relude.Extra
import Relude.Unsafe qualified as Unsafe
import Text.Megaparsec (choice, getOffset, notFollowedBy, oneOf, setOffset, try)
import Text.Megaparsec.Char (alphaNumChar, char, hspace, hspace1, string)
import Wrench.Machine.Memory
import Wrench.Machine.Types
import Wrench.Machine.Word
import Wrench.Report
import Wrench.Report.View (withRenames)
import Wrench.Translator.Parser.Misc
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types

data Mode
    = Long
    | Byte
    deriving (Eq, Show)

longMode = void (string ".l") >> return Long

byteMode = void (string ".b") >> return Byte

data DataReg = D0 | D1 | D2 | D3 | D4 | D5 | D6 | D7
    deriving (Eq, Generic, Read, Show)

instance Hashable DataReg

dataRegisters :: [DataReg]
dataRegisters = [D0, D1, D2, D3, D4, D5, D6, D7]

instance (Default w) => Default (HashMap DataReg w) where
    def = fromList $ map (,def) dataRegisters

data AddrReg = A0 | A1 | A2 | A3 | A4 | A5 | A6 | A7
    deriving (Eq, Generic, Read, Show)

instance Hashable AddrReg

addrRegisters :: [AddrReg]
addrRegisters = [A0, A1, A2, A3, A4, A5, A6, A7]

instance (Default w) => Default (HashMap AddrReg w) where
    def = fromList $ map (,def) addrRegisters

data IndexRegister = AddrIndex AddrReg | DataIndex DataReg
    deriving (Eq, Show)

-- | Note that for (A0)+ and −(A0), the actual increment or decrement value is dependent on the operand size: a byte access adjusts the address register by 1, a word by 2, and a long by 4.
data Argument w l
    = DirectDataReg DataReg
    | DirectAddrReg AddrReg
    | -- | Address with a 16-bit signed offset, e.g. 16(A0)
      -- TODO: Register indirect with index register & 8-bit signed offset e.g. 8(A0,D0) or 8(A0,A1)
      IndirectAddrReg Int AddrReg (Maybe IndexRegister)
    | -- | Address with pre-decrement, e.g. −(A0)
      IndirectAddrRegPreDecrement AddrReg
    | -- | Address with post-increment, e.g. (A0)+
      IndirectAddrRegPostIncrement AddrReg
    | Immediate l
    deriving (Eq, Show)

-- | The 'M68kIsa' type represents the instruction set architecture for the M68k machine.
-- Each constructor corresponds to a specific instruction.
data M68kIsa w l
    = Move {mode :: Mode, src, dst :: Argument w l}
    | MoveA {mode :: Mode, src, dst :: Argument w l}
    | Not {mode :: Mode, dst :: Argument w l}
    | Neg {mode :: Mode, dst :: Argument w l}
    | Clr {mode :: Mode, dst :: Argument w l}
    | And {mode :: Mode, src, dst :: Argument w l}
    | Or {mode :: Mode, src, dst :: Argument w l}
    | Xor {mode :: Mode, src, dst :: Argument w l}
    | Add {mode :: Mode, src, dst :: Argument w l}
    | Sub {mode :: Mode, src, dst :: Argument w l}
    | Mul {mode :: Mode, src, dst :: Argument w l}
    | Div {mode :: Mode, src, dst :: Argument w l}
    | Cmp {mode :: Mode, src, dst :: Argument w l}
    | Asl {mode :: Mode, src, dst :: Argument w l}
    | Asr {mode :: Mode, src, dst :: Argument w l}
    | Lsl {mode :: Mode, src, dst :: Argument w l}
    | Lsr {mode :: Mode, src, dst :: Argument w l}
    | Jmp {ref :: l}
    | Bcc {ref :: l}
    | Bcs {ref :: l}
    | Beq {ref :: l}
    | Bne {ref :: l}
    | Blt {ref :: l}
    | Bgt {ref :: l}
    | Ble {ref :: l}
    | Bge {ref :: l}
    | Bmi {ref :: l}
    | Bpl {ref :: l}
    | Bvc {ref :: l}
    | Bvs {ref :: l}
    | Jsr {ref :: l}
    | Rts
    | Link {addrReg :: AddrReg, offset :: Int}
    | Unlk {addrReg :: AddrReg}
    | Halt
    deriving (Eq, Show)

instance CommentStart (M68kIsa w l) where
    commentStart = ";"

instance (IsWord w) => MnemonicParser (M68kIsa w (Ref w)) where
    mnemonic =
        choice
            [ cmd2args "move" Move (longMode <|> byteMode) src dst
            , cmd2args "movea" MoveA longMode srcMovea addrRegister
            , cmd1args "not" Not (longMode <|> byteMode) dst
            , cmd1args "neg" Neg (longMode <|> byteMode) dst
            , cmd1args "clr" Clr (longMode <|> byteMode) dst
            , cmd2args "and" And (longMode <|> byteMode) src dst
            , cmd2args "or" Or (longMode <|> byteMode) src dst
            , cmd2args "xor" Xor (longMode <|> byteMode) src dst
            , cmd2args "add" Add (longMode <|> byteMode) src dst
            , cmd2args "sub" Sub (longMode <|> byteMode) src dst
            , cmd2args "mul" Mul (longMode <|> byteMode) src dst
            , cmd2args "div" Div (longMode <|> byteMode) src dst
            , cmd2args "cmp" Cmp (longMode <|> byteMode) src dst
            , cmd2args "asl" Asl (longMode <|> byteMode) shiftCount dst
            , cmd2args "asr" Asr (longMode <|> byteMode) shiftCount dst
            , cmd2args "lsl" Lsl (longMode <|> byteMode) shiftCount dst
            , cmd2args "lsr" Lsr (longMode <|> byteMode) shiftCount dst
            , branchCmd "jmp" Jmp reference
            , branchCmd "bcc" Bcc reference
            , branchCmd "bcs" Bcs reference
            , branchCmd "beq" Beq reference
            , branchCmd "bne" Bne reference
            , branchCmd "blt" Blt reference
            , branchCmd "bgt" Bgt reference
            , branchCmd "ble" Ble reference
            , branchCmd "bge" Bge reference
            , branchCmd "bmi" Bmi reference
            , branchCmd "bpl" Bpl reference
            , branchCmd "bvc" Bvc reference
            , branchCmd "bvs" Bvs reference
            , branchCmd "jsr" Jsr reference
            , cmd0args "rts" Rts
            , do
                addrReg <- try $ do
                    void $ string "link"
                    hspace1
                    addrRegister'
                hspace >> comma >> hspace
                operandPos <- getOffset
                offset <- optional intLiteral
                displacement <- maybe (return 0) (requireDisplacement displacementBits operandPos) offset
                eol' ";"
                return $ Link addrReg displacement
            , try $ do
                void $ string "unlk"
                hspace1
                addrReg <- addrRegister'
                eol' ";"
                return $ Unlk addrReg
            , cmd0args "halt" Halt
            ]
        where
            -- Generic source for instructions where Address Register Direct
            -- is *not* a valid mode (move, add, sub, cmp, mul, div, logical
            -- ops, shifts). @immidiate@ refuses register-shaped tokens, so
            -- @move.l A2, D0@ produces a clean parse error instead of
            -- silently consuming @A2@ as a label (issue #143).
            src = dataRegister <|> allIndirectAddr <|> immidiate
            -- @movea@ is the one instruction that legitimately takes An as
            -- source (e.g. @movea.l A2, A0@), so it gets a wider source.
            srcMovea = dataRegister <|> addrRegister <|> allIndirectAddr <|> immidiate
            dst = dataRegister <|> allIndirectAddr
            shiftCount = dataRegister <|> (Immediate <$> constantRef)

cmd0args :: String -> M68kIsa w (Ref w) -> Parser (M68kIsa w (Ref w))
cmd0args mnemonic constructor = try $ do
    void $ string mnemonic
    eol' ";"
    return constructor

cmd1args ::
    String
    -> (Mode -> a -> M68kIsa w (Ref w))
    -> Parser Mode
    -> Parser a
    -> Parser (M68kIsa w (Ref w))
cmd1args mnemonic constructor modeP dstP = try $ do
    m <- do
        void $ string mnemonic
        m <- modeP
        hspace1
        return m
    a <- dstP
    eol' ";"
    return $ constructor m a

cmd2args ::
    String
    -> (Mode -> a -> b -> M68kIsa w (Ref w))
    -> Parser Mode
    -> Parser a
    -> Parser b
    -> Parser (M68kIsa w (Ref w))
cmd2args mnemonic constructor modeP srcP dstP = do
    m <- try $ do
        void $ string mnemonic
        m <- modeP
        hspace1
        return m
    a <- srcP
    comma
    b <- dstP
    eol' ";"
    return $ constructor m a b

branchCmd mnemonic constructor ref = do
    try $ do
        void $ string mnemonic
        hspace1
    a <- ref
    eol' ";"
    return $ constructor a

dataRegister' = try $ do
    void (string "D")
    n <- oneOf ['0' .. '7']
    return $ Unsafe.read ['D', n]

dataRegister = DirectDataReg <$> dataRegister'

addrRegister' = try $ do
    void (string "A")
    n <- oneOf ['0' .. '7']
    return $ Unsafe.read ['A', n]

addrRegister = DirectAddrReg <$> addrRegister'

-- | @d(An)@ and @link@ have a whole extension word for the displacement.
displacementBits :: Int
displacementBits = 16

-- | @d(An, Xn)@ shares a brief extension word with its index register, which
-- leaves the displacement a byte -- see the note on 'Argument'.
indexedDisplacementBits :: Int
indexedDisplacementBits = 8

requireDisplacement :: Int -> Int -> Int -> Parser Int
requireDisplacement fieldBits operandPos value
    | lo <= toInteger value && toInteger value <= hi = return value
    | otherwise = do
        setOffset operandPos
        fail $
            concat
                [ "displacement "
                , show value
                , " doesn't fit the "
                , show fieldBits
                , "-bit signed field of an extension word, expected "
                , show lo
                , ".."
                , show hi
                ]
    where
        hi = bit (fieldBits - 1) - 1 :: Integer
        lo = negate (bit (fieldBits - 1)) :: Integer

indirectAddrRegister = do
    (operandPos, offset, n, index) <- try $ do
        operandPos <- getOffset
        offset <- optional intLiteral
        void (string "(")
        hspace
        void (string "A")
        n <- oneOf ['0' .. '7']
        hspace
        index <- optional $ do
            void (string ",")
            hspace
            choice [DataIndex <$> dataRegister', AddrIndex <$> addrRegister']
        void (string ")")
        return (operandPos, offset, n, index)
    displacement <- case (offset, index) of
        (Nothing, _) -> return 0
        (Just value, Nothing) -> requireDisplacement displacementBits operandPos value
        (Just value, Just _) -> requireDisplacement indexedDisplacementBits operandPos value
    return $ IndirectAddrReg displacement (Unsafe.read ['A', n]) index

indirectAddrRegPreDecrement = try $ do
    void (string "-(")
    hspace
    void (string "A")
    n <- oneOf ['0' .. '7']
    hspace
    void (string ")")
    return $ IndirectAddrRegPreDecrement $ Unsafe.read ['A', n]

indirectAddrRegPostIncrement = try $ do
    void (string "(")
    hspace
    void (string "A")
    n <- oneOf ['0' .. '7']
    hspace
    void (string ")+")
    return $ IndirectAddrRegPostIncrement $ Unsafe.read ['A', n]

allIndirectAddr = indirectAddrRegPreDecrement <|> indirectAddrRegPostIncrement <|> indirectAddrRegister

-- | A bare register name (e.g. @A2@, @D3@) at the start of the input.
--   Used as a negative guard so @immidiate@ refuses to consume register
--   names as labels.
registerLikeName :: Parser ()
registerLikeName = try $ do
    void (oneOf ['A', 'D'])
    void (oneOf ['0' .. '7'])
    notFollowedBy (alphaNumChar <|> char '_')

immidiate :: (IsWord w) => Parser (Argument w (Ref w))
immidiate = do
    notFollowedBy registerLikeName
    Immediate <$> reference

instance (IsWord w) => DerefMnemonic (M68kIsa w) w where
    derefMnemonic f _offset i =
        let modeSuffix Long = ".l"
            modeSuffix Byte = ".b"
            shiftCountErr mnemonic x = mnemonic <> ": shift count " <> x <> " is not in 0..31"
            byteImmErr mnemonic x = mnemonic <> ".b: immediate " <> x <> " is not in -128..255"
            -- A byte-mode operation reads one byte of its immediate, so a wider
            -- value has nowhere to go.
            derefSrc mnemonic Byte (Immediate l) = Immediate $ resolveRef (b8 (byteImmErr mnemonic)) f l
            derefSrc _ _ arg = derefArg arg
            derefShiftCount mnemonic mode (Immediate l) =
                Immediate $ resolveRef (u5 (shiftCountErr (mnemonic <> modeSuffix mode))) f l
            derefShiftCount _ _ arg = derefArg arg
            derefArg (DirectDataReg r) = DirectDataReg r
            derefArg (DirectAddrReg r) = DirectAddrReg r
            derefArg (IndirectAddrReg offset r index) = IndirectAddrReg offset r index
            derefArg (IndirectAddrRegPreDecrement r) = IndirectAddrRegPreDecrement r
            derefArg (IndirectAddrRegPostIncrement r) = IndirectAddrRegPostIncrement r
            derefArg (Immediate l) = Immediate $ resolveRef Right f l
         in case i of
                Move{mode, src, dst} -> Move mode (derefSrc "move" mode src) (derefArg dst)
                MoveA{mode, src, dst} -> MoveA mode (derefArg src) (derefArg dst)
                Not{mode, dst} -> Not mode (derefArg dst)
                Neg{mode, dst} -> Neg mode (derefArg dst)
                Clr{mode, dst} -> Clr mode (derefArg dst)
                And{mode, src, dst} -> And mode (derefSrc "and" mode src) (derefArg dst)
                Or{mode, src, dst} -> Or mode (derefSrc "or" mode src) (derefArg dst)
                Xor{mode, src, dst} -> Xor mode (derefSrc "xor" mode src) (derefArg dst)
                Add{mode, src, dst} -> Add mode (derefSrc "add" mode src) (derefArg dst)
                Sub{mode, src, dst} -> Sub mode (derefSrc "sub" mode src) (derefArg dst)
                Mul{mode, src, dst} -> Mul mode (derefSrc "mul" mode src) (derefArg dst)
                Div{mode, src, dst} -> Div mode (derefSrc "div" mode src) (derefArg dst)
                Cmp{mode, src, dst} -> Cmp mode (derefSrc "cmp" mode src) (derefArg dst)
                Asl{mode, src, dst} -> Asl mode (derefShiftCount "asl" mode src) (derefArg dst)
                Asr{mode, src, dst} -> Asr mode (derefShiftCount "asr" mode src) (derefArg dst)
                Lsl{mode, src, dst} -> Lsl mode (derefShiftCount "lsl" mode src) (derefArg dst)
                Lsr{mode, src, dst} -> Lsr mode (derefShiftCount "lsr" mode src) (derefArg dst)
                Jmp{ref} -> Jmp (resolveRef Right f ref)
                Bcc{ref} -> Bcc (resolveRef Right f ref)
                Bcs{ref} -> Bcs (resolveRef Right f ref)
                Beq{ref} -> Beq (resolveRef Right f ref)
                Bne{ref} -> Bne (resolveRef Right f ref)
                Blt{ref} -> Blt (resolveRef Right f ref)
                Bgt{ref} -> Bgt (resolveRef Right f ref)
                Ble{ref} -> Ble (resolveRef Right f ref)
                Bge{ref} -> Bge (resolveRef Right f ref)
                Bmi{ref} -> Bmi (resolveRef Right f ref)
                Bpl{ref} -> Bpl (resolveRef Right f ref)
                Bvc{ref} -> Bvc (resolveRef Right f ref)
                Bvs{ref} -> Bvs (resolveRef Right f ref)
                Jsr{ref} -> Jsr (resolveRef Right f ref)
                Rts -> Rts
                Link{addrReg, offset} -> Link addrReg offset
                Unlk{addrReg} -> Unlk addrReg
                Halt -> Halt

instance (ByteSizeT w) => ByteSize (Argument w l) where
    byteSize (DirectDataReg _) = 0
    byteSize (DirectAddrReg _) = 0
    byteSize (IndirectAddrReg{}) = 2
    byteSize (IndirectAddrRegPreDecrement _) = 0
    byteSize (IndirectAddrRegPostIncrement _) = 0
    byteSize (Immediate _) = byteSizeT @w

instance (ByteSizeT w) => ByteSize (M68kIsa w l) where
    byteSize (Move _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (MoveA _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Not _mode dst) = 2 + byteSize dst
    byteSize (Neg _mode dst) = 2 + byteSize dst
    byteSize (Clr _mode dst) = 2 + byteSize dst
    byteSize (And _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Or _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Xor _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Add _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Sub _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Mul _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Div _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Cmp _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Asl _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Asr _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Lsl _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Lsr _mode src dst) = 2 + byteSize src + byteSize dst
    byteSize (Jmp _) = 6
    byteSize (Bcc _) = 6
    byteSize (Bcs _) = 6
    byteSize (Beq _) = 6
    byteSize (Bne _) = 6
    byteSize (Blt _) = 6
    byteSize (Bgt _) = 6
    byteSize (Ble _) = 6
    byteSize (Bge _) = 6
    byteSize (Bmi _) = 6
    byteSize (Bpl _) = 6
    byteSize (Bvc _) = 6
    byteSize (Bvs _) = 6
    byteSize (Jsr _) = 6
    byteSize Rts = 2
    byteSize Link{} = 2 + 2
    byteSize Unlk{} = 2
    byteSize Halt = 2

data M68kSt w = M68kSt
    { pc :: Int
    , dataRegs :: HashMap DataReg w
    , addrRegs :: HashMap AddrReg w
    , mem :: IoMem (M68kIsa w w) w
    , stopped :: Bool
    , internalError :: Maybe Text
    , nFlag, zFlag, vFlag, cFlag :: Bool
    }
    deriving (Show)

setPc :: forall w. Int -> State (M68kSt w) ()
setPc addr = modify $ \st -> st{pc = addr}

getPc :: State (M68kSt w) Int
getPc = get >>= \st -> return $ pc st

raiseInternalError :: Text -> State (M68kSt w) ()
raiseInternalError msg = modify $ \st@M68kSt{internalError} -> st{internalError = internalError <|> Just msg}

type instance MemOf (M68kSt w) = IoMem (M68kIsa w w) w

instance (IsWord w) => InitState (M68kSt w) where
    initState _config pc dump _randomGen =
        M68kSt
            { pc
            , dataRegs = def
            , addrRegs = def
            , mem = dump
            , stopped = False
            , internalError = Nothing
            , nFlag = False
            , zFlag = True
            , vFlag = False
            , cFlag = False
            }

instance (IsWord w) => Inspectable (M68kSt w) where
    type WordOf (M68kSt w) = w
    type IsaOf (M68kSt w) = M68kIsa w w

    programCounter M68kSt{pc} = pc
    memoryDump M68kSt{mem} = mem
    ioStreams M68kSt{mem = IoMem{mIoStreams}} = mIoStreams
    isHalted M68kSt{stopped} = stopped
    views =
        withRenames [("SR", "flags")] $
            flagsView
                "flags"
                "Flags `NZVC`: set flags as letters (`-Z--`) or bits (`0100`)."
                [ ("N", "Negative", nFlag . seState)
                , ("Z", "Zero", zFlag . seState)
                , ("V", "Overflow", vFlag . seState)
                , ("C", "Carry", cFlag . seState)
                ]
                <> [ valueView (show r) ("Data register `" <> show r <> "`.") (fromMaybe 0 . (!? r) . dataRegs . seState)
                   | r <- dataRegisters
                   ]
                <> [ valueView (show r) ("Address register `" <> show r <> "`.") (fromMaybe 0 . (!? r) . addrRegs . seState)
                   | r <- addrRegisters
                   ]

indirectAddr f r index = do
    M68kSt{addrRegs, dataRegs} <- get
    let offset = fromEnum $ case index of
            Just (DataIndex r) -> fromMaybe (error $ "invalid register: " <> show r) $ dataRegs !? r
            Just (AddrIndex r) -> fromMaybe (error $ "invalid register: " <> show r) $ addrRegs !? r
            Nothing -> 0
    case addrRegs !? r of
        Just addr -> return $ offset + f (fromEnum addr)
        Nothing -> error $ "Invalid register: " <> show r

readMemoryWord addr = do
    st@M68kSt{mem} <- get
    case readWord mem addr of
        Right (mem', w) -> do
            put st{mem = mem'}
            return w
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return def

writeMemoryWord addr w = do
    st@M68kSt{mem} <- get
    case writeWord mem addr w of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

fetchWord :: (IsWord w) => Argument w w -> State (M68kSt w) w
fetchWord (DirectDataReg r) = do
    M68kSt{dataRegs} <- get
    return $ fromMaybe (error $ "invalid register: " <> show r) (dataRegs !? r)
fetchWord (DirectAddrReg r) = do
    M68kSt{addrRegs} <- get
    return $ fromMaybe (error $ "invalid register: " <> show r) (addrRegs !? r)
fetchWord (IndirectAddrReg offset r index) = do
    addr <- indirectAddr (+ offset) r index
    readMemoryWord addr
fetchWord (IndirectAddrRegPreDecrement r) = do
    addr <- indirectAddr (\a -> a - 4) r Nothing
    storeWord (DirectAddrReg r) $ toEnum addr
    readMemoryWord addr
fetchWord (IndirectAddrRegPostIncrement r) = do
    addr <- indirectAddr id r Nothing
    w <- readMemoryWord addr
    storeWord (DirectAddrReg r) $ toEnum (addr + 4)
    return w
fetchWord (Immediate v) = return v

storeWord :: (IsWord w) => Argument w w -> w -> State (M68kSt w) ()
storeWord (DirectDataReg r) v = modify $ \st@M68kSt{dataRegs} -> st{dataRegs = insert r v dataRegs}
storeWord (DirectAddrReg r) v = modify $ \st@M68kSt{addrRegs} -> st{addrRegs = insert r v addrRegs}
storeWord (IndirectAddrReg offset r index) v = do
    addr <- indirectAddr (+ offset) r index
    writeMemoryWord addr v
storeWord (IndirectAddrRegPreDecrement r) v = do
    addr <- indirectAddr (\a -> a - 4) r Nothing
    storeWord (DirectAddrReg r) $ toEnum addr
    writeMemoryWord addr v
storeWord (IndirectAddrRegPostIncrement r) v = do
    addr <- indirectAddr id r Nothing
    storeWord (DirectAddrReg r) $ toEnum (addr + 4)
    writeMemoryWord addr v
storeWord arg _ = error $ "can not store word: " <> show arg

readMemoryByte addr = do
    st@M68kSt{mem} <- get
    case readByte mem addr of
        Right (mem', b) -> do
            put st{mem = mem'}
            return $ toSign b
        Left err -> do
            raiseInternalError $ "memory access error: " <> err
            return def

writeMemoryByte addr b = do
    st@M68kSt{mem} <- get
    case writeByte mem addr (fromSign b) of
        Right mem' -> do
            put st{mem = mem'}
        Left err -> raiseInternalError $ "memory access error: " <> err

fetchByte :: (IsWord w) => Argument w w -> State (M68kSt w) Int8
fetchByte (DirectDataReg r) = do
    M68kSt{dataRegs} <- get
    return $ maybe (error $ "invalid register: " <> show r) (fromInteger . toInteger) (dataRegs !? r)
fetchByte (IndirectAddrReg offset r index) = do
    addr <- indirectAddr (+ offset) r index
    readMemoryByte addr
fetchByte (IndirectAddrRegPreDecrement r) = do
    addr <- indirectAddr (subtract 1) r Nothing
    storeWord (DirectAddrReg r) $ toEnum addr
    readMemoryByte addr
fetchByte (IndirectAddrRegPostIncrement r) = do
    addr <- indirectAddr id r Nothing
    b <- readMemoryByte addr
    storeWord (DirectAddrReg r) $ toEnum (addr + 1)
    return b
fetchByte (Immediate v) = return $ fromInteger $ toInteger v
fetchByte arg = error $ "can not fetch byte: " <> show arg

storeByte :: forall w. (IsWord w) => Argument w w -> Int8 -> State (M68kSt w) ()
storeByte (DirectDataReg r) v = do
    st@M68kSt{dataRegs} <- get
    let w = fromMaybe (error $ "invalid register: " <> show r) $ dataRegs !? r
        w' = (w .&. 0xFFFFFF00) .|. fromIntegral (fromSign v)
    put st{dataRegs = insert r w' dataRegs}
storeByte (IndirectAddrReg offset r index) v = do
    addr <- indirectAddr (+ offset) r index
    writeMemoryByte addr v
storeByte (IndirectAddrRegPreDecrement r) v = do
    addr <- indirectAddr (subtract 1) r Nothing
    storeWord (DirectAddrReg r) $ toEnum addr
    writeMemoryByte addr v
storeByte (IndirectAddrRegPostIncrement r) v = do
    addr <- indirectAddr id r Nothing
    storeWord (DirectAddrReg r) $ toEnum (addr + 1)
    writeMemoryByte addr v
storeByte (Immediate _) _ = error "impossible to store into immediate destination"
storeByte arg _ = error $ "can not store byte: " <> show arg

-- | A destination that is read and then written is read through 'rmwRead'
-- and written through 'rmwWrite', so both reach the same address and the
-- address register moves once: @-(An)@ on the read, @(An)+@ on the write.
rmwRead :: Argument w l -> Argument w l
rmwRead (IndirectAddrRegPostIncrement r) = IndirectAddrReg 0 r Nothing
rmwRead arg = arg

rmwWrite :: Argument w l -> Argument w l
rmwWrite (IndirectAddrRegPreDecrement r) = IndirectAddrReg 0 r Nothing
rmwWrite arg = arg

instance (IsWord w) => Machine (M68kSt w) (M68kIsa w w) w where
    instructionFetch = do
        st <- get
        case st of
            M68kSt{stopped = True} -> return $ Left halted
            M68kSt{internalError = Just err} -> return $ Left err
            M68kSt{pc, mem} ->
                case readInstruction mem pc of
                    Left err -> return $ Left err
                    Right (mem', instruction) -> do
                        put st{mem = mem'}
                        return $ Right (pc, instruction)

    instructionExecute pc instruction = do
        case instruction of
            Move{mode = Long, src, dst} -> wordCmd1 src dst id
            Move{mode = Byte, src, dst} -> byteCmd1 src dst id
            MoveA{mode = Long, src, dst} -> do
                fetchWord src >>= storeWord dst
                clearVC
                nextPc
            MoveA{mode = Byte} -> error "not implemented"
            Not{mode = Long, dst} -> wordCmd1 (rmwRead dst) (rmwWrite dst) complement
            Not{mode = Byte, dst} -> byteCmd1 (rmwRead dst) (rmwWrite dst) complement
            Clr{mode = Long, dst} -> do
                storeWord dst 0
                modify $ \st -> st{nFlag = False, zFlag = True, vFlag = False, cFlag = False}
                nextPc
            Clr{mode = Byte, dst} -> do
                storeByte dst 0
                modify $ \st -> st{nFlag = False, zFlag = True, vFlag = False, cFlag = False}
                nextPc
            Neg{mode = Long, dst} -> do
                a <- fetchWord (rmwRead dst)
                let Ext{value, carry, overflow} = subExt 0 a
                storeWord (rmwWrite dst) value
                modify $ \st -> st{nFlag = value < 0, zFlag = value == 0, vFlag = overflow, cFlag = carry}
                nextPc
            Neg{mode = Byte, dst} -> do
                a <- fetchByte (rmwRead dst)
                let Ext{value, carry, overflow} = subExt 0 a
                storeByte (rmwWrite dst) value
                modify $ \st -> st{nFlag = value < 0, zFlag = value == 0, vFlag = overflow, cFlag = carry}
                nextPc
            And{mode = Long, src, dst} -> wordCmd2 src dst (.&.)
            And{mode = Byte, src, dst} -> byteCmd2 src dst (.&.)
            Or{mode = Long, src, dst} -> wordCmd2 src dst (.|.)
            Or{mode = Byte, src, dst} -> byteCmd2 src dst (.|.)
            Xor{mode = Long, src, dst} -> wordCmd2 src dst xor
            Xor{mode = Byte, src, dst} -> byteCmd2 src dst xor
            Add{mode = Long, src, dst} -> wordCmd2Ext src dst addExt
            Add{mode = Byte, src, dst} -> byteCmd2Ext src dst addExt
            Sub{mode = Long, src, dst} -> wordCmd2Ext src dst subExt
            Sub{mode = Byte, src, dst} -> byteCmd2Ext src dst subExt
            Mul{mode = Long, src, dst} -> wordCmd2Ext src dst mulExt
            Mul{mode = Byte, src, dst} -> byteCmd2Ext src dst mulExt
            Div{mode = Long, src, dst} -> do
                b <- fetchWord src
                a <- fetchWord (rmwRead dst)
                if
                    | b == 0 -> raiseInternalError "division by zero"
                    | a == minBound && b == -1 -> raiseInternalError "integer overflow"
                    | otherwise -> do
                        let result = a `div` b
                        storeWord (rmwWrite dst) result
                        logicFlags result
                        nextPc
            Div{mode = Byte, src, dst} -> do
                b <- fetchByte src
                a <- fetchByte (rmwRead dst)
                if
                    | b == 0 -> raiseInternalError "division by zero"
                    | a == minBound && b == -1 -> raiseInternalError "integer overflow"
                    | otherwise -> do
                        let result = a `div` b
                        storeByte (rmwWrite dst) result
                        logicFlags result
                        nextPc
            Cmp{mode = Long, src, dst} -> do
                a <- fetchWord dst
                b <- fetchWord src
                let Ext{value, overflow, carry} = subExt a b
                modify $ \st ->
                    st
                        { nFlag = value < 0
                        , zFlag = value == 0
                        , vFlag = overflow
                        , cFlag = carry
                        }
                nextPc
            Cmp{mode = Byte, src, dst} -> do
                a <- fetchByte dst
                b <- fetchByte src
                let Ext{value, overflow, carry} = subExt a b
                modify $ \st ->
                    st
                        { nFlag = value < 0
                        , zFlag = value == 0
                        , vFlag = overflow
                        , cFlag = carry
                        }
                nextPc
            Asl{mode = Long, src, dst} -> wordShift src dst (\d s -> shiftL d (fromEnum s)) lastBitOutLeft
            Asl{mode = Byte, src, dst} -> byteShift src dst (\d s -> shiftL d (fromEnum s)) lastBitOutLeft
            Asr{mode = Long, src, dst} -> wordShift src dst (\d s -> shiftR d (fromEnum s)) lastBitOutRight
            Asr{mode = Byte, src, dst} -> byteShift src dst (\d s -> shiftR d (fromEnum s)) lastBitOutRight
            Lsl{mode = Long, src, dst} -> wordShift src dst lShiftL lastBitOutLeft
            Lsl{mode = Byte, src, dst} -> byteShift src dst lShiftL lastBitOutLeft
            Lsr{mode = Long, src, dst} -> wordShift src dst lShiftR lastBitOutRight
            Lsr{mode = Byte, src, dst} -> byteShift src dst lShiftR lastBitOutRight
            Jmp{ref} -> branch ref True
            Bcc{ref} -> get >>= branch ref . not . cFlag
            Bcs{ref} -> get >>= branch ref . cFlag
            Beq{ref} -> get >>= branch ref . zFlag
            Bne{ref} -> get >>= branch ref . not . zFlag
            Blt{ref} -> get >>= branch ref . (\st -> nFlag st /= vFlag st)
            Bgt{ref} -> get >>= branch ref . (\st -> not (zFlag st) && (nFlag st == vFlag st))
            Ble{ref} -> get >>= branch ref . (\st -> zFlag st || (nFlag st /= vFlag st))
            Bge{ref} -> get >>= branch ref . (\st -> nFlag st == vFlag st)
            Bmi{ref} -> get >>= branch ref . nFlag
            Bpl{ref} -> get >>= branch ref . not . nFlag
            Bvc{ref} -> get >>= branch ref . not . vFlag
            Bvs{ref} -> get >>= branch ref . vFlag
            Jsr{ref} -> do
                nextPc
                pc <- getPc
                storeWord (IndirectAddrRegPreDecrement A7) $ toEnum pc
                setPc $ fromEnum ref
            Rts -> do
                pc <- fetchWord (IndirectAddrRegPostIncrement A7)
                setPc $ fromEnum pc
            Link{addrReg, offset} -> do
                fp <- fetchWord (DirectAddrReg addrReg)
                storeWord (IndirectAddrRegPreDecrement A7) fp

                sp <- fetchWord (DirectAddrReg A7)
                storeWord (DirectAddrReg addrReg) sp
                storeWord (DirectAddrReg A7) (sp + toEnum offset)

                nextPc
            Unlk{addrReg} -> do
                sp <- fetchWord (DirectAddrReg addrReg)
                storeWord (DirectAddrReg A7) sp

                fp <- fetchWord (IndirectAddrRegPostIncrement A7)
                storeWord (DirectAddrReg addrReg) fp

                nextPc
            Halt -> modify $ \st -> st{stopped = True}
        where
            nextPc = setPc (pc + byteSize instruction)
            branch addr True = setPc $ fromEnum addr
            branch _addr False = nextPc
            clearVC = modify $ \st -> st{vFlag = False, cFlag = False}
            logicFlags result = modify $ \st -> st{nFlag = result < 0, zFlag = result == 0, vFlag = False, cFlag = False}
            wordCmd1 src dst f = do
                a <- fetchWord src
                let result = f a
                storeWord dst result
                logicFlags result
                nextPc
            wordCmd2 src dst f = do
                b <- fetchWord src
                a <- fetchWord (rmwRead dst)
                let result = f a b
                storeWord (rmwWrite dst) result
                logicFlags result
                nextPc
            wordCmd2Ext src dst f = do
                b <- fetchWord src
                a <- fetchWord (rmwRead dst)
                let Ext{value, carry, overflow} = f a b
                storeWord (rmwWrite dst) value
                modify $ \st ->
                    st
                        { nFlag = value < 0
                        , zFlag = value == 0
                        , vFlag = overflow
                        , cFlag = carry
                        }
                nextPc
            byteCmd1 src dst f = do
                a <- fetchByte src
                let result = f a
                storeByte dst result
                logicFlags result
                nextPc
            byteCmd2 src dst f = do
                b <- fetchByte src
                a <- fetchByte (rmwRead dst)
                let result = f a b
                storeByte (rmwWrite dst) result
                logicFlags result
                nextPc
            wordShift src dst f carryBit = do
                b <- fetchWord src
                a <- fetchWord (rmwRead dst)
                let width = finiteBitSize a
                    requested = fromEnum (b .&. 0x3F)
                    shiftBy = min (fromIntegral width) (b .&. 0x3F)
                    result = f a shiftBy
                storeWord (rmwWrite dst) result
                modify $ \st -> st{nFlag = result < 0, zFlag = result == 0, vFlag = False, cFlag = shiftCarry carryBit a width requested}
                nextPc
            byteShift src dst f carryBit = do
                b <- fetchByte src
                a <- fetchByte (rmwRead dst)
                let width = finiteBitSize a
                    requested = fromEnum (b .&. 0x3F)
                    shiftBy = min (fromIntegral width) (b .&. 0x3F)
                    result = f a shiftBy
                storeByte (rmwWrite dst) result
                modify $ \st -> st{nFlag = result < 0, zFlag = result == 0, vFlag = False, cFlag = shiftCarry carryBit a width requested}
                nextPc
            byteCmd2Ext src dst f = do
                b <- fetchByte src
                a <- fetchByte (rmwRead dst)
                let Ext{value, carry, overflow} = f a b
                storeByte (rmwWrite dst) value
                modify $ \st ->
                    st
                        { nFlag = value < 0
                        , zFlag = value == 0
                        , vFlag = overflow
                        , cFlag = carry
                        }
                nextPc
            lastBitOutLeft width count = width - count
            lastBitOutRight _width count = count - 1

            shiftCarry lastBitOut a width count
                | count <= 0 || count > width = False
                | otherwise = testBit a (lastBitOut width count)
