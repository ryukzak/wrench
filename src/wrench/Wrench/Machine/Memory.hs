{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Wrench.Machine.Memory (
    sliceMem,
    Mem (..),
    Cell (..),
    Memory (..),
    readInstructions,
    WordParts (..),
    word32ToHex,
    hexAddr,
    hexAddrWidth,
    prepareDump,
    prettyDump,
    DumpStats (..),
    computeDumpStats,
) where

import Data.Bits (FiniteBits, finiteBitSize)
import Data.Default (Default, def)
import Data.Text qualified as T
import Numeric (showHex)
import Relude
import Relude.Extra
import Relude.Unsafe qualified as Unsafe
import Wrench.Machine.Types
import Wrench.Translator.Types

-- | Translation-time memory layout statistics, surfaced to report views via the
--   @layout:*@ namespace.
data DumpStats = DumpStats
    { dsSectionsTotalBytes :: !Int
    -- ^ Sum of byte sizes of all sections (no .org gaps).
    , dsTextSectionsBytes :: !Int
    -- ^ Sum of byte sizes of code (text) sections only.
    , dsDataSectionsBytes :: !Int
    -- ^ Sum of byte sizes of data sections only.
    , dsTextIntervals :: !Intervals
    -- ^ Address ranges of all code (text) sections.
    , dsDataIntervals :: !Intervals
    -- ^ Address ranges of all data sections.
    }
    deriving (Eq, Show)

prepareDump ::
    (ByteSize isa, IsWord w) =>
    Int
    -> [Word8]
    -> [Section isa w w]
    -> Either Text (Mem isa w)
prepareDump memorySize fillBytes sections = do
    (_, sectionCells, used) <- foldlM place (0, [], emptyIntervals) sections
    let ranges = intervalsToList used
        minAddress = minimum1 $ 0 :| map fst ranges
        requiredBytes = maximum1 $ 0 :| [hi + 1 | (_, hi) <- ranges]
        placeholder = zip [0 .. memorySize - 1] (map Value fillBytes)
    when (minAddress < 0) $ Left $ "section starts at a negative address: " <> show minAddress
    if requiredBytes > memorySize
        then
            Left $
                "program does not fit in memory: it needs "
                    <> show requiredBytes
                    <> " bytes, but memory_size is "
                    <> show memorySize
                    <> " bytes. Increase memory_size in the configuration."
        else
            Right
                Mem
                    { memorySize
                    , memoryData = fromList (placeholder <> sectionCells)
                    }
    where
        place (offset, dump, used) section =
            let start = fromMaybe offset (org section)
                cells = case section of
                    Code{codeTokens} -> map Just (codeCells codeTokens)
                    Data{dataTokens} -> dataCells dataTokens
                len = byteSize section
                newRange =
                    if len > 0
                        then recordRange start len emptyIntervals
                        else emptyIntervals
                overlap = intervalsIntersect newRange used
             in if intervalsSize overlap > 0
                    then
                        Left $
                            "sections overlap: "
                                <> sectionKind section
                                <> " section at mem["
                                <> renderIntervalsHex newRange
                                <> "] overlaps bytes already placed at mem["
                                <> renderIntervalsHex overlap
                                <> "]"
                    else
                        let (offset', dump') = addSection cells start len dump
                         in Right (offset', dump', intervalsUnion newRange used)

        codeCells =
            concatMap
                ( \case
                    Mnemonic m ->
                        Instruction m : replicate (byteSize m - 1) InstructionPart
                    _other -> []
                )

        dataCells =
            concatMap
                ( \case
                    DataToken{dtValue} -> case dtValue of
                        DByte bs -> map (Just . Value) bs
                        DWord ws -> map (Just . Value) $ concatMap (wordSplit . operandValue) ws
                        DSpace len fill -> replicate len (Value <$> fill)
                )

        operandValue (Literal w) = w
        operandValue (LabelAddress _ addr) = addr

        sectionKind Code{} = "text" :: Text
        sectionKind Data{} = "data"

        addSection cells offset len dump =
            let dump' = [(addr, cell) | (addr, Just cell) <- zip [offset ..] cells]
             in (offset + len, dump' <> dump)

-- | Translation-time layout summary derived from the section list.
computeDumpStats :: (ByteSize isa, ByteSizeT w) => [Section isa w l] -> DumpStats
computeDumpStats sections =
    let textBytes = sum [byteSize s | s@Code{} <- sections]
        dataBytes = sum [byteSize s | s@Data{} <- sections]
        sectionRanges = walkSectionRanges 0 sections
        textIntervals =
            foldr
                (\(s, lo) acc -> if isText s && byteSize s > 0 then recordRange lo (byteSize s) acc else acc)
                emptyIntervals
                sectionRanges
        dataIntervals =
            foldr
                (\(s, lo) acc -> if isData s && byteSize s > 0 then recordRange lo (byteSize s) acc else acc)
                emptyIntervals
                sectionRanges
     in DumpStats
            { dsSectionsTotalBytes = textBytes + dataBytes
            , dsTextSectionsBytes = textBytes
            , dsDataSectionsBytes = dataBytes
            , dsTextIntervals = textIntervals
            , dsDataIntervals = dataIntervals
            }

isValue Value{} = True
isValue _ = False

isText, isData :: Section isa w l -> Bool
isText Code{} = True
isText _ = False
isData Data{} = True
isData _ = False

-- | Resolve each section's starting offset (respecting @.org@) and pair it
--   with the section itself, in source order.
walkSectionRanges :: (ByteSize isa, ByteSizeT w) => Int -> [Section isa w l] -> [(Section isa w l, Int)]
walkSectionRanges _ [] = []
walkSectionRanges offset (s : rest) =
    let start = fromMaybe offset (org s)
     in (s, start) : walkSectionRanges (start + byteSize s) rest

sliceMem :: [Int] -> IntMap (Cell isa w) -> [(Int, Cell isa w)]
sliceMem addrs memoryData = map cellAt addrs
    where
        cellAt a = case memoryData !? a of
            Just cell -> (a, cell)
            Nothing -> error $ "memory[" <> show a <> "]: outside the configured memory"

prettyDump ::
    forall w isa.
    (ByteSize isa, IsWord w, Show isa) =>
    Bool
    -> (Int -> Text)
    -> HashMap Text w
    -> IntMap (Cell isa w)
    -> Text
prettyDump showSize showAddr labels mem = T.intercalate "\n" $ pretty $ toPairs mem
    where
        sizeSuffix n = if showSize then " (" <> show n <> " B)" else ""
        offset2label :: HashMap Int Text
        offset2label = fromList $ map (\(a, b) -> (fromEnum b, a)) $ toPairs labels
        instruction offset n i =
            let place = "mem[" <> showAddr offset <> ".." <> showAddr (offset + n - 1) <> "]" <> sizeSuffix n
                label = maybe "" (" \t@" <>) (offset2label !? offset)
             in place <> ": \t" <> show i <> label
        pretty [] = []
        pretty ((offset, Instruction i) : cs) =
            let n = byteSize i
                cs' = drop (n - 1) cs
             in instruction offset n i : pretty cs'
        pretty ((offset, InstructionPart) : cs) = (showAddr offset <> ": \tInstructionPart") : pretty cs
        pretty cs =
            let values = map (second (\case (Value v) -> v; _ -> error "impossible")) $ takeWhile (isValue . snd) cs
                cs' = dropWhile (isValue . snd) cs
             in prettyData values : pretty cs'
        prettyData values = T.intercalate "\n" $ merge $ mark Nothing values
        mark _label [] = []
        mark label ((a, value) : values) =
            let label' = ((offset2label !? a) <|> label)
             in ((a, label'), value) : mark label' values
        merge [] = []
        merge values@(((a, label), _value) : _restValues) =
            let curValues = takeWhile ((== label) . snd . fst) values
                b = fst $ fst $ Unsafe.last curValues
                restValues = dropWhile ((== label) . snd . fst) values
             in ( "mem["
                    <> showAddr a
                    <> ".."
                    <> showAddr b
                    <> "]"
                    <> sizeSuffix (length curValues)
                    <> ": \t"
                    <> hexValues curValues
                    <> maybe "" (\l -> "\t@\"" <> l <> "\"") label
                )
                    : merge restValues
        hexValues values | all ((== 0) . snd) values && length values >= 16 = "( 00 )"
        hexValues values = unwords $ map (toText . word8ToHex . snd) values

word8ToHex w =
    let hex = showHex w ""
     in if length hex == 1 then "0" <> hex else hex

word32ToHex w =
    let hex = showHex (fromIntegral (fromIntegral w :: Int32) :: Word32) ""
     in "0x" <> replicate (8 - length hex) '0' <> hex

-- | How many hex digits an address into a memory of this capacity could
--   ever need, e.g. a 512-byte memory only ever needs 3 (up to 0x1ff).
hexAddrWidth :: Int -> Int
hexAddrWidth capacity = max 1 (length (showHex (max 0 (capacity - 1)) ""))

-- | Render a byte address padded to 'width' hex digits, e.g. @0x00ff@ (or
--   @-0x01@ for the negative indices an out-of-bounds check can still
--   produce).
hexAddr :: Int -> Int -> Text
hexAddr width idx =
    let hex = showHex (abs idx) ""
        padded = replicate (max 0 (width - length hex)) '0' <> hex
     in toText (if idx < 0 then "-0x" <> padded else "0x" <> padded)

errAddr :: Int -> Int -> Text
errAddr capacity = hexAddr (hexAddrWidth capacity)

class Memory m isa w | m -> isa w where
    readInstruction :: m -> Int -> Either Text (m, isa)
    readWord :: m -> Int -> Either Text (m, w)
    readByte :: m -> Int -> Either Text (m, Word8)
    writeWord :: m -> Int -> w -> Either Text m
    writeByte :: m -> Int -> Word8 -> Either Text m
    dumpCells :: m -> IntMap (Cell isa w)

    -- | Total addressable bytes.
    memCapacity :: m -> Int

    -- | Configured memory-mapped IO port starts (each spans one machine word).
    --   Default empty for memories without IO.
    ioPorts :: m -> [Int]
    ioPorts _ = []

    -- | Runtime address ranges touched by reads/writes/instruction-fetches.
    --   Default for memories that don't track (e.g. bare 'Mem') is empty.
    accessLog :: m -> AccessLog
    accessLog _ = emptyAccessLog

    -- | How many read/write we perform.
    memAccessCount :: m -> AccessCount

instance
    (ByteSize isa, IsWord w) =>
    Memory (Mem isa w) isa w
    where
    readInstruction mem@Mem{memoryData, memorySize} idx =
        case memoryData !? idx of
            Just (Instruction i)
                | all
                    ( \addr -> case memoryData !? addr of
                        Just InstructionPart -> True
                        _ -> False
                    )
                    [idx + 1 .. idx + byteSize i - 1] ->
                    Right (mem, i)
                | otherwise -> Left $ "memory[" <> errAddr memorySize idx <> "]: instruction in memory corrupted"
            Just InstructionPart -> Left $ "memory[" <> errAddr memorySize idx <> "]: instruction in memory corrupted"
            Just (Value _) -> Left $ "memory[" <> errAddr memorySize idx <> "]: can't read instruction from data cell"
            Nothing -> Left $ "memory[" <> errAddr memorySize idx <> "]: out of memory"

    readByte mem@Mem{memoryData, memorySize} idx =
        case memoryData !? idx of
            Just (Value v) -> Right (mem, v)
            Just _ -> Left $ "memory[" <> errAddr memorySize idx <> "]: can't read byte from instruction cell"
            Nothing -> Left $ "memory[" <> errAddr memorySize idx <> "]: out of memory"

    readWord mem idx =
        let idxs = [idx .. idx + byteSizeT @w - 1]
            values = map (fmap snd . readByte mem) idxs
         in case lefts values of
                [] -> Right (mem, wordCombine $ rights values)
                errs -> Left $ unlines errs

    writeWord Mem{memorySize} idx _
        | idx < 0 || memorySize < idx + byteSizeT @w =
            Left $ "memory[" <> errAddr memorySize idx <> "]: out of memory for word access"
    writeWord mem idx word =
        let updates = zip [idx ..] (wordSplit word)
         in foldlM (\m (i, x) -> writeByte m i x) mem updates

    writeByte Mem{memorySize} idx _
        | idx < 0 || memorySize <= idx = Left $ "memory[" <> errAddr memorySize idx <> "]: out of memory"
    writeByte mem@Mem{memoryData} idx byte =
        let memoryData' = insert idx (Value byte) memoryData
         in Right $ mem{memoryData = memoryData'}

    dumpCells Mem{memoryData} = memoryData

    memCapacity Mem{memorySize} = memorySize

    memAccessCount _ = emptyAccessCount

ioPortInstructionCollision ::
    forall w isa. (ByteSize isa, Default w, FiniteBits w) => IoMem isa w -> Int -> isa -> Bool
ioPortInstructionCollision IoMem{mIoKeys} addr instr =
    let !n = byteSize instr
        wn = finiteBitSize (def :: w) `div` 8
        !result = any (\idx -> (idx - n + 1 <= addr && addr <= idx - 1) || (idx + 1 <= addr && addr <= idx + wn - 1)) mIoKeys
     in result

ioPortWordCollision :: forall w isa. (Default w, FiniteBits w) => IoMem isa w -> Int -> Bool
ioPortWordCollision IoMem{mIoKeys} addr =
    let n = finiteBitSize (def :: w) `div` 8
     in any (\idx -> (idx - n + 1 <= addr && addr <= idx - 1) || (idx + 1 <= addr && addr <= idx + n - 1)) mIoKeys

ioPortByteCollision :: forall w isa. (Default w, FiniteBits w) => IoMem isa w -> Int -> Bool
ioPortByteCollision IoMem{mIoKeys} addr =
    let n = finiteBitSize (def :: w) `div` 8
        mkParts idx = [idx + 1 .. idx + n - 1]
        parts = concatMap mkParts mIoKeys
     in (addr `elem` parts)

-- | Record one access. Every successful read and write goes through exactly
-- one of these, so a word access counts once rather than per byte. An
-- instruction fetch counts the reads it is given.
recordInstrAccess :: Int -> Int -> Int -> IoMem isa w -> IoMem isa w
recordInstrAccess addr len fetchReads io@IoMem{mAccessSet, mAccessCount} =
    io
        { mAccessSet = mAccessSet{asInstr = touch addr len (asInstr mAccessSet)}
        , mAccessCount = mAccessCount{acReads = acReads mAccessCount + fetchReads}
        }

recordDataAccess :: RW -> Int -> Int -> IoMem isa w -> IoMem isa w
recordDataAccess rw addr len io@IoMem{mAccessSet, mAccessCount} =
    io
        { mAccessSet = mAccessSet{asData = touch addr len (asData mAccessSet)}
        , mAccessCount = bump rw mAccessCount
        }

recordIoAccess :: RW -> Int -> Int -> IoMem isa w -> IoMem isa w
recordIoAccess rw addr len io@IoMem{mAccessSet, mAccessCount} =
    io
        { mAccessSet = mAccessSet{asIo = touch addr len (asIo mAccessSet)}
        , mAccessCount = bump rw mAccessCount
        }

-- | The instruction at @idx@, without recording an access.
ioInstructionAt :: (ByteSize isa, IsWord w, Memory (Mem isa w) isa w) => IoMem isa w -> Int -> Either Text isa
ioInstructionAt io@IoMem{mIoStreams, mIoCells} idx =
    case mIoStreams !? idx of
        Just _ -> Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: instruction in memory corrupted"
        Nothing -> case readInstruction mIoCells idx of
            Left err -> Left err
            Right (_mIoCells', instr)
                | ioPortInstructionCollision io idx instr ->
                    Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: instruction in memory corrupted"
                | otherwise -> Right instr

-- | Read the instruction at @idx@ a word at a time from @idx@ on, one read
-- per started word, and return it with every following instruction that
-- ends inside the first word read. An instruction longer than a word comes
-- alone.
readInstructions ::
    forall isa w.
    (ByteSize isa, IsWord w, Memory (Mem isa w) isa w) =>
    IoMem isa w
    -> Int
    -> Either Text (IoMem isa w, NonEmpty (Int, isa))
readInstructions io idx = do
    instr <- ioInstructionAt io idx
    let wordsRead = (byteSize instr + byteSizeT @w - 1) `div` byteSizeT @w
        end = idx + byteSizeT @w
        following addr = case ioInstructionAt io addr of
            Right i | addr + byteSize i <= end -> (addr, i) : following (addr + byteSize i)
            _ -> []
        rest = following (idx + byteSize instr)
        io' = recordInstrAccess idx (byteSize instr) wordsRead io
    return
        ( foldl' (\m (addr, i) -> recordInstrAccess addr (byteSize i) 0 m) io' rest
        , (idx, instr) :| rest
        )

instance (ByteSize isa, IsWord w, Memory (Mem isa w) isa w) => Memory (IoMem isa w) isa w where
    readInstruction io@IoMem{mInstrFetchReads} idx = do
        instr <- ioInstructionAt io idx
        return (recordInstrAccess idx (byteSize instr) (mInstrFetchReads instr) io, instr)

    readByte io@IoMem{mIoByteToWord} idx
        | Just wordIdx <- mIoByteToWord !? idx = do
            (io', word) <- readWord io wordIdx
            return (io', wordSplit word Unsafe.!! (idx - wordIdx))
    readByte io@IoMem{mIoCells} idx = do
        (mIoCells', v) <- readByte mIoCells idx
        return (recordDataAccess R idx 1 io{mIoCells = mIoCells'}, v)

    readWord io idx
        | ioPortWordCollision io idx =
            Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: can't read word from input port"
    readWord io@IoMem{mIoStreams, mIoCells} idx = do
        case mIoStreams !? idx of
            Just ([], _) -> Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: input is depleted"
            Just (i : is, os) -> do
                let io' = io{mIoStreams = insert idx (is, os) mIoStreams}
                Right (recordIoAccess R idx (byteSizeT @w) io', i)
            Nothing -> do
                (mIoCells', w) <- readWord mIoCells idx
                return (recordDataAccess R idx (byteSizeT @w) io{mIoCells = mIoCells'}, w)

    writeWord io idx _word
        | ioPortWordCollision io idx = Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: can't write word to input port"
    writeWord io idx word =
        case mIoStreams io !? idx of
            Just (is, os) -> Right $ recordIoAccess W idx (byteSizeT @w) io{mIoStreams = insert idx (is, word : os) (mIoStreams io)}
            Nothing -> do
                mIoCells' <- writeWord (mIoCells io) idx word
                return $ recordDataAccess W idx (byteSizeT @w) io{mIoCells = mIoCells'}

    writeByte io idx _byte
        | ioPortByteCollision io idx =
            Left $ "iomemory[" <> errAddr (memCapacity io) idx <> "]: can't write byte to input port"
    writeByte io idx byte =
        case mIoStreams io !? idx of
            Just (is, os) -> Right $ recordIoAccess W idx 1 io{mIoStreams = insert idx (is, byteToWord byte : os) (mIoStreams io)}
            Nothing -> do
                mIoCells' <- writeByte (mIoCells io) idx byte
                return $ recordDataAccess W idx 1 io{mIoCells = mIoCells'}

    dumpCells = memoryData . mIoCells

    memCapacity = memCapacity . mIoCells
    ioPorts = mIoKeys
    accessLog = toAccessLog . mAccessSet
    memAccessCount = mAccessCount
