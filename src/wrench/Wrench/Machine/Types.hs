module Wrench.Machine.Types (
    Trace (..),
    Machine (..),
    Mem (..),
    IoMem (..),
    mkIoMem,
    Cell (..),
    InitState (..),
    Inspectable (..),
    StateEnv (..),
    MemOf,
    Intervals (..),
    emptyIntervals,
    recordRange,
    renderIntervals,
    renderIntervalsHex,
    inIntervals,
    intervalsSize,
    intervalsToList,
    intervalsRange,
    intervalsIntersect,
    intervalsUnion,
    intervalsDifference,
    AccessLog (..),
    emptyAccessLog,
    AccessSet (..),
    emptyAccessSet,
    toAccessLog,
    Touched,
    emptyTouched,
    touch,
    touchedIntervals,
    AccessCount (..),
    emptyAccessCount,
    acTotal,
    acSince,
    IsWord,
    FromSign (..),
    RegisterId,
    ByteSize (..),
    ByteSizeT (..),
    WordParts (..),
    RW (..),
    bump,
    halted,
) where

import Data.Bits
import Data.Default (Default, def)
import Data.IntMap.Strict qualified as IM
import Data.Interval qualified as I
import Data.IntervalSet (IntervalSet)
import Data.IntervalSet qualified as IS
import Data.Text qualified as T
import Numeric (showHex)
import Prelude qualified
import Relude
import Relude.Extra (keys)
import System.Random (StdGen)
import Wrench.Config (Config (..))
import Wrench.Report.View (Stat, View)

-- * State

type IsWord w =
    ( Bits w
    , FiniteBits w
    , ByteSize w
    , ByteSizeT w
    , Default w
    , Enum w
    , FromSign w
    , Num (Unsign w)
    , Hashable w
    , Num w
    , Ord (Unsign w)
    , Ord w
    , Read w
    , Show w
    , WordParts w
    , Integral w
    , FromSign w
    , Bounded w
    , Bounded (Unsign w)
    )

type RegisterId r = (Hashable r, Show r, Read r)

class (Bits (Unsign w), Bounded (Unsign w), Integral (Unsign w), Show (Unsign w)) => FromSign w where
    type Unsign w :: Type
    fromSign :: w -> Unsign w
    toSign :: Unsign w -> w

instance FromSign Int8 where
    type Unsign Int8 = Word8
    fromSign = fromIntegral
    toSign = fromIntegral

instance FromSign Int32 where
    type Unsign Int32 = Word32
    fromSign = fromIntegral
    toSign = fromIntegral

class WordParts w where
    wordSplit :: w -> [Word8]
    wordCombine :: [Word8] -> w
    byteToWord :: Word8 -> w

instance WordParts Int32 where
    wordSplit w = [byte3, byte2, byte1, byte0]
        where
            byte0 = fromIntegral $ (w `shiftR` 24) .&. 0xFF -- Extract the highest byte
            byte1 = fromIntegral $ (w `shiftR` 16) .&. 0xFF -- Extract the second byte
            byte2 = fromIntegral $ (w `shiftR` 8) .&. 0xFF -- Extract the third byte
            byte3 = fromIntegral $ w .&. 0xFF

    wordCombine [byte3, byte2, byte1, byte0] =
        (fromIntegral byte0 `shiftL` 24)
            .|. (fromIntegral byte1 `shiftL` 16)
            .|. (fromIntegral byte2 `shiftL` 8)
            .|. fromIntegral byte3
    wordCombine _ = error "not applicable"

    byteToWord = fromIntegral

instance WordParts Int8 where
    wordSplit b = [fromInteger $ toInteger b]
    wordCombine [b] = fromInteger $ toInteger b
    wordCombine _ = error "not applicable"
    byteToWord = fromIntegral

class ByteSize t where
    byteSize :: t -> Int

instance ByteSize Word32 where
    byteSize _ = 4

instance ByteSize Int8 where
    byteSize _ = 1

instance ByteSize Int32 where
    byteSize _ = 4

class ByteSizeT t where
    byteSizeT :: Int

instance (ByteSize t, Default t) => ByteSizeT t where
    byteSizeT = byteSize (def :: t)

type family MemOf st

class InitState st where
    initState :: Int -> MemOf st -> StdGen -> st

    configureIsa :: Config -> st -> Either Text st
    configureIsa Config{cVliw = Just _} _ = Left "The vliw section requires --isa vliw-iv"
    configureIsa _ st = Right st

class Inspectable st where
    type WordOf st
    type IsaOf st

    programCounter :: st -> Int
    memoryDump :: st -> MemOf st
    ioStreams :: st -> IntMap ([WordOf st], [WordOf st])

    -- | The ISA's own report views: registers, flags, stacks, run-wide stats.
    views :: [View (StateEnv st)]

    -- | The ISA's run-wide stats, read from the final state; @{isa-specific}@
    --   lists them.
    isaStats :: [Stat (StateEnv st)]
    isaStats = []

    isHalted :: st -> Bool

-- | What an ISA view sees.
data StateEnv st = StateEnv
    { seLabels :: HashMap Text (WordOf st)
    , seState :: st
    -- ^ The state of the record being rendered.
    , seFinal :: st
    -- ^ The state the run ended in, for run-wide stats: an accumulator read
    --   from 'seState' would lag the run.
    }

class Machine st isa w | st -> isa w where
    instructionFetch :: State st (Either Text (Int, isa))
    instructionStep :: State st ()
    instructionStep = do
        (pc, instruction) <- either (error . ("internal error: " <>)) id <$> instructionFetch
        instructionExecute pc instruction
    instructionExecute :: Int -> isa -> State st ()

halted :: Text
halted = "halted"

data Trace st isa
    = -- | A captured machine state after executing @tInstructionCount@ instructions.
      --   @tPrevInstruction@ is the instruction that was just executed to reach
      --   this state (@Nothing@ for the initial state before any execution).
      TState
        { tInstructionCount :: !Int
        , tPrevInstruction :: !(Maybe isa)
        , tState :: !st
        }
    | TError Text
    | TWarn Text
    deriving (Show)

data Mem isa w = Mem
    { memorySize :: !Int
    , memoryData :: !(IntMap (Cell isa w))
    }
    deriving (Eq, Show)

data IoMem isa w = IoMem
    { mIoStreams :: IntMap ([w], [w])
    , mIoCells :: Mem isa w
    , mIoKeys :: [Int]
    , mIoByteToWord :: IntMap Int
    , mAccessSet :: !AccessSet
    -- ^ Tracks the addresses touched at runtime, surfaced via @mem:*@.
    , mAccessCount :: !AccessCount
    -- ^ Accesses served, one per operation, never reset.
    , mInstrFetchReads :: isa -> Int
    -- ^ Reads a fetch of the instruction costs: one per started machine word
    --   by default.
    }

-- | Every field but the 'mInstrFetchReads' function.
instance (Show isa, Show w) => Show (IoMem isa w) where
    show IoMem{mIoStreams, mIoCells, mIoKeys, mIoByteToWord, mAccessSet, mAccessCount} =
        "IoMem " <> show (mIoStreams, mIoCells, mIoKeys, mIoByteToWord, toAccessLog mAccessSet, mAccessCount)

mkIoMem :: forall w isa. (ByteSize isa, ByteSizeT w) => IntMap ([w], [w]) -> Mem isa w -> IoMem isa w
mkIoMem streams cells =
    IoMem
        { mIoStreams = streams
        , mIoCells = cells
        , mIoKeys = keys streams
        , mAccessSet = emptyAccessSet
        , mAccessCount = emptyAccessCount
        , mInstrFetchReads = \instr -> (byteSize instr + byteSizeT @w - 1) `div` byteSizeT @w
        , mIoByteToWord =
            fromList $ concatMap (\i -> map (,i) [i .. i + byteSizeT @w - 1]) (keys streams)
        }

data Cell isa w
    = Instruction !isa
    | InstructionPart
    | Value !Word8
    deriving (Eq, Show)

-----------------------------------------------------------
-- Address-range accounting (mem:* stats)

-- | Sorted, non-overlapping integer address ranges with adjacency merging.
--   Backed by 'IntervalSet' 'Integer' from the @data-interval@ package.
--
--   We store each access as the half-open interval @[lo, hi+1)@ so that two
--   integer-adjacent accesses (one ending at N, the next starting at N+1)
--   share a boundary and get merged by 'IS.insert'. On render we convert
--   back to the inclusive @"lo..hi"@ form by subtracting 1 from the upper.
newtype Intervals = Intervals {unIntervals :: IntervalSet Integer}
    deriving (Eq, Show)

emptyIntervals :: Intervals
emptyIntervals = Intervals IS.empty

-- | Record an access spanning @[addr .. addr+len-1]@. Length must be ≥ 1.
recordRange :: Int -> Int -> Intervals -> Intervals
recordRange addr len (Intervals s) =
    let lo = I.Finite (toInteger addr)
        hi = I.Finite (toInteger (addr + len))
     in Intervals (IS.insert (lo I.<=..< hi) s)

-- | Render intervals as @"lo1..hi1, lo2..hi2"@ (or @"-"@ when empty),
--   using the given per-address formatter for both bounds.
renderIntervalsWith :: (Integer -> Text) -> Intervals -> Text
renderIntervalsWith fmt (Intervals s) =
    case IS.toAscList s of
        [] -> "-"
        is -> T.intercalate ", " (map renderInterval is)
    where
        renderInterval i =
            let lo = case I.lowerBound i of I.Finite n -> n; _ -> error "Intervals: unexpected infinite lower bound"
                hi = case I.upperBound i of I.Finite n -> n - 1; _ -> error "Intervals: unexpected infinite upper bound"
             in fmt lo <> ".." <> fmt hi <> " (" <> show (hi - lo + 1) <> " B)"

-- | Decimal-formatted ranges.
renderIntervals :: Intervals -> Text
renderIntervals = renderIntervalsWith show

renderIntervalsHex :: Intervals -> Text
renderIntervalsHex = renderIntervalsWith (\n -> "0x" <> T.justifyRight 2 '0' (toText (showHex n "")))

-- | Membership test: is @addr@ inside any interval?
inIntervals :: Int -> Intervals -> Bool
inIntervals addr (Intervals s) = IS.member (toInteger addr) s

-- | Total number of bytes covered by all intervals.
intervalsSize :: Intervals -> Int
intervalsSize (Intervals s) =
    fromInteger $
        sum
            [ hi - lo
            | i <- IS.toAscList s
            , I.Finite lo <- [I.lowerBound i]
            , I.Finite hi <- [I.upperBound i]
            ]

-- | Convert intervals back to a list of inclusive @(lo, hi)@ pairs in
--   ascending order.
intervalsToList :: Intervals -> [(Int, Int)]
intervalsToList (Intervals s) =
    [ (fromInteger lo, fromInteger (hi - 1))
    | i <- IS.toAscList s
    , I.Finite lo <- [I.lowerBound i]
    , I.Finite hi <- [I.upperBound i]
    ]

-- | Build an 'Intervals' covering the inclusive range @[lo, hi]@.
intervalsRange :: Int -> Int -> Intervals
intervalsRange lo hi
    | hi < lo = emptyIntervals
    | otherwise = recordRange lo (hi - lo + 1) emptyIntervals

intervalsIntersect :: Intervals -> Intervals -> Intervals
intervalsIntersect (Intervals a) (Intervals b) = Intervals (IS.intersection a b)

intervalsUnion :: Intervals -> Intervals -> Intervals
intervalsUnion (Intervals a) (Intervals b) = Intervals (IS.union a b)

intervalsDifference :: Intervals -> Intervals -> Intervals
intervalsDifference (Intervals a) (Intervals b) = Intervals (IS.difference a b)

-- | Runtime access ranges accumulated by 'IoMem' while the program runs.
data AccessLog = AccessLog
    { alInstr :: !Intervals
    -- ^ Instruction-fetch addresses.
    , alData :: !Intervals
    -- ^ Data read/write addresses (merged — we don't distinguish direction).
    , alIo :: !Intervals
    -- ^ Memory-mapped IO addresses touched.
    }
    deriving (Eq, Show)

emptyAccessLog :: AccessLog
emptyAccessLog = AccessLog{alInstr = emptyIntervals, alData = emptyIntervals, alIo = emptyIntervals}

-- | Addresses touched at runtime, cheap to extend on every access; turned
--   into 'Intervals' only when a report asks ('toAccessLog').
--   Disjoint, non-adjacent inclusive ranges, keyed by their low end.
newtype Touched = Touched (IntMap Int)
    deriving (Eq, Show)

-- | Record an access spanning @[addr .. addr+len-1]@. Length must be ≥ 1.
touch :: Int -> Int -> Touched -> Touched
touch addr len t@(Touched m)
    | Just (_, hi) <- IM.lookupLE addr m, hi >= end = t
    | otherwise = Touched (absorb lo0 hi0 m0)
    where
        end = addr + len - 1
        (lo0, hi0, m0) = case IM.lookupLE addr m of
            Just (lo, hi) | hi >= addr - 1 -> (lo, max hi end, IM.delete lo m)
            _ -> (addr, end, m)
        absorb lo hi acc = case IM.lookupGE lo acc of
            Just (lo', hi') | lo' <= hi + 1 -> absorb lo (max hi hi') (IM.delete lo' acc)
            _ -> IM.insert lo hi acc

touchedRanges :: Touched -> [(Int, Int)]
touchedRanges (Touched m) = IM.toAscList m

emptyTouched :: Touched
emptyTouched = Touched mempty

touchedIntervals :: Touched -> Intervals
touchedIntervals t =
    Intervals $ IS.fromList [I.Finite (toInteger lo) I.<=..< I.Finite (toInteger hi + 1) | (lo, hi) <- touchedRanges t]

-- | The raw form of 'AccessLog' that 'IoMem' keeps while the program runs.
data AccessSet = AccessSet
    { asInstr :: !Touched
    , asData :: !Touched
    , asIo :: !Touched
    }
    deriving (Eq, Show)

emptyAccessSet :: AccessSet
emptyAccessSet = AccessSet{asInstr = emptyTouched, asData = emptyTouched, asIo = emptyTouched}

toAccessLog :: AccessSet -> AccessLog
toAccessLog AccessSet{asInstr, asData, asIo} =
    AccessLog
        { alInstr = touchedIntervals asInstr
        , alData = touchedIntervals asData
        , alIo = touchedIntervals asIo
        }

-- | Reads and writes served, counted once per operation.
data AccessCount = AccessCount
    { acReads :: !Int
    , acWrites :: !Int
    }
    deriving (Eq, Show)

-- | Which way an access went.
data RW = R | W

bump :: RW -> AccessCount -> AccessCount
bump R c = c{acReads = acReads c + 1}
bump W c = c{acWrites = acWrites c + 1}

emptyAccessCount :: AccessCount
emptyAccessCount = AccessCount{acReads = 0, acWrites = 0}

-- | Reads plus writes.
acTotal :: AccessCount -> Int
acTotal AccessCount{acReads, acWrites} = acReads + acWrites

-- | What happened between two counts.
acSince :: AccessCount -> AccessCount -> AccessCount
acSince before after =
    AccessCount
        { acReads = acReads after - acReads before
        , acWrites = acWrites after - acWrites before
        }
