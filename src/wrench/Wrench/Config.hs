module Wrench.Config (
    Config (..),
    ReportConf (..),
    ReportSlice (..),
    readConfig,
    parseConfig,
    ensureSeed,
    executionStatsReport,
    withExecutionStats,
) where

import Data.Aeson (FromJSON (..), Value (..), genericParseJSON, rejectUnknownFields)
import Data.Aeson.Casing (aesonDrop, snakeCase)
import Data.Default
import Data.Yaml (ParseException, decodeEither', decodeFileEither, prettyPrintParseException)
import Relude
import Relude.Extra
import Relude.Unsafe qualified as Unsafe
import System.Random qualified as Random
import Wrench.Isa.VliwIv.Config (VLIWConfig)

readConfig :: FilePath -> IO (Either String Config)
readConfig path = fromParsed <$> decodeFileEither path

parseConfig :: ByteString -> Either String Config
parseConfig = fromParsed . decodeEither'

fromParsed :: Either ParseException Config -> Either String Config
fromParsed result = do
    conf@Config{cMemoryMappedIo} <- first prettyPrintParseException result
    return (conf <> def){cMemoryMappedIoFlat = fmap flattenIoStream cMemoryMappedIo}

ensureSeed :: Config -> IO Config
ensureSeed conf@Config{cSeed = Just _} = return conf
ensureSeed conf = do
    gen <- Random.initStdGen
    let (seed, _gen') = Random.uniformR (0, maxBound :: Int) gen
    return conf{cSeed = Just seed}

data ReportConf = ReportConf
    { rcName :: Maybe Text
    -- ^ Optional name of the report.
    -- Example: Just "My Report"
    , rcSlice :: ReportSlice
    -- ^ Specifies which part of the report to select.
    -- Example: HeadSlice 10
    , rcAssert :: Maybe Text
    -- ^ Optional assertion string to compare the report against.
    -- Example: Just "Expected output"
    , rcView :: Maybe Text
    }
    deriving (Generic, Show)

instance FromJSON ReportConf where
    parseJSON = genericParseJSON $ (aesonDrop 2 snakeCase){rejectUnknownFields = True}

-- | Specifies which part of the report to select.
data ReportSlice
    = -- | Select the first 'n' records.
      HeadSlice Int
    | -- | Select all records.
      AllSlice
    | -- | Select the last 'n' records.
      TailSlice Int
    | -- | Select only the last record.
      LastSlice
    deriving (Show)

instance FromJSON ReportSlice where
    parseJSON (Array xs) | [String "head", Number n] <- toList xs = return $ HeadSlice $ round n
    parseJSON (String "all") = return AllSlice
    parseJSON (Array xs) | [String "tail", Number n] <- toList xs = return $ TailSlice $ round n
    parseJSON (String "last") = return LastSlice
    parseJSON _ = fail "Invalid slice format, expect: [\"head\", n], \"all\", [\"tail\", n], \"last\""

executionStatsReport :: ReportConf
executionStatsReport =
    ReportConf
        { rcName = Just "Overview"
        , rcSlice = LastSlice
        , rcAssert = Nothing
        , rcView =
            Just $
                unlines
                    [ "## Execution statistics"
                    , "sim:instruction-count: {sim:instruction-count}"
                    , "mem:accesses-total:    {mem:accesses-total} (reads {mem:reads-total} / writes {mem:writes-total})"
                    , "layout:sections-size:  {layout:sections-size} (text {layout:text-sections-size} / data {layout:data-sections-size})"
                    , "mem:instr-ranges:      {mem:instr-ranges}"
                    , "mem:data-ranges:       {mem:data-ranges}"
                    , "mem:io-ranges:         {mem:io-ranges}"
                    , "{isa-specific}"
                    , ""
                    , "## Memory layout"
                    , "```"
                    , "{mem:table}"
                    , "```"
                    , ""
                    , "## Memory accesses per instruction"
                    , "```"
                    , "{profile}"
                    , "```"
                    ]
        }

withExecutionStats :: Config -> Config
withExecutionStats conf@Config{cReports} =
    conf{cReports = Just $ fromMaybe [] cReports <> [executionStatsReport]}

-----------------------------------------------------------

data Config = Config
    { cName :: Maybe Text
    -- ^ Optional human-readable name for the configuration, purely descriptive.
    , cLimit :: Int
    -- ^ The maximum number of instructions to execute.
    , cMemorySize :: Int
    -- ^ The size of the memory in bytes.
    , cMemoryMappedIo :: Maybe (HashMap String [Input])
    -- ^ Optional memory-mapped IO configuration, mapping stream address (decimal or hex format) to lists of inputs.
    , cMemoryMappedIoFlat :: Maybe (IntMap ([Int], [Int]))
    -- ^ (generated) Flattened memory-mapped IO configuration, mapping addresses to pairs of input and output lists.
    , cReports :: Maybe [ReportConf]
    -- ^ Optional list of report configurations.
    , cSeed :: Maybe Int
    -- ^ Optional seed for random number generation.
    , cZeroMemoryInit :: Maybe Bool
    , cVliw :: Maybe VLIWConfig
    -- ^ Optional ALU timings for VLIW-IV.
    }
    deriving (Generic, Show)

instance Default Config where
    def =
        Config
            { cName = Nothing
            , cLimit = 1000
            , cMemorySize = 512
            , cMemoryMappedIo = Nothing
            , cMemoryMappedIoFlat = Nothing
            , cReports =
                Just
                    [ ReportConf
                        { rcName = Just "Executed Instruction Log"
                        , rcSlice = AllSlice
                        , rcAssert = Nothing
                        , rcView = Just "{pc}: {instruction:next} {pc:label}\n"
                        }
                    ]
            , cSeed = Nothing
            , cZeroMemoryInit = Just False
            , cVliw = Nothing
            }

instance Semigroup Config where
    a <> b =
        Config
            { cName = cName a <|> cName b
            , cMemorySize = cMemorySize a
            , cMemoryMappedIo = cMemoryMappedIo a <|> cMemoryMappedIo b
            , cMemoryMappedIoFlat = cMemoryMappedIoFlat a <|> cMemoryMappedIoFlat b
            , cLimit = cLimit a
            , cReports = cReports a <|> cReports b
            , cSeed = cSeed a <|> cSeed b
            , cZeroMemoryInit = cZeroMemoryInit a <|> cZeroMemoryInit b
            , cVliw = cVliw a <|> cVliw b
            }

instance FromJSON Config where
    parseJSON = genericParseJSON $ (aesonDrop 1 snakeCase){rejectUnknownFields = True}

-----------------------------------------------------------

data Input = Num Int | Chars [Int] String
    deriving (Show)

instance FromJSON Input where
    parseJSON (String t) = return $ Chars (map ord $ toString t) (toString t)
    parseJSON (Number n) = return $ Num (round n) -- Int case
    parseJSON _ = fail "Expected a Char, String, or Int"

flattenIoStream :: HashMap String [Input] -> IntMap ([Int], [Int])
flattenIoStream memory_mapped_io =
    fromList $ map (\(addr, is) -> (Unsafe.read addr, (flatInputs is, []))) $ toPairs memory_mapped_io
    where
        flatInputs = concatMap (\case Num n -> [n]; Chars ns _ -> ns)
