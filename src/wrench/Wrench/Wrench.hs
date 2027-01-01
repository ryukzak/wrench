{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Wrench.Wrench (
    Options (..),
    Limits (..),
    Result (..),
    prettyLabels,
    runWrenchIO,
    wrench,
    Isa (..),
    AddrFormat (..),
    DumpSize (..),
) where

import Control.Exception (ErrorCall (..), try)
import Data.ByteString qualified as B
import Data.Default (Default (..), def)
import Data.Text qualified as T
import Prelude (Read (..))
import Relude
import Relude.Extra
import System.IO qualified as SIO
import System.Random qualified as Random
import Text.Pretty.Simple
import Wrench.Config
import Wrench.Isa (Isa (..), detectIsa, isaName)
import Wrench.Isa.Acc32 (Acc32St)
import Wrench.Isa.F32a (F32aSt)
import Wrench.Isa.M68k (M68kSt)
import Wrench.Isa.RiscIv (RiscIvSt)
import Wrench.Isa.VliwIv (VliwIvSt)
import Wrench.Isa.Wasm32.LocalNames (resolveLocalNames)
import Wrench.Isa.Wasm32.State (Wasm32St)
import Wrench.Machine
import Wrench.Machine.Memory
import Wrench.Machine.Types
import Wrench.Report
import Wrench.Report.View (CheckEnv (..))
import Wrench.Translator
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types

data Options = Options
    { input :: FilePath
    , isa :: Maybe String
    -- ^ 'Nothing' leaves it to 'detectIsa'.
    , configFile :: Maybe FilePath
    , configText :: Maybe Text
    , onlyTranslation :: Bool
    , stats :: Bool
    , verbose :: Bool
    , limits :: Limits
    , dumpAddrFormat :: AddrFormat
    , dumpSize :: DumpSize
    }
    deriving (Show)

instance Default Options where
    def =
        Options
            { input = ""
            , isa = Nothing
            , configFile = Nothing
            , configText = Nothing
            , onlyTranslation = False
            , stats = False
            , verbose = False
            , limits = def
            , dumpAddrFormat = Hex
            , dumpSize = SizeShown
            }

data Limits = Limits {lInstruction, lMemory, lStateLog :: Int}
    deriving (Show)

instance Default Limits where
    def = Limits{lInstruction = 8000000, lMemory = 0xFFFF, lStateLog = 10000}

data AddrFormat = Hex | Dec
    deriving (Show)

instance Read AddrFormat where
    readsPrec _ "hex" = [(Hex, "")]
    readsPrec _ "dec" = [(Dec, "")]
    readsPrec _ _ = []

data DumpSize = SizeShown | SizeHidden
    deriving (Show)

instance Read DumpSize where
    readsPrec _ "show" = [(SizeShown, "")]
    readsPrec _ "hide" = [(SizeHidden, "")]
    readsPrec _ _ = []

data Result mem w = Result
    { rTrace :: Text
    , rWarnings :: [Text]
    , rLabels :: HashMap Text w
    , rSuccess :: Bool
    , rDump :: mem
    }
    deriving (Show)

prettyLabels :: (IsWord w) => (Int -> Text) -> HashMap Text w -> Text
prettyLabels showAddr rLabels =
    T.intercalate "\n"
        $ map (\(l, w) -> showAddr (fromEnum w) <> ":\t" <> l)
        $ sortOn snd (toPairs rLabels)

runWrenchIO :: Options -> IO ()
runWrenchIO opts@Options{input, configFile, configText, isa, stats, verbose, limits = Limits{lInstruction, lMemory}} = do
    when verbose $ pPrint opts
    let loaded = either (error . toText) (if stats then withExecutionStats else id)
    rawConf <- case (configFile, configText) of
        (Just _, Just _) -> error "use either --conf or --conf-text"
        (Just fn, _) -> loaded <$> readConfig fn
        (_, Just text) -> return $ loaded $ parseConfig $ encodeUtf8 text
        (Nothing, Nothing) -> return def
    conf@Config{cLimit, cMemorySize} <- ensureSeed rawConf

    when verbose $ do
        pPrint conf
        putStrLn "---"
    when (cLimit > lInstruction) $ error "limit too high"
    when (cMemorySize > lMemory) $ error "memory size too high"

    src <- (<> "\n") . decodeUtf8 <$> if input == "-" then B.getContents else readFileBS input
    resolved <- case isa of
        Just name -> maybe (isaFailure $ "unknown isa: " <> toText name) return $ readMaybe name
        Nothing -> case detectIsa (toText src) of
            Right detected -> do
                when verbose $ putTextLn $ "detected isa: " <> isaName detected
                return detected
            Left reason -> isaFailure $ "cannot detect isa (" <> reason <> "), pass --isa"
    when (resolved /= VliwIv && isJust (cVliw conf)) $
        isaFailure "The vliw section requires --isa vliw-iv"
    let opts' = opts{isa = Just $ toString $ isaName resolved}
    case resolved of
        RiscIv -> wrenchIO @(RiscIvSt Int32) [] opts' conf src
        VliwIv -> wrenchIO @(VliwIvSt Int32) [] opts' conf src
        F32a -> wrenchIO @(F32aSt Int32) [] opts' conf src
        Acc32 -> wrenchIO @(Acc32St Int32) [] opts' conf src
        M68k -> wrenchIO @(M68kSt Int32) [] opts' conf src
        Wasm32 -> wrenchIO @(Wasm32St Int32) [resolveLocalNames] opts' conf src
    where
        isaFailure :: Text -> IO a
        isaFailure msg = do
            SIO.hPutStrLn SIO.stderr $ "error: " <> toString msg
            exitFailure

wrenchIO ::
    forall st isa_ w isa1 isa2.
    ( ByteSize isa1
    , ByteSize isa2
    , DerefMnemonic (isa_ w) w
    , InitState st
    , Inspectable st
    , IsWord w
    , IsaOf st ~ isa2
    , Machine st isa2 w
    , MemOf st ~ IoMem isa2 w
    , Memory (MemOf st) isa2 w
    , MnemonicParser isa1
    , Show (isa_ w w)
    , WordOf st ~ w
    , isa1 ~ isa_ w (Ref w)
    , isa2 ~ isa_ w w
    ) =>
    [Preprocessor]
    -> Options
    -> Config
    -> [Char]
    -> IO ()
wrenchIO preprocessors opts@Options{isa, onlyTranslation, dumpAddrFormat, dumpSize} conf@Config{cMemorySize} src = do
    -- Translation raises 'error' from pure code (see 'resolveRef'), so catch it here
    -- and report it. 'ExitCode' is not an 'ErrorCall' and still propagates.
    outcome <- try @ErrorCall $ case wrench @st preprocessors opts conf src of
        Right Result{rLabels, rTrace, rWarnings, rSuccess, rDump} -> do
            forM_ rWarnings $ \w -> SIO.hPutStrLn SIO.stderr $ "warning (" <> fromMaybe "?" isa <> "): " <> toString w
            if onlyTranslation
                then translationResult rLabels rDump
                else do
                    putText rTrace
                    if rSuccess then exitSuccess else exitFailure
        Left e -> wrenchError e
    case outcome of
        Right () -> pass
        Left (ErrorCallWithLocation msg _location) -> wrenchError $ toText msg
    where
        addrShow = case dumpAddrFormat of
            Hex -> hexAddr (hexAddrWidth cMemorySize)
            Dec -> show
        showSize = case dumpSize of
            SizeShown -> True
            SizeHidden -> False
        translationResult rLabels rDump = do
            putTextLn $ prettyLabels addrShow rLabels
            putStrLn "---"
            putText $ prettyDump showSize addrShow rLabels rDump
        wrenchError e = do
            SIO.hPutStrLn SIO.stderr $ "error (" <> fromMaybe "?" isa <> "): " <> toString e
            exitFailure

wrench ::
    forall st isa_ w isa1 isa2.
    ( ByteSize isa1
    , ByteSize isa2
    , DerefMnemonic (isa_ w) w
    , InitState st
    , Inspectable st
    , IsWord w
    , IsaOf st ~ isa2
    , Machine st isa2 w
    , MemOf st ~ IoMem isa2 w
    , Memory (MemOf st) isa2 w
    , MnemonicParser isa1
    , Show (isa_ w w)
    , WordOf st ~ w
    , isa1 ~ isa_ w (Ref w)
    , isa2 ~ isa_ w w
    ) =>
    [Preprocessor]
    -> Options
    -> Config
    -> String
    -> Either Text (Result (IntMap (Cell isa2 w)) w)
wrench preprocessors Options{input = fn, verbose, limits = Limits{lStateLog}} conf@Config{cMemorySize, cLimit, cMemoryMappedIoFlat, cReports, cSeed, cZeroMemoryInit} src = do
    let (memoryGen, isaGen) = Random.split (Random.mkStdGen $ fromMaybe 0 cSeed)
        memoryFillBytes =
            if fromMaybe False cZeroMemoryInit
                then repeat 0
                else map fromIntegral (randomInts (0, 255) memoryGen)
    (warnings, reports) <-
        compileReports @st
            CheckEnv{ceMemorySize = cMemorySize, ceIoPorts = maybe [] keys cMemoryMappedIoFlat}
            (fromMaybe [] cReports)
    trResult@TranslatorResult{dump, labels} <- translate preprocessors cMemorySize memoryFillBytes fn src

    pc <- maybeToRight "_start label should be defined." (labels !? "_start")
    let mIoStreams = bimap (map int2mword) (map int2mword) <$> fromMaybe mempty cMemoryMappedIoFlat
        ioDump = mkIoMem mIoStreams dump
        st :: st = initState conf (fromEnum pc) ioDump isaGen

    (traceLog, finalState) <- powerOn cLimit lStateLog labels st

    let results = map (prepareReport trResult verbose finalState traceLog) reports
        isSuccess = all fst results
        reportTexts = map snd results

    return $
        Result
            { rTrace = unlines $ map (T.strip . ("---\n" <>)) reportTexts
            , rWarnings = warnings
            , rLabels = labels
            , rSuccess = isSuccess
            , rDump = dumpCells dump
            }
    where
        int2mword x
            | fromEnum (minBound :: w) <= x && x <= fromEnum (maxBound :: w) =
                toEnum x
            | fromEnum (minBound :: Unsign w) <= x && x <= fromEnum (maxBound :: Unsign w) =
                toSign $ toEnum x
            | otherwise =
                error $ "integer value out of machine word range: " <> show x

        randomInts :: (Int, Int) -> Random.StdGen -> [Int]
        randomInts range gen =
            let (val, gen') = Random.uniformR range gen
             in val : randomInts range gen'
