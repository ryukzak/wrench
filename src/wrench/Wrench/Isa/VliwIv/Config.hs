module Wrench.Isa.VliwIv.Config (
    VLIWConfig (..),
    Cycle,
    AluLatency,
    InitiationInterval,
    latencyFor,
    divisionInterval,
) where

import Data.Aeson (FromJSON (..), genericParseJSON, rejectUnknownFields)
import Data.Aeson.Casing (aesonDrop, snakeCase)
import Data.Default
import Data.Map.Strict qualified as M
import Relude

type Cycle = Integer

data VLIWConfig = VLIWConfig
    { vLatency :: AluLatency
    -- ^ Cycles from issue to writeback, keyed by ALU mnemonic. Defaults to one cycle.
    , vInitiationInterval :: InitiationInterval
    -- ^ Minimum cycles between starts on one ALU. Only @div@ can overlap.
    }
    deriving (Generic, Show)

instance Default VLIWConfig where
    def = VLIWConfig{vLatency = def, vInitiationInterval = def}

instance FromJSON VLIWConfig where
    parseJSON = genericParseJSON $ (aesonDrop 1 snakeCase){rejectUnknownFields = True}

newtype AluLatency = AluLatency (Map Text Cycle)
    deriving (Show)

instance Default AluLatency where
    def = AluLatency $ M.fromList [(op, 1) | op <- words "addi add sub mul mulh div rem sll srl sra and or xor slti lui mv"]

instance FromJSON AluLatency where
    omittedField = Just def
    parseJSON value = do
        overrides <- parseJSON value
        let AluLatency defaults = def
        forM_ (M.toList overrides) $ \(op, n) -> do
            unless (M.member op defaults) $ fail $ "unknown ALU operation: " <> toString op
            when (n < 1) $ fail $ toString op <> " latency must be positive"
        return $ AluLatency (overrides `M.union` defaults)

latencyFor :: AluLatency -> Text -> Cycle
latencyFor (AluLatency times) op = M.findWithDefault 1 op times

newtype InitiationInterval = InitiationInterval
    { divisionInterval :: Maybe Cycle
    -- ^ Defaults to the configured division latency.
    }
    deriving (Show)

instance Default InitiationInterval where
    def = InitiationInterval{divisionInterval = Nothing}

instance FromJSON InitiationInterval where
    omittedField = Just def
    parseJSON value = do
        intervals <- parseJSON @(Map Text Cycle) value
        forM_ (M.toList intervals) $ \(op, n) -> do
            when (op /= "div") $ fail "only div supports an initiation interval"
            when (n < 1) $ fail "div initiation interval must be positive"
        return InitiationInterval{divisionInterval = M.lookup "div" intervals}
