module Wrench.Isa.VliwIv.Config (
    VLIWConfig (..),
    AluLatency (..),
    Cycles,
    cycles,
) where

import Data.Aeson (FromJSON (..), genericParseJSON, rejectUnknownFields)
import Data.Aeson.Casing (aesonDrop, snakeCase)
import Data.Default
import Relude

data VLIWConfig = VLIWConfig
    { vLatency :: AluLatency
    , vDivInitiationInterval :: Maybe Cycles
    }
    deriving (Generic, Show)

instance Default VLIWConfig

instance FromJSON VLIWConfig where
    parseJSON = genericParseJSON $ (aesonDrop 1 snakeCase){rejectUnknownFields = True}

data AluLatency = AluLatency
    { lAddi, lAdd, lSub, lMul, lMulh, lDiv, lRem :: Cycles
    , lSll, lSrl, lSra, lAnd, lOr, lXor, lSlti, lLui, lMv :: Cycles
    }
    deriving (Generic, Show)

instance Default AluLatency

instance FromJSON AluLatency where
    parseJSON = genericParseJSON $ (aesonDrop 1 snakeCase){rejectUnknownFields = True}
    omittedField = Just def

newtype Cycles = Cycles {cycles :: Integer}
    deriving (Show)

instance Default Cycles where
    def = Cycles 1

instance FromJSON Cycles where
    parseJSON value = do
        n <- parseJSON value
        if n > 0 then pure (Cycles n) else fail "expected a positive cycle count"
    omittedField = Just def
