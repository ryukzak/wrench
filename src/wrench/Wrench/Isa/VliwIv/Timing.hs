module Wrench.Isa.VliwIv.Timing (
    Opcode (..),
    Unit (..),
    Pipeline,
    initial,
    configure,
    cycleNumber,
    checkAccess,
    checkHalt,
    issue,
    writeBack,
    advance,
    pendingWrites,
) where

import Data.Aeson (Object, (.!=), (.:!))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.List (partition)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Relude

data Opcode = Addi | Add | Sub | Mul | Mulh | Div | Rem | Sll | Srl | Sra | And | Or | Xor | Slti | Lui | Mv
    deriving (Bounded, Enum, Eq, Ord, Show)

mnemonic :: Opcode -> Text
mnemonic = T.toLower . show

data Unit = ALU1 | ALU2 deriving (Eq, Ord, Show)

type Cycle = Integer

-- A pipelined divider can accept another division before the ALU is idle.
data Availability = Availability {idleAt :: !Cycle, divideAt :: !Cycle}
    deriving (Show)

data Write r w = Write !Unit !Opcode !Cycle !r !w
    deriving (Show)

data Pipeline r w = Pipeline
    { latencies :: !(Map Opcode Cycle)
    , divII :: !Cycle
    , cycleNumber :: !Cycle
    , alu1 :: !Availability
    , alu2 :: !Availability
    , writes :: ![Write r w]
    }
    deriving (Show)

initial :: Pipeline r w
initial = Pipeline mempty 1 0 free free []
    where
        free = Availability 0 0

configure :: Object -> Either Text (Pipeline r w)
configure = first (("isa_options: " <>) . toText) . parseEither parse
    where
        parse obj = do
            forM_ (KM.keys obj) $ \key ->
                unless (key == "latency" || key == "div_ii")
                    $ fail
                    $ "unknown setting " <> show key
            table <- obj .:! "latency" .!= mempty
            times <- forM (M.toList table) $ \(name, n) -> do
                op <-
                    maybe (fail $ "unknown ALU operation " <> toString name) pure $
                        find ((== name) . mnemonic) [minBound .. maxBound]
                (op,) <$> positive ("latency." <> name) n
            let latencies = M.fromList times
            interval <- obj .:! "div_ii"
            divII <- maybe (pure $ M.findWithDefault 1 Div latencies) (positive "div_ii") interval
            pure initial{latencies, divII}

        positive (name :: Text) (n :: Int)
            | n > 0 = pure (toInteger n)
            | otherwise = fail $ toString name <> " must be positive"

issue :: Unit -> Opcode -> Pipeline r w -> Either Text (Cycle, Pipeline r w)
issue unit op p@Pipeline{latencies, divII, cycleNumber = now, alu1, alu2} = do
    let Availability{idleAt, divideAt} = case unit of
            ALU1 -> alu1
            ALU2 -> alu2
        available = if op == Div then divideAt else idleAt
        ready = now + M.findWithDefault 1 op latencies
        nextDiv = if op == Div then now + divII else max divideAt ready
        reserved = Availability ready nextDiv
    when (now < available)
        $ Left
        $ show unit <> " busy for " <> mnemonic op <> " until cycle " <> show available
    pure
        ( ready
        , case unit of
            ALU1 -> p{alu1 = reserved}
            ALU2 -> p{alu2 = reserved}
        )

checkAccess :: (Eq r, Show r) => Pipeline r w -> r -> Either Text ()
checkAccess Pipeline{writes} r =
    forM_ writes $ \(Write unit op ready rd _) ->
        when (rd == r)
            $ Left
            $ T.toLower (show r) <> " pending from " <> show unit <> " " <> mnemonic op <> " until cycle " <> show ready

-- The halt bundle includes its final writeback cycle.
checkHalt :: Pipeline r w -> Either Text ()
checkHalt Pipeline{cycleNumber, alu1, alu2} =
    let end = max (idleAt alu1) (idleAt alu2)
     in when (end > cycleNumber + 1)
            $ Left
            $ "halt before ALU completion at cycle " <> show end

writeBack :: Unit -> Opcode -> Cycle -> r -> w -> Pipeline r w -> Pipeline r w
writeBack unit op ready rd value p@Pipeline{writes} =
    p{writes = Write unit op ready rd value : writes}

advance :: Pipeline r w -> ([(r, w)], Pipeline r w)
advance p@Pipeline{cycleNumber, writes} =
    let next = cycleNumber + 1
        (done, pending) = partition (\(Write _ _ ready _ _) -> ready <= next) writes
     in ([(r, v) | Write _ _ _ r v <- done], p{cycleNumber = next, writes = pending})

pendingWrites :: (Show r) => Pipeline r w -> Text
pendingWrites Pipeline{writes = []} = "-"
pendingWrites Pipeline{writes} =
    T.intercalate ", " [T.toLower (show r) <> "@" <> show ready | Write _ _ ready r _ <- sortOn order writes]
    where
        order (Write unit _ ready _ _) = (ready, unit)
