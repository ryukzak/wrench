{-# LANGUAGE TemplateHaskell #-}

module Wrench.Translator.Parser.Checked (
    ParserConflict (..),
    checkUniqueKeys,
    checkPrefixSafe,
    formatParserConflict,
    checkedPrefixTable,
    checkedPrefixDispatch,
    checkedUniqueDispatch,
) where

import Data.Text qualified as T
import Language.Haskell.TH (Exp, Q, appE, listE, litE, stringL, tupE)
import Relude
import Text.Megaparsec (choice)

data ParserConflict
    = EmptyKey Int
    | DuplicateKey String Int Int
    | PrefixShadow String Int String Int
    deriving (Eq, Show)

formatParserConflict :: ParserConflict -> String
formatParserConflict = \case
    EmptyKey i ->
        "parser conflict: empty key at index " <> show i
    DuplicateKey k i j ->
        "parser conflict: duplicate key " <> show k <> " at indices " <> show i <> " and " <> show j
    PrefixShadow k1 i k2 j ->
        "parser conflict: prefix "
            <> show k1
            <> " (index "
            <> show i
            <> ") shadows "
            <> show k2
            <> " (index "
            <> show j
            <> ")"

checkUniqueKeys :: [String] -> Either ParserConflict ()
checkUniqueKeys = go . zip [0 ..]
    where
        go [] = Right ()
        go ((i, k) : rest)
            | null k = Left (EmptyKey i)
            | Just (j, _) <- find ((== k) . snd) rest = Left (DuplicateKey k i j)
            | otherwise = go rest

-- | Reject empty keys, duplicates, and earlier keys that are prefixes of later ones.
checkPrefixSafe :: [String] -> Either ParserConflict ()
checkPrefixSafe = go . zip [0 ..]
    where
        go [] = Right ()
        go ((i, k) : rest)
            | null k = Left (EmptyKey i)
            | Just (j, _) <- find ((== k) . snd) rest = Left (DuplicateKey k i j)
            | Just (j, k2) <- find ((k `isPrefixOf`) . snd) rest = Left (PrefixShadow k i k2 j)
            | otherwise = go rest

validateKeys :: ([String] -> Either ParserConflict ()) -> [String] -> Q ()
validateKeys check ks =
    case check ks of
        Right () -> return ()
        Left err -> fail (formatParserConflict err)

checkedPrefixTable :: [(String, Q Exp)] -> Q Exp
checkedPrefixTable entries = do
    validateKeys checkPrefixSafe (map fst entries)
    listE [tupE [[|T.pack $(litE (stringL k))|], val] | (k, val) <- entries]

checkedPrefixDispatch :: [(String, Q Exp)] -> Q Exp
checkedPrefixDispatch entries = do
    validateKeys checkPrefixSafe (map fst entries)
    let branches = listE [appE fn (litE (stringL k)) | (k, fn) <- entries]
     in [|choice $branches|]

checkedUniqueDispatch :: [(String, Q Exp)] -> Q Exp
checkedUniqueDispatch entries = do
    validateKeys checkUniqueKeys (map fst entries)
    let branches = listE [appE fn (litE (stringL k)) | (k, fn) <- entries]
     in [|choice $branches|]
