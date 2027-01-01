{-# LANGUAGE ScopedTypeVariables #-}

module Wrench.Translator.Parser.DataSection (
    dataSection,
) where

import Data.List (singleton)
import Relude
import Text.Megaparsec (between, choice, getSourcePos, manyTill, sepBy, try)
import Text.Megaparsec.Char (char, hspace1, string)
import Text.Megaparsec.Char.Lexer (charLiteral)
import Wrench.Translator.Parser.Misc
import Wrench.Translator.Parser.Types
import Wrench.Translator.Types

dataSection :: (IsWord w) => String -> Parser (Section isa w Text)
dataSection cstart = do
    string ".data" >> eol' cstart
    items <-
        catMaybes
            <$> many
                ( choice
                    [ nothing (hspace1 <|> eol' cstart)
                    , Just . Item <$> dataSectionItemM cstart
                    , Just . Org <$> orgDirective cstart
                    ]
                )
    return $ Data (sectionOrg items) $ sectionItems items

dataSectionItemM :: (IsWord w) => String -> Parser (DataToken w Text)
dataSectionItemM cstart = do
    n <- label
    hspace1
    DataToken n <$> dataValue cstart

dataValue :: forall w. (IsWord w) => String -> Parser (DataValue w Text)
dataValue cstart =
    choice
        [ directive ".byte" $ DByte <$> items byteItem
        , directive ".word" $ DWord <$> items wordItem
        , directive ".space" $ do
            size <- sizeLiteral @w
            fill <- optional (try comma *> (byteLiteral <|> byteChar))
            return $ DSpace size fill
        ]
    where
        byteItem = stringArray <|> (singleton <$> byteLiteral)
        wordItem = (map Literal <$> stringArray) <|> (singleton <$> operand)
        operand = (Literal <$> wordLiteral) <|> (LabelAddress <$> getSourcePos <*> labelRef)
        items :: Parser [a] -> Parser [a]
        items item = concat <$> sepBy item (try comma)
        directive keyword value = string keyword *> hspace1 *> value <* eol' cstart

byteChar :: Parser Word8
byteChar = do
    c <- between (char '\'') (char '\'') charLiteral
    when (ord c > 255) $ fail "character doesn't fit a byte"
    return $ fromIntegral (ord c)

stringArray :: (Num a) => Parser [a]
stringArray = do
    _ <- quote
    strings <- manyTill charLiteral quote
    return $ map (fromIntegral . ord) strings
    where
        quote = char '\''
