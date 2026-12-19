module Stuno.Report.Json
  ( JsonFormat (..)
  , encodeDeterministicJson
  ) where

import Data.Aeson (ToJSON (..), Value (..), fromEncoding)
import Data.Aeson.Encode.Pretty
  ( Config (..)
  , Indent (..)
  , NumberFormat (..)
  , defConfig
  , encodePretty'
  )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy (ByteString)
import Data.List (intersperse, sortOn)
import Data.Vector qualified as V

data JsonFormat
  = PrettyJson
  | CompactJson
  deriving stock (Eq, Show)

encodeDeterministicJson :: JsonFormat -> Value -> ByteString
encodeDeterministicJson format value =
  case format of
    PrettyJson ->
      encodePretty'
        defConfig
          { confIndent = Spaces 2
          , confCompare = compare
          , confNumFormat = Generic
          , confTrailingNewline = False
          }
        value
    CompactJson ->
      B.toLazyByteString (encodeCompactBuilder value)

encodeCompactBuilder :: Value -> Builder
encodeCompactBuilder value =
  case value of
    Object keyMap ->
      B.char7 '{'
        <> mconcat (intersperse (B.char7 ',') (map encodePair sortedPairs))
        <> B.char7 '}'
      where
        sortedPairs = sortOn (Key.toText . fst) (KM.toList keyMap)
        encodePair (k, v) =
          fromEncoding (toEncoding (Key.toText k))
            <> B.char7 ':'
            <> encodeCompactBuilder v
    Array vec ->
      B.char7 '['
        <> mconcat (intersperse (B.char7 ',') (map encodeCompactBuilder (V.toList vec)))
        <> B.char7 ']'
    primitive ->
      fromEncoding (toEncoding primitive)
