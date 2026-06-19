{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Analyze
--
-- Request and response types for the @POST /_analyze@ and
-- @POST \/{index}\\/_analyze@ endpoints, which run the analysis
-- pipeline (character filters, tokenizer, token filters) on text
-- without indexing it.
--
-- The request only references analyzers, tokenizers, char filters and
-- token filters by name (built-in or already configured in an index
-- mapping or setting). Inline analyzer definitions (the
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Analysis.Analysis'
-- family of types) are not accepted here; the @explain@ variant of the
-- endpoint, which returns a different response shape, is tracked
-- separately.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/indices-analyze.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/analyze/>.
module Database.Bloodhound.Internal.Versions.Common.Types.Analyze
  ( AnalyzeRequest (..),
    AnalyzeResponse (..),
    AnalyzeToken (..),
    TokenKind (..),

    -- * Optics
    analyzeRequestTextLens,
    analyzeRequestAnalyzerLens,
    analyzeRequestTokenizerLens,
    analyzeRequestFilterLens,
    analyzeRequestCharFilterLens,
    analyzeRequestFieldLens,
    analyzeRequestNormalizerLens,
    analyzeResponseTokensLens,
    analyzeTokenTokenLens,
    analyzeTokenStartOffsetLens,
    analyzeTokenEndOffsetLens,
    analyzeTokenTypeLens,
    analyzeTokenPositionLens,
    analyzeTokenKindLens,
  )
where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName (..),
  )
import Optics.Lens

-- | Body for @POST /_analyze@ and @POST /{index}/_analyze@.
--
-- The 'analyzeRequestText' list is sent to the server as a JSON array;
-- Elasticsearch treats each element as a separate value, incrementing
-- the position counter with a gap between values. All other fields are
-- optional and reference named analyzers, tokenizers, filters or
-- normalizers (built-in or previously configured via index settings).
data AnalyzeRequest = AnalyzeRequest
  { analyzeRequestText :: [Text],
    analyzeRequestAnalyzer :: Maybe Text,
    analyzeRequestTokenizer :: Maybe Text,
    analyzeRequestFilter :: Maybe [Text],
    analyzeRequestCharFilter :: Maybe [Text],
    analyzeRequestField :: Maybe FieldName,
    analyzeRequestNormalizer :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AnalyzeRequest where
  toJSON req =
    object $
      [ "text" .= analyzeRequestText req
      ]
        <> catMaybes
          [ ("analyzer" .=) <$> analyzeRequestAnalyzer req,
            ("tokenizer" .=) <$> analyzeRequestTokenizer req,
            ("filter" .=) <$> analyzeRequestFilter req,
            ("char_filter" .=) <$> analyzeRequestCharFilter req,
            (\(FieldName f) -> ("field" .= f)) <$> analyzeRequestField req,
            ("normalizer" .=) <$> analyzeRequestNormalizer req
          ]

-- | Lenses for 'AnalyzeRequest'.
analyzeRequestTextLens :: Lens' AnalyzeRequest [Text]
analyzeRequestTextLens = lens analyzeRequestText (\x y -> x {analyzeRequestText = y})

analyzeRequestAnalyzerLens :: Lens' AnalyzeRequest (Maybe Text)
analyzeRequestAnalyzerLens = lens analyzeRequestAnalyzer (\x y -> x {analyzeRequestAnalyzer = y})

analyzeRequestTokenizerLens :: Lens' AnalyzeRequest (Maybe Text)
analyzeRequestTokenizerLens = lens analyzeRequestTokenizer (\x y -> x {analyzeRequestTokenizer = y})

analyzeRequestFilterLens :: Lens' AnalyzeRequest (Maybe [Text])
analyzeRequestFilterLens = lens analyzeRequestFilter (\x y -> x {analyzeRequestFilter = y})

analyzeRequestCharFilterLens :: Lens' AnalyzeRequest (Maybe [Text])
analyzeRequestCharFilterLens = lens analyzeRequestCharFilter (\x y -> x {analyzeRequestCharFilter = y})

analyzeRequestFieldLens :: Lens' AnalyzeRequest (Maybe FieldName)
analyzeRequestFieldLens = lens analyzeRequestField (\x y -> x {analyzeRequestField = y})

analyzeRequestNormalizerLens :: Lens' AnalyzeRequest (Maybe Text)
analyzeRequestNormalizerLens = lens analyzeRequestNormalizer (\x y -> x {analyzeRequestNormalizer = y})

-- | Response body for the @/_analyze@ endpoint. The server returns the
-- resulting token stream under the @tokens@ key.
data AnalyzeResponse = AnalyzeResponse
  { analyzeResponseTokens :: [AnalyzeToken]
  }
  deriving stock (Eq, Show)

instance FromJSON AnalyzeResponse where
  parseJSON =
    withObject "AnalyzeResponse" $ \o ->
      AnalyzeResponse
        <$> o
          .: "tokens"

analyzeResponseTokensLens :: Lens' AnalyzeResponse [AnalyzeToken]
analyzeResponseTokensLens = lens analyzeResponseTokens (\x y -> x {analyzeResponseTokens = y})

-- | A single token produced by the analysis pipeline.
data AnalyzeToken = AnalyzeToken
  { analyzeTokenToken :: Text,
    analyzeTokenStartOffset :: Int,
    analyzeTokenEndOffset :: Int,
    analyzeTokenType :: Text,
    analyzeTokenPosition :: Int,
    analyzeTokenKind :: TokenKind
  }
  deriving stock (Eq, Show)

instance FromJSON AnalyzeToken where
  parseJSON =
    withObject "AnalyzeToken" $ \o -> do
      analyzeTokenToken <- o .: "token"
      analyzeTokenStartOffset <- o .: "start_offset"
      analyzeTokenEndOffset <- o .: "end_offset"
      analyzeTokenType <- o .: "type"
      analyzeTokenPosition <- o .: "position"
      analyzeTokenKind <- o .:? "kind" .!= TokenKindWord
      pure AnalyzeToken {..}

analyzeTokenTokenLens :: Lens' AnalyzeToken Text
analyzeTokenTokenLens = lens analyzeTokenToken (\x y -> x {analyzeTokenToken = y})

analyzeTokenStartOffsetLens :: Lens' AnalyzeToken Int
analyzeTokenStartOffsetLens = lens analyzeTokenStartOffset (\x y -> x {analyzeTokenStartOffset = y})

analyzeTokenEndOffsetLens :: Lens' AnalyzeToken Int
analyzeTokenEndOffsetLens = lens analyzeTokenEndOffset (\x y -> x {analyzeTokenEndOffset = y})

analyzeTokenTypeLens :: Lens' AnalyzeToken Text
analyzeTokenTypeLens = lens analyzeTokenType (\x y -> x {analyzeTokenType = y})

analyzeTokenPositionLens :: Lens' AnalyzeToken Int
analyzeTokenPositionLens = lens analyzeTokenPosition (\x y -> x {analyzeTokenPosition = y})

analyzeTokenKindLens :: Lens' AnalyzeToken TokenKind
analyzeTokenKindLens = lens analyzeTokenKind (\x y -> x {analyzeTokenKind = y})

-- | The @kind@ attribute reported by some backends (notably
-- OpenSearch) on each token. Defaults to 'TokenKindWord' when the
-- server omits the field, which matches Elasticsearch's response shape.
data TokenKind
  = TokenKindWord
  | TokenKindPunct
  | TokenKindSymbol
  | TokenKindOther Text
  deriving stock (Eq, Show)

instance FromJSON TokenKind where
  parseJSON =
    withText "TokenKind" $ \t -> case t of
      "WORD" -> pure TokenKindWord
      "PUNCT" -> pure TokenKindPunct
      "SYMBOL" -> pure TokenKindSymbol
      _ -> pure (TokenKindOther t)
