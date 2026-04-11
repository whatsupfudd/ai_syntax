{-# LANGUAGE DerivingStrategies #-}

module Syntax.Tokenize
  ( TextSpan(..)
  , TokenizeCfg(..)
  , defaultTokenizeCfg
  , TokenizeErr(..)
  , segmentText
  , segmentTextWith
  , tokenizeDoc
  , tokenizeDocEither
  , tokenizeSent
  , tokenizeSentEither
  ) where

import Data.Char (isAlphaNum, isDigit, isLetter, isLower, isSpace, isUpper)
import Data.Int (Int32)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Syntax.Types

data TextSpan = TextSpan {
    charStartTS :: !Int32
  , charEndTS :: !Int32
  , textTS :: !Text
  }
  deriving stock (Eq, Ord, Show)

data TokenizeCfg = TokenizeCfg {
    splitContractionsCfg :: !Bool
  , splitPossessiveCfg :: !Bool
  , preservePunctTokensCfg :: !Bool
  , normalizeCurlyQuotesCfg :: !Bool
  , guessLemmaCfg :: !Bool
  , guessPosCfg :: !Bool
  , breakOnBlankLineCfg :: !Bool
  , breakOnSemicolonCfg :: !Bool
  , nonBreakingAbbreviationsCfg :: !(Set Text)
  }
  deriving stock (Eq, Show)

data TokenizeErr =
    NegativeTextSpanOffsetTE TextSpan
  | InvertedTextSpanTE TextSpan
  | TextSpanLengthMismatchTE TextSpan Int32
  deriving stock (Eq, Show)

data RawToken = RawToken {
    formRT :: !Text
  , charStartRT :: !Int32
  , charEndRT :: !Int32
  }
  deriving stock (Eq, Show)

data TokenSeed = TokenSeed {
    formSD :: !Text
  , charStartSD :: !Int32
  , charEndSD :: !Int32
  }
  deriving stock (Eq, Show)

defaultTokenizeCfg :: TokenizeCfg
defaultTokenizeCfg = TokenizeCfg {
    splitContractionsCfg = True
  , splitPossessiveCfg = True
  , preservePunctTokensCfg = True
  , normalizeCurlyQuotesCfg = True
  , guessLemmaCfg = True
  , guessPosCfg = True
  , breakOnBlankLineCfg = True
  , breakOnSemicolonCfg = False
  , nonBreakingAbbreviationsCfg = defaultNonBreakingAbbreviations
  }

segmentText :: Text -> [TextSpan]
segmentText = segmentTextWith defaultTokenizeCfg

segmentTextWith :: TokenizeCfg -> Text -> [TextSpan]
segmentTextWith cfg text0 =
  let
    chars0 = T.unpack text0
    n0 = length chars0
  in
  collectSentenceSpans cfg chars0 n0 (skipLeadingWhitespace chars0 0) []

tokenizeDoc :: TokenizeCfg -> Text -> [[Token]]
tokenizeDoc cfg text0 =
  let
    spans0 = segmentTextWith cfg text0
    step (nextTok0, sentIx0, acc0) span0 =
      let
        toks0 = tokenizeSentFrom cfg (TokId nextTok0) (SentId sentIx0) span0
        nextTok1 = nextTok0 + fromIntegral (length toks0)
      in
      (nextTok1, sentIx0 + 1, toks0 : acc0)
    (_, _, rev0) = foldl' step (0, 0, []) spans0
  in
  reverse rev0

tokenizeDocEither :: TokenizeCfg -> Text -> Either [TokenizeErr] [[Token]]
tokenizeDocEither cfg text0 = go 0 0 (segmentTextWith cfg text0) []
  where
  go :: Int32 -> Int32 -> [TextSpan] -> [[Token]] -> Either [TokenizeErr] [[Token]]
  go _ _ [] acc0 = Right (reverse acc0)
  go nextTok0 sentIx0 (span0 : rest0) acc0 =
    case tokenizeSentFromEither cfg (TokId nextTok0) (SentId sentIx0) span0 of
      Left errs0 -> Left errs0
      Right toks0 ->
        let nextTok1 = nextTok0 + fromIntegral (length toks0)
        in go nextTok1 (sentIx0 + 1) rest0 (toks0 : acc0)

tokenizeSent :: TokenizeCfg -> SentId -> TextSpan -> [Token]
tokenizeSent cfg sentId0 span0 =
  either (const []) id (tokenizeSentEither cfg sentId0 span0)

tokenizeSentEither :: TokenizeCfg -> SentId -> TextSpan -> Either [TokenizeErr] [Token]
tokenizeSentEither cfg sentId0 span0 =
  tokenizeSentFromEither cfg (TokId 0) sentId0 span0

tokenizeSentFromEither :: TokenizeCfg -> TokId -> SentId -> TextSpan -> Either [TokenizeErr] [Token]
tokenizeSentFromEither cfg tokBase0 sentId0 span0 =
  case validateTextSpan span0 of
    [] -> Right (tokenizeSentFrom cfg tokBase0 sentId0 span0)
    errs0 -> Left errs0

tokenizeSentFrom :: TokenizeCfg -> TokId -> SentId -> TextSpan -> [Token]
tokenizeSentFrom cfg tokBase0 sentId0 span0 =
  let
    raw0 = scanRawTokens span0
    seeds0 = concatMap (splitRawToken cfg) raw0
    kept0 =
      if cfg.preservePunctTokensCfg
        then seeds0
        else filter (not . isPunctSeed) seeds0
    poss0 = guessPosSeeds cfg kept0
  in
  zipWith3 (mkToken cfg tokBase0 sentId0) [0 ..] kept0 poss0

validateTextSpan :: TextSpan -> [TokenizeErr]
validateTextSpan span0 =
  let
    start0 = span0.charStartTS
    end0 = span0.charEndTS
    expectedWidth0 = end0 - start0
    actualWidth0 = textCharLength span0.textTS
  in
  concat
    [ [NegativeTextSpanOffsetTE span0 | start0 < 0 || end0 < 0]
    , [InvertedTextSpanTE span0 | end0 < start0]
    , [TextSpanLengthMismatchTE span0 actualWidth0 | expectedWidth0 /= actualWidth0]
    ]

collectSentenceSpans :: TokenizeCfg -> [Char] -> Int -> Int -> [TextSpan] -> [TextSpan]
collectSentenceSpans cfg chars0 n0 start0 acc0
  | start0 >= n0 = reverse acc0
  | otherwise =
      let
        end0 = findSentenceEnd cfg chars0 start0
        end1 = trimTrailingWhitespace chars0 start0 end0
        acc1 =
          if start0 < end1
            then mkTextSpan chars0 start0 end1 : acc0
            else acc0
        next0 =
          if end0 > start0
            then skipLeadingWhitespace chars0 end0
            else skipLeadingWhitespace chars0 (start0 + 1)
      in
      collectSentenceSpans cfg chars0 n0 next0 acc1

findSentenceEnd :: TokenizeCfg -> [Char] -> Int -> Int
findSentenceEnd cfg chars0 start0 = go start0
  where
  n0 = length chars0

  go ix0
    | ix0 >= n0 = n0
    | cfg.breakOnBlankLineCfg && isBlankLineBoundaryAt chars0 ix0 = ix0
    | isSentenceBoundaryAt cfg chars0 ix0 = consumeSentenceBoundary chars0 ix0
    | otherwise = go (ix0 + 1)

isSentenceBoundaryAt :: TokenizeCfg -> [Char] -> Int -> Bool
isSentenceBoundaryAt cfg chars0 ix0 =
  case safeCharAt chars0 ix0 of
    Just '.' -> isDotBoundaryAt cfg chars0 ix0
    Just '!' -> True
    Just '?' -> True
    Just ';' -> cfg.breakOnSemicolonCfg
    _ -> False

isDotBoundaryAt :: TokenizeCfg -> [Char] -> Int -> Bool
isDotBoundaryAt cfg chars0 ix0 =
  not (isDecimalPointAt chars0 ix0)
    && not (isNonBreakingAbbreviationAt cfg chars0 ix0)
    && dotLooksSentenceFinal chars0 ix0

dotLooksSentenceFinal :: [Char] -> Int -> Bool
dotLooksSentenceFinal chars0 ix0 =
  let
    boundaryEnd0 = consumeSentenceBoundary chars0 ix0
  in
  case nextNonSpaceChar chars0 boundaryEnd0 of
    Nothing -> True
    Just ch0
      | isOpeningQuoteOrBracket ch0 -> True
      | otherwise -> not (isLower ch0)

consumeSentenceBoundary :: [Char] -> Int -> Int
consumeSentenceBoundary chars0 ix0 =
  let
    afterPunct0 = consumeWhileFrom chars0 ix0 isSentencePunctChar
    afterClosers0 = consumeWhileFrom chars0 afterPunct0 isSentenceCloser
  in
  afterClosers0

isSentencePunctChar :: Char -> Bool
isSentencePunctChar ch0 = ch0 `elem` (".?!;" :: String)

isSentenceCloser :: Char -> Bool
isSentenceCloser ch0 = ch0 `elem` ("\"'”’)]}" :: String)

isOpeningQuoteOrBracket :: Char -> Bool
isOpeningQuoteOrBracket ch0 = ch0 `elem` ("\"'“‘([{" :: String)

isBlankLineBoundaryAt :: [Char] -> Int -> Bool
isBlankLineBoundaryAt chars0 ix0 =
  case safeCharAt chars0 ix0 of
    Just ch0
      | isLineBreakChar ch0 ->
          let
            afterLineBreak0 = consumeLineBreak chars0 ix0
            afterSpaces0 = consumeWhileFrom chars0 afterLineBreak0 isHorizontalSpaceChar
          in
          case safeCharAt chars0 afterSpaces0 of
            Just ch1 -> isLineBreakChar ch1
            Nothing -> False
    _ -> False

isLineBreakChar :: Char -> Bool
isLineBreakChar ch0 = ch0 == '\n' || ch0 == '\r'

isHorizontalSpaceChar :: Char -> Bool
isHorizontalSpaceChar ch0 = ch0 == ' ' || ch0 == '\t'

consumeLineBreak :: [Char] -> Int -> Int
consumeLineBreak chars0 ix0 =
  case (safeCharAt chars0 ix0, safeCharAt chars0 (ix0 + 1)) of
    (Just '\r', Just '\n') -> ix0 + 2
    (Just '\n', Just '\r') -> ix0 + 2
    (Just ch0, _) | isLineBreakChar ch0 -> ix0 + 1
    _ -> ix0

isDecimalPointAt :: [Char] -> Int -> Bool
isDecimalPointAt chars0 ix0 =
  case (safeCharAt chars0 (ix0 - 1), safeCharAt chars0 (ix0 + 1)) of
    (Just left0, Just right0) -> isDigit left0 && isDigit right0
    _ -> False

isNonBreakingAbbreviationAt :: TokenizeCfg -> [Char] -> Int -> Bool
isNonBreakingAbbreviationAt cfg chars0 ix0 =
  let
    chunk0 = T.toLower (normalizeForMatching (T.pack (abbrevChunkEndingAt chars0 ix0)))
    chunk1 = T.dropWhileEnd (== '.') chunk0
    next0 = nextNonSpaceChar chars0 (ix0 + 1)
  in
  chunk1 `S.member` cfg.nonBreakingAbbreviationsCfg
    || isSingleInitial chunk1 next0

isSingleInitial :: Text -> Maybe Char -> Bool
isSingleInitial chunk0 next0 =
  T.length chunk0 == 1
    && T.all isLetter chunk0
    && case next0 of
         Just ch0 -> isUpper ch0
         Nothing -> False

abbrevChunkEndingAt :: [Char] -> Int -> [Char]
abbrevChunkEndingAt chars0 ix0 = reverse (go (ix0 - 1) [])
  where
  go jx0 acc0 =
    case safeCharAt chars0 jx0 of
      Just ch0
        | isAbbrevChunkChar ch0 -> go (jx0 - 1) (ch0 : acc0)
      _ -> acc0

isAbbrevChunkChar :: Char -> Bool
isAbbrevChunkChar ch0 = isAlphaNum ch0 || ch0 == '.'

mkTextSpan :: [Char] -> Int -> Int -> TextSpan
mkTextSpan chars0 start0 end0 =
  TextSpan {
      charStartTS = fromIntegral start0
    , charEndTS = fromIntegral end0
    , textTS = sliceText chars0 start0 end0
    }

scanRawTokens :: TextSpan -> [RawToken]
scanRawTokens span0 =
  let
    chars0 = T.unpack span0.textTS
    n0 = length chars0
    base0 = span0.charStartTS
  in
  go chars0 n0 base0 0 []
  where
  go :: [Char] -> Int -> Int32 -> Int -> [RawToken] -> [RawToken]
  go chars0 n0 base0 ix0 acc0
    | ix0 >= n0 = reverse acc0
    | otherwise =
        case safeCharAt chars0 ix0 of
          Just ch0
            | isSpace ch0 -> go chars0 n0 base0 (ix0 + 1) acc0
            | startsEllipsisAt chars0 ix0 ->
                let jx0 = ix0 + 3
                in go chars0 n0 base0 jx0 (mkRawToken chars0 base0 ix0 jx0 : acc0)
            | startsDashRunAt chars0 ix0 ->
                let jx0 = consumeWhileFrom chars0 ix0 isDashChar
                in go chars0 n0 base0 jx0 (mkRawToken chars0 base0 ix0 jx0 : acc0)
            | isWordStartChar ch0 ->
                let jx0 = consumeWordLike chars0 ix0
                in go chars0 n0 base0 jx0 (mkRawToken chars0 base0 ix0 jx0 : acc0)
            | otherwise ->
                let jx0 = ix0 + 1
                in go chars0 n0 base0 jx0 (mkRawToken chars0 base0 ix0 jx0 : acc0)
          Nothing -> reverse acc0

mkRawToken :: [Char] -> Int32 -> Int -> Int -> RawToken
mkRawToken chars0 base0 start0 end0 =
  RawToken {
      formRT = sliceText chars0 start0 end0
    , charStartRT = base0 + fromIntegral start0
    , charEndRT = base0 + fromIntegral end0
    }

startsEllipsisAt :: [Char] -> Int -> Bool
startsEllipsisAt chars0 ix0 =
  safeCharAt chars0 ix0 == Just '.'
    && safeCharAt chars0 (ix0 + 1) == Just '.'
    && safeCharAt chars0 (ix0 + 2) == Just '.'

startsDashRunAt :: [Char] -> Int -> Bool
startsDashRunAt chars0 ix0 =
  case (safeCharAt chars0 ix0, safeCharAt chars0 (ix0 + 1)) of
    (Just ch0, Just ch1) -> isDashChar ch0 && isDashChar ch1
    _ -> False

isWordStartChar :: Char -> Bool
isWordStartChar ch0 = isAlphaNum ch0

consumeWordLike :: [Char] -> Int -> Int
consumeWordLike chars0 start0 = go (start0 + 1)
  where
  n0 = length chars0

  go ix0
    | ix0 >= n0 = n0
    | wordContinuationAt chars0 ix0 = go (ix0 + 1)
    | otherwise = ix0

wordContinuationAt :: [Char] -> Int -> Bool
wordContinuationAt chars0 ix0 =
  let
    prev0 = safeCharAt chars0 (ix0 - 1)
    cur0 = safeCharAt chars0 ix0
    next0 = safeCharAt chars0 (ix0 + 1)
  in
  case cur0 of
    Just ch0
      | isAlphaNum ch0 -> True
      | isApostropheChar ch0 ->
          maybe False isAlphaNum prev0 && maybe False isAlphaNum next0
      | isDashChar ch0 ->
          maybe False isAlphaNum prev0 && maybe False isAlphaNum next0
      | ch0 == '.' ->
          maybe False isAlphaNum prev0 && maybe False isAlphaNum next0
      | ch0 == ',' ->
          maybe False isDigit prev0 && maybe False isDigit next0
      | ch0 == ':' ->
          maybe False isDigit prev0 && maybe False isDigit next0
      | ch0 == '/' ->
          maybe False isDigit prev0 && maybe False isDigit next0
      | otherwise -> False
    Nothing -> False

splitRawToken :: TokenizeCfg -> RawToken -> [TokenSeed]
splitRawToken cfg raw0
  | isPunctText raw0.formRT = [seedFromRaw raw0]
  | not cfg.splitContractionsCfg = [seedFromRaw raw0]
  | otherwise = splitWordSeed cfg raw0

splitWordSeed :: TokenizeCfg -> RawToken -> [TokenSeed]
splitWordSeed cfg raw0 =
  case splitOffContractionSuffix cfg raw0.formRT of
    Nothing -> [seedFromRaw raw0]
    Just (stem0, suff0) ->
      let
        stemLen0 = textCharLength stem0
        splitAt0 = raw0.charStartRT + stemLen0
        stemRaw0 =
          RawToken {
              formRT = stem0
            , charStartRT = raw0.charStartRT
            , charEndRT = splitAt0
            }
        suffRaw0 =
          RawToken {
              formRT = suff0
            , charStartRT = splitAt0
            , charEndRT = raw0.charEndRT
            }
      in
      splitWordSeed cfg stemRaw0 <> [seedFromRaw suffRaw0]

seedFromRaw :: RawToken -> TokenSeed
seedFromRaw raw0 =
  TokenSeed {
      formSD = raw0.formRT
    , charStartSD = raw0.charStartRT
    , charEndSD = raw0.charEndRT
    }

splitOffContractionSuffix :: TokenizeCfg -> Text -> Maybe (Text, Text)
splitOffContractionSuffix cfg form0 =
  let
    norm0 = T.toLower (normalizeForMatching form0)
    suffixes0 =
      [ "n't"
      , "'ll"
      , "'re"
      , "'ve"
      , "'d"
      , "'m"
      ] <> ["'s" | cfg.splitPossessiveCfg]
  in
  do
    suff0 <- listToMaybe [s0 | s0 <- suffixes0, contractionSuffixMatches norm0 s0]
    let
      formLen0 = textCharLength form0
      suffLen0 = textCharLength suff0
      stemLen0 = formLen0 - suffLen0
    if stemLen0 <= 0
      then Nothing
      else
        let
          (stem0, suff1) = splitTextAtChars (fromIntegral stemLen0) form0
        in
        Just (stem0, suff1)

contractionSuffixMatches :: Text -> Text -> Bool
contractionSuffixMatches norm0 suff0 =
  T.isSuffixOf suff0 norm0 && T.length norm0 > T.length suff0

isPunctSeed :: TokenSeed -> Bool
isPunctSeed seed0 = isPunctText seed0.formSD

isPunctText :: Text -> Bool
isPunctText text0 =
  not (T.null text0) && T.all isTokenPunctChar text0

isTokenPunctChar :: Char -> Bool
isTokenPunctChar ch0 = not (isAlphaNum ch0) && not (isSpace ch0)

guessPosSeeds :: TokenizeCfg -> [TokenSeed] -> [Pos]
guessPosSeeds cfg seeds0 =
  let
    forms0 = map (.formSD) seeds0
    norms0 = map (T.toLower . normalizeForMatching) forms0
    simplePosAt ix0 = guessPosSimple cfg ix0 (forms0 !! ix0) (norms0 !! ix0)
    simplePosMaybe ix0 =
      if ix0 < 0 || ix0 >= length forms0
        then Nothing
        else Just (simplePosAt ix0)
    determinerFollower pos0 =
      case pos0 of
        Just AdjPos -> True
        Just NounPos -> True
        Just ProperPos -> True
        Just NumPos -> True
        _ -> False
    guessPosAt ix0 =
      let
        norm0 = norms0 !! ix0
        nextPos0 = simplePosMaybe (ix0 + 1)
      in
      case norm0 of
        "that" ->
          if determinerFollower nextPos0
            then DetPos
            else CompPos
        "which" ->
          if determinerFollower nextPos0
            then DetPos
            else PronPos
        "what" ->
          if determinerFollower nextPos0
            then DetPos
            else PronPos
        "whose" ->
          if determinerFollower nextPos0
            then DetPos
            else PronPos
        _ -> simplePosAt ix0
  in
  [guessPosAt ix0 | ix0 <- [0 .. length forms0 - 1]]

guessPosSimple :: TokenizeCfg -> Int -> Text -> Text -> Pos
guessPosSimple cfg ix0 form0 norm0
  | not cfg.guessPosCfg = UnknownPos
  | isPunctText form0 = PunctPos
  | isNumericLike norm0 = NumPos
  | norm0 `S.member` detWords = DetPos
  | norm0 `S.member` pronWords = PronPos
  | norm0 `S.member` conjWords = ConjPos
  | norm0 `S.member` prepWords = PrepPos
  | norm0 `S.member` compWords = CompPos
  | norm0 `S.member` modalWords = ModalPos
  | norm0 `S.member` auxWords = AuxPos
  | norm0 `S.member` contractionPartWords = partLikePos norm0
  | seemsAdverb norm0 = AdvPos
  | seemsAdjective norm0 = AdjPos
  | seemsVerb norm0 = VerbPos
  | looksProperLike ix0 form0 norm0 = ProperPos
  | otherwise = NounPos

partLikePos :: Text -> Pos
partLikePos norm0 =
  case norm0 of
    "n't" -> PartPos
    "'s" -> PartPos
    "'ll" -> ModalPos
    "'d" -> ModalPos
    "'m" -> AuxPos
    "'re" -> AuxPos
    "'ve" -> AuxPos
    _ -> PartPos

looksProperLike :: Int -> Text -> Text -> Bool
looksProperLike ix0 form0 norm0 =
  let
    chars0 = T.unpack form0
    hasUpper0 = any isUpper chars0
    allCaps0 = not (null chars0) && all (\ch0 -> not (isLetter ch0) || isUpper ch0) chars0
    startsUpper0 =
      case chars0 of
        ch0 : _ -> isUpper ch0
        [] -> False
    alphaish0 = all (\ch0 -> isLetter ch0 || ch0 `elem` (".-'’" :: String)) chars0
    closed0 = norm0 `S.member` closedClassWords
  in
  alphaish0
    && hasUpper0
    && not closed0
    && (allCaps0 || ix0 > 0 || startsUpper0)

seemsAdverb :: Text -> Bool
seemsAdverb norm0 =
  any (`T.isSuffixOf` norm0) ["ly", "ward", "wards", "wise"]

seemsAdjective :: Text -> Bool
seemsAdjective norm0 =
  any (`T.isSuffixOf` norm0)
    [ "ous"
    , "ful"
    , "able"
    , "ible"
    , "al"
    , "ive"
    , "less"
    , "ish"
    , "ic"
    , "ary"
    , "ory"
    ]

seemsVerb :: Text -> Bool
seemsVerb norm0 =
  norm0 `S.member` commonVerbWords
    || any (`T.isSuffixOf` norm0) ["ing", "ed", "en"]
    || (T.length norm0 > 2 && T.isSuffixOf "s" norm0 && not (T.isSuffixOf "ss" norm0))

isNumericLike :: Text -> Bool
isNumericLike norm0 =
  let
    digits0 = T.filter isDigit norm0
  in
  not (T.null digits0)
    && T.all (\ch0 -> isDigit ch0 || ch0 `elem` (".,:/%+-" :: String)) norm0

mkToken :: TokenizeCfg -> TokId -> SentId -> Int32 -> TokenSeed -> Pos -> Token
mkToken cfg tokBase0 sentId0 tokIx0 seed0 pos0 =
  let
    TokId baseIx0 = tokBase0
    form0 = seed0.formSD
    lemma0 = guessLemma cfg pos0 form0
    feats0 = buildTokenFeats form0 lemma0 pos0
  in
  Token {
      uidTK = TokId (baseIx0 + tokIx0)
    , sentTK = sentId0
    , formTK = form0
    , lemmaTK = lemma0
    , posTK = pos0
    , featsTK = feats0
    , spanTK =
        Span {
            charStartSP = seed0.charStartSD
          , charEndSP = seed0.charEndSD
          , tokStartSP = tokIx0
          , tokEndSP = tokIx0 + 1
          }
    }

guessLemma :: TokenizeCfg -> Pos -> Text -> Text
guessLemma cfg pos0 form0 =
  let
    rawNorm0 =
      if cfg.normalizeCurlyQuotesCfg
        then normalizeForMatching form0
        else form0
    lower0 = T.toLower (normalizeForMatching form0)
  in
  if not cfg.guessLemmaCfg
    then rawNorm0
    else
      case lower0 of
        "n't" -> "not"
        "'m" -> "be"
        "'re" -> "be"
        "'s" -> "'s"
        "'ve" -> "have"
        "'ll" -> "will"
        "'d" -> "would"
        "ca" -> "can"
        "wo" -> "will"
        "sha" -> "shall"
        _
          | pos0 == ProperPos -> stripTrailingDots rawNorm0
          | otherwise -> lemmatizeLower lower0 pos0

lemmatizeLower :: Text -> Pos -> Text
lemmatizeLower lower0 pos0 =
  fromMaybe fallback0 (M.lookup lower0 irregularLemmaMap)
  where
  fallback0 =
    case pos0 of
      NounPos -> nounLemma lower0
      VerbPos -> verbLemma lower0
      AuxPos -> verbLemma lower0
      ModalPos -> lower0
      _ -> stripTrailingDots lower0

nounLemma :: Text -> Text
nounLemma lower0
  | T.length lower0 > 3 && T.isSuffixOf "ies" lower0 = T.dropEnd 3 lower0 <> "y"
  | T.length lower0 > 4 && any (`T.isSuffixOf` lower0) ["ches", "shes"] = T.dropEnd 2 lower0
  | T.length lower0 > 3 && any (`T.isSuffixOf` lower0) ["ses", "xes", "zes"] = T.dropEnd 2 lower0
  | T.length lower0 > 2 && T.isSuffixOf "s" lower0 && not (T.isSuffixOf "ss" lower0) = T.dropEnd 1 lower0
  | otherwise = stripTrailingDots lower0

verbLemma :: Text -> Text
verbLemma lower0
  | Just lemma0 <- M.lookup lower0 irregularLemmaMap = lemma0
  | T.length lower0 > 4 && T.isSuffixOf "ying" lower0 = T.dropEnd 4 lower0 <> "ie"
  | T.length lower0 > 4 && T.isSuffixOf "ing" lower0 = undoubleFinalConsonant (T.dropEnd 3 lower0)
  | T.length lower0 > 4 && T.isSuffixOf "ied" lower0 = T.dropEnd 3 lower0 <> "y"
  | T.length lower0 > 3 && T.isSuffixOf "ed" lower0 = undoubleFinalConsonant (T.dropEnd 2 lower0)
  | T.length lower0 > 3 && T.isSuffixOf "ies" lower0 = T.dropEnd 3 lower0 <> "y"
  | T.length lower0 > 3 && any (`T.isSuffixOf` lower0) ["oes", "xes", "zes", "ches", "shes", "sses"] = T.dropEnd 2 lower0
  | T.length lower0 > 2 && T.isSuffixOf "s" lower0 && not (T.isSuffixOf "ss" lower0) = T.dropEnd 1 lower0
  | otherwise = stripTrailingDots lower0

undoubleFinalConsonant :: Text -> Text
undoubleFinalConsonant text0 =
  case reverse (T.unpack text0) of
    c0 : c1 : rest0
      | c0 == c1 && isConsonantChar c0 -> T.pack (reverse (c1 : rest0))
    _ -> text0

isConsonantChar :: Char -> Bool
isConsonantChar ch0 =
  isLetter ch0 && toLowerAscii ch0 `notElem` ("aeiou" :: String)

buildTokenFeats :: Text -> Text -> Pos -> FeatMap
buildTokenFeats form0 lemma0 pos0 =
  let
    lower0 = T.toLower (normalizeForMatching form0)
  in
  M.unions
    [ M.singleton LemmaFK (AtomF lemma0)
    , pronounFeats lower0
    , determinerFeats lower0
    , whFeats lower0
    , nominalFeats lower0 pos0
    , verbalFeats lower0 pos0
    , polarityFeats lower0
    ]

pronounFeats :: Text -> FeatMap
pronounFeats lower0 =
  case lower0 of
    "i" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p1"), (CaseFK, "nom")]
    "me" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p1"), (CaseFK, "obj")]
    "we" -> mkAtomFeats [(NumberFK, "pl"), (PersonFK, "p1"), (CaseFK, "nom")]
    "us" -> mkAtomFeats [(NumberFK, "pl"), (PersonFK, "p1"), (CaseFK, "obj")]
    "you" -> mkAtomFeats [(PersonFK, "p2")]
    "he" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3"), (CaseFK, "nom"), (GenderFK, "masc")]
    "him" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3"), (CaseFK, "obj"), (GenderFK, "masc")]
    "she" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3"), (CaseFK, "nom"), (GenderFK, "fem")]
    "her" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3"), (CaseFK, "obj"), (GenderFK, "fem")]
    "it" -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3"), (GenderFK, "neut")]
    "they" -> mkAtomFeats [(NumberFK, "pl"), (PersonFK, "p3"), (CaseFK, "nom")]
    "them" -> mkAtomFeats [(NumberFK, "pl"), (PersonFK, "p3"), (CaseFK, "obj")]
    "who" -> mkAtomFeats [(WhFK, "true")]
    "whom" -> mkAtomFeats [(WhFK, "true"), (CaseFK, "obj")]
    "what" -> mkAtomFeats [(WhFK, "true")]
    "which" -> mkAtomFeats [(WhFK, "true")]
    "whose" -> mkAtomFeats [(WhFK, "true")]
    _ -> M.empty

determinerFeats :: Text -> FeatMap
determinerFeats lower0 =
  case lower0 of
    "the" -> M.fromList [(DefiniteFK, BoolF True)]
    "a" -> M.fromList [(DefiniteFK, BoolF False), (NumberFK, AtomF "sg")]
    "an" -> M.fromList [(DefiniteFK, BoolF False), (NumberFK, AtomF "sg")]
    "this" -> M.fromList [(DefiniteFK, BoolF True), (NumberFK, AtomF "sg")]
    "that" -> M.fromList [(DefiniteFK, BoolF True), (NumberFK, AtomF "sg")]
    "these" -> M.fromList [(DefiniteFK, BoolF True), (NumberFK, AtomF "pl")]
    "those" -> M.fromList [(DefiniteFK, BoolF True), (NumberFK, AtomF "pl")]
    "every" -> M.fromList [(QuantFK, AtomF "forall"), (NumberFK, AtomF "sg")]
    "each" -> M.fromList [(QuantFK, AtomF "forall"), (NumberFK, AtomF "sg")]
    "all" -> M.fromList [(QuantFK, AtomF "forall")]
    "some" -> M.fromList [(QuantFK, AtomF "exists")]
    "any" -> M.fromList [(QuantFK, AtomF "exists")]
    "no" -> M.fromList [(PolarityFK, AtomF "neg")]
    _ -> M.empty

whFeats :: Text -> FeatMap
whFeats lower0
  | lower0 `S.member` whWords = M.singleton WhFK (BoolF True)
  | otherwise = M.empty

nominalFeats :: Text -> Pos -> FeatMap
nominalFeats lower0 pos0 =
  case pos0 of
    ProperPos -> mkAtomFeats [(NumberFK, "sg"), (PersonFK, "p3")]
    NounPos ->
      let
        number0 = if looksPluralNoun lower0 then "pl" else "sg"
      in
      mkAtomFeats [(NumberFK, number0)]
    _ -> M.empty

verbalFeats :: Text -> Pos -> FeatMap
verbalFeats lower0 pos0 =
  case pos0 of
    ModalPos ->
      M.fromList [(FinFK, BoolF True), (MoodFK, AtomF "modal")]
    AuxPos ->
      M.unions [finiteVerbFeats lower0, agreementVerbFeats lower0]
    VerbPos ->
      M.unions [finiteVerbFeats lower0, agreementVerbFeats lower0]
    PartPos ->
      case lower0 of
        "n't" -> M.singleton PolarityFK (AtomF "neg")
        _ -> M.empty
    _ -> M.empty

finiteVerbFeats :: Text -> FeatMap
finiteVerbFeats lower0 =
  M.unions
    [ case guessVerbTense lower0 of
        Just tense0 -> M.singleton TenseFK (AtomF tense0)
        Nothing -> M.empty
    , case guessVerbFiniteness lower0 of
        Just fin0 -> M.singleton FinFK (BoolF fin0)
        Nothing -> M.empty
    ]

agreementVerbFeats :: Text -> FeatMap
agreementVerbFeats lower0 =
  case lower0 of
    "am" -> mkAtomFeats [(PersonFK, "p1"), (NumberFK, "sg")]
    "is" -> mkAtomFeats [(PersonFK, "p3"), (NumberFK, "sg")]
    "was" -> mkAtomFeats [(NumberFK, "sg")]
    "are" -> mkAtomFeats [(NumberFK, "pl")]
    "were" -> mkAtomFeats [(NumberFK, "pl")]
    "does" -> mkAtomFeats [(PersonFK, "p3"), (NumberFK, "sg")]
    "has" -> mkAtomFeats [(PersonFK, "p3"), (NumberFK, "sg")]
    _
      | T.length lower0 > 2 && T.isSuffixOf "s" lower0 && not (T.isSuffixOf "ss" lower0) ->
          mkAtomFeats [(PersonFK, "p3"), (NumberFK, "sg")]
      | otherwise -> M.empty

guessVerbTense :: Text -> Maybe Text
guessVerbTense lower0
  | lower0 `S.member` pastTenseWords = Just "past"
  | T.length lower0 > 2 && T.isSuffixOf "ed" lower0 = Just "past"
  | lower0 `S.member` presentTenseWords = Just "pres"
  | T.length lower0 > 2 && T.isSuffixOf "s" lower0 && not (T.isSuffixOf "ss" lower0) = Just "pres"
  | otherwise = Nothing

guessVerbFiniteness :: Text -> Maybe Bool
guessVerbFiniteness lower0
  | lower0 `S.member` nonFiniteVerbWords = Just False
  | T.length lower0 > 3 && T.isSuffixOf "ing" lower0 = Just False
  | otherwise =
      case guessVerbTense lower0 of
        Just _ -> Just True
        Nothing -> Nothing

polarityFeats :: Text -> FeatMap
polarityFeats lower0 =
  case lower0 of
    "n't" -> M.singleton PolarityFK (AtomF "neg")
    "no" -> M.singleton PolarityFK (AtomF "neg")
    "not" -> M.singleton PolarityFK (AtomF "neg")
    _ -> M.empty

looksPluralNoun :: Text -> Bool
looksPluralNoun lower0 =
  T.length lower0 > 2
    && T.isSuffixOf "s" lower0
    && not (T.isSuffixOf "ss" lower0)

mkAtomFeats :: [(FeatKey, Text)] -> FeatMap
mkAtomFeats pairs0 = M.fromList [(key0, AtomF val0) | (key0, val0) <- pairs0]

sliceText :: [Char] -> Int -> Int -> Text
sliceText chars0 start0 end0 =
  T.pack (take (end0 - start0) (drop start0 chars0))

textCharLength :: Text -> Int32
textCharLength = fromIntegral . length . T.unpack

splitTextAtChars :: Int -> Text -> (Text, Text)
splitTextAtChars ix0 text0 =
  let
    chars0 = T.unpack text0
  in
  (T.pack (take ix0 chars0), T.pack (drop ix0 chars0))

skipLeadingWhitespace :: [Char] -> Int -> Int
skipLeadingWhitespace chars0 aVal = consumeWhileFrom chars0 aVal isSpace

trimTrailingWhitespace :: [Char] -> Int -> Int -> Int
trimTrailingWhitespace chars0 start0 end0
  | end0 <= start0 = start0
  | otherwise =
      case safeCharAt chars0 (end0 - 1) of
        Just ch0 | isSpace ch0 -> trimTrailingWhitespace chars0 start0 (end0 - 1)
        _ -> end0

consumeWhileFrom :: [Char] -> Int -> (Char -> Bool) -> Int
consumeWhileFrom chars0 start0 pred0 = go start0
  where
  n0 = length chars0

  go ix0 =
    case safeCharAt chars0 ix0 of
      Just ch0 | pred0 ch0 -> go (ix0 + 1)
      _ -> min ix0 n0

nextNonSpaceChar :: [Char] -> Int -> Maybe Char
nextNonSpaceChar chars0 start0 =
  case safeCharAt chars0 (skipLeadingWhitespace chars0 start0) of
    Just ch0 -> Just ch0
    Nothing -> Nothing

safeCharAt :: [Char] -> Int -> Maybe Char
safeCharAt chars0 ix0
  | ix0 < 0 = Nothing
  | otherwise =
      case drop ix0 chars0 of
        ch0 : _ -> Just ch0
        [] -> Nothing

normalizeForMatching :: Text -> Text
normalizeForMatching = T.map normalizeChar

normalizeChar :: Char -> Char
normalizeChar ch0 =
  case ch0 of
    '’' -> '\''
    '‘' -> '\''
    '‛' -> '\''
    '“' -> '"'
    '”' -> '"'
    '„' -> '"'
    '‟' -> '"'
    '‐' -> '-'
    '‑' -> '-'
    '‒' -> '-'
    '–' -> '-'
    '—' -> '-'
    '―' -> '-'
    _ -> ch0

stripTrailingDots :: Text -> Text
stripTrailingDots = T.dropWhileEnd (== '.')

isApostropheChar :: Char -> Bool
isApostropheChar ch0 = ch0 == '\'' || ch0 == '’'

isDashChar :: Char -> Bool
isDashChar ch0 = ch0 `elem` ("-‐‑‒–—―" :: String)

toLowerAscii :: Char -> Char
toLowerAscii ch0
  | 'A' <= ch0 && ch0 <= 'Z' = toEnum (fromEnum ch0 + 32)
  | otherwise = ch0

defaultNonBreakingAbbreviations :: Set Text
defaultNonBreakingAbbreviations =
  S.fromList
    [ "mr"
    , "mrs"
    , "ms"
    , "dr"
    , "prof"
    , "sr"
    , "jr"
    , "st"
    , "rev"
    , "fr"
    , "hon"
    , "pres"
    , "gov"
    , "sen"
    , "rep"
    , "gen"
    , "col"
    , "lt"
    , "sgt"
    , "capt"
    , "cmdr"
    , "adm"
    ]

detWords :: Set Text
detWords =
  S.fromList
    [ "a"
    , "an"
    , "the"
    , "this"
    , "that"
    , "these"
    , "those"
    , "every"
    , "each"
    , "all"
    , "some"
    , "any"
    , "no"
    , "another"
    , "either"
    , "neither"
    , "much"
    , "many"
    , "few"
    , "several"
    ]

pronWords :: Set Text
pronWords =
  S.fromList
    [ "i"
    , "me"
    , "you"
    , "he"
    , "him"
    , "she"
    , "her"
    , "it"
    , "we"
    , "us"
    , "they"
    , "them"
    , "who"
    , "whom"
    , "what"
    , "which"
    , "whose"
    , "someone"
    , "somebody"
    , "something"
    , "anyone"
    , "anybody"
    , "anything"
    , "everyone"
    , "everybody"
    , "everything"
    , "nobody"
    , "nothing"
    ]

conjWords :: Set Text
conjWords = S.fromList ["and", "or", "but", "nor", "yet", "so"]

prepWords :: Set Text
prepWords =
  S.fromList
    [ "in"
    , "on"
    , "at"
    , "by"
    , "with"
    , "from"
    , "to"
    , "for"
    , "of"
    , "into"
    , "onto"
    , "over"
    , "under"
    , "after"
    , "before"
    , "through"
    , "during"
    , "without"
    , "within"
    , "across"
    , "among"
    , "between"
    , "about"
    , "around"
    , "against"
    , "per"
    , "via"
    ]

compWords :: Set Text
compWords = S.fromList ["that", "whether", "if"]

modalWords :: Set Text
modalWords =
  S.fromList
    [ "can"
    , "could"
    , "may"
    , "might"
    , "must"
    , "shall"
    , "should"
    , "will"
    , "would"
    , "ought"
    , "ca"
    , "wo"
    , "sha"
    , "'ll"
    , "'d"
    ]

auxWords :: Set Text
auxWords =
  S.fromList
    [ "am"
    , "is"
    , "are"
    , "was"
    , "were"
    , "be"
    , "been"
    , "being"
    , "do"
    , "does"
    , "did"
    , "done"
    , "have"
    , "has"
    , "had"
    , "'m"
    , "'re"
    , "'ve"
    ]

contractionPartWords :: Set Text
contractionPartWords = S.fromList ["n't", "'s", "'m", "'re", "'ve", "'ll", "'d"]

whWords :: Set Text
whWords = S.fromList ["who", "whom", "what", "which", "whose", "when", "where", "why", "how"]

closedClassWords :: Set Text
closedClassWords =
  S.unions
    [ detWords
    , pronWords
    , conjWords
    , prepWords
    , compWords
    , modalWords
    , auxWords
    , contractionPartWords
    , whWords
    ]

commonVerbWords :: Set Text
commonVerbWords =
  S.fromList
    [ "be"
    , "am"
    , "is"
    , "are"
    , "was"
    , "were"
    , "been"
    , "being"
    , "have"
    , "has"
    , "had"
    , "do"
    , "does"
    , "did"
    , "done"
    , "say"
    , "says"
    , "said"
    , "get"
    , "gets"
    , "got"
    , "make"
    , "makes"
    , "made"
    , "go"
    , "goes"
    , "went"
    , "gone"
    , "know"
    , "knows"
    , "knew"
    , "take"
    , "takes"
    , "took"
    , "taken"
    , "see"
    , "sees"
    , "saw"
    , "seen"
    , "come"
    , "comes"
    , "came"
    , "want"
    , "wants"
    , "wanted"
    , "look"
    , "looks"
    , "looked"
    , "use"
    , "uses"
    , "used"
    , "find"
    , "finds"
    , "found"
    , "give"
    , "gives"
    , "gave"
    , "given"
    , "tell"
    , "tells"
    , "told"
    , "call"
    , "calls"
    , "called"
    , "ask"
    , "asks"
    , "asked"
    , "need"
    , "needs"
    , "needed"
    , "leave"
    , "leaves"
    , "left"
    , "read"
    , "reads"
    , "pass"
    , "passes"
    , "passed"
    , "laugh"
    , "laughs"
    , "laughed"
    , "buy"
    , "buys"
    , "bought"
    , "sing"
    , "sings"
    , "sang"
    , "dance"
    , "dances"
    , "danced"
    , "bark"
    , "barks"
    , "barked"
    ]

pastTenseWords :: Set Text
pastTenseWords =
  S.fromList
    [ "was"
    , "were"
    , "did"
    , "had"
    , "said"
    , "made"
    , "went"
    , "knew"
    , "took"
    , "saw"
    , "came"
    , "found"
    , "gave"
    , "told"
    , "called"
    , "asked"
    , "needed"
    , "left"
    , "passed"
    , "laughed"
    , "bought"
    , "sang"
    , "danced"
    , "barked"
    , "read"
    ]

presentTenseWords :: Set Text
presentTenseWords =
  S.fromList
    [ "am"
    , "is"
    , "are"
    , "do"
    , "does"
    , "have"
    , "has"
    ]

nonFiniteVerbWords :: Set Text
nonFiniteVerbWords =
  S.fromList
    [ "be"
    , "been"
    , "being"
    , "have"
    , "having"
    , "do"
    , "done"
    , "doing"
    ]

irregularLemmaMap :: M.Map Text Text
irregularLemmaMap =
  M.fromList
    [ ("am", "be")
    , ("is", "be")
    , ("are", "be")
    , ("was", "be")
    , ("were", "be")
    , ("been", "be")
    , ("being", "be")
    , ("has", "have")
    , ("had", "have")
    , ("does", "do")
    , ("did", "do")
    , ("done", "do")
    , ("saw", "see")
    , ("seen", "see")
    , ("went", "go")
    , ("gone", "go")
    , ("came", "come")
    , ("bought", "buy")
    , ("left", "leave")
    , ("read", "read")
    , ("sang", "sing")
    , ("sung", "sing")
    , ("gave", "give")
    , ("given", "give")
    , ("took", "take")
    , ("taken", "take")
    , ("found", "find")
    , ("told", "tell")
    , ("called", "call")
    , ("asked", "ask")
    , ("laughed", "laugh")
    , ("passed", "pass")
    , ("barked", "bark")
    , ("danced", "dance")
    , ("made", "make")
    , ("said", "say")
    ]
