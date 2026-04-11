{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Syntax.Lexicon
  ( LexTrigger(..)
  , LexSource(..)
  , LexEntry(..)
  , LexMatch(..)
  , LexiconCfg(..)
  , defaultLexiconCfg
  , Lexicon(..)
  , emptyLexicon
  , mkLexicon
  , insertLexEntry
  , insertLexEntries
  , coreLexiconEntries
  , defaultLexicon
  , lookupLexEntries
  , lexicalizeToken
  , lexicalizeSent
  , lexicalizeSentMatches
  , lookupMultiwordMatches
  , fallbackLexEntries
  , rankLexEntries
  , rankLexMatches
  ) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum, isDigit, isLetter, isPunctuation, isSymbol, isUpper)
import Data.Int (Int32)
import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (Down(..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Syntax.Types


data LexTrigger =
    SurfaceLT Text
  | LemmaLT Text
  | SurfaceSeqLT [Text]
  | LemmaSeqLT [Text]
  deriving stock (Eq, Ord, Show, Generic)

data LexSource =
    CoreLexiconLS
  | DomainLexiconLS Text
  | SurfaceLookupLS
  | LemmaLookupLS
  | MultiwordSurfaceLookupLS
  | MultiwordLemmaLookupLS
  | PosFallbackLS
  | ShapeFallbackLS
  | UnknownFallbackLS
  deriving stock (Eq, Ord, Show, Generic)

data LexEntry = LexEntry {
    triggerLX :: LexTrigger
  , catLX :: Cat
  , featsLX :: FeatMap
  , semLX :: Maybe SemExpr
  , weightLX :: Maybe Double
  , sourcesLX :: [LexSource]
  }
  deriving stock (Eq, Ord, Show, Generic)

data LexMatch = LexMatch {
    catLM :: Cat
  , featsLM :: FeatMap
  , semLM :: Maybe SemExpr
  , weightLM :: Maybe Double
  , sourcesLM :: [LexSource]
  , tokIdsLM :: [TokId]
  , spanLM :: Span
  , entryLM :: LexEntry
  }
  deriving stock (Eq, Ord, Show, Generic)

data LexiconCfg = LexiconCfg {
    useSurfaceLookupLCFG :: !Bool
  , useLemmaLookupLCFG :: !Bool
  , caseFoldLookupLCFG :: !Bool
  , mergeTokenFeatsLCFG :: !Bool
  , injectLemmaFeatLCFG :: !Bool
  , allowPosFallbackLCFG :: !Bool
  , allowShapeFallbackLCFG :: !Bool
  , allowUnknownFallbackLCFG :: !Bool
  , emitMultiwordMatchesLCFG :: !Bool
  , dedupeEntriesLCFG :: !Bool
  , dedupeMatchesLCFG :: !Bool
  }
  deriving stock (Eq, Show, Generic)

defaultLexiconCfg :: LexiconCfg
defaultLexiconCfg = LexiconCfg {
    useSurfaceLookupLCFG = True
  , useLemmaLookupLCFG = True
  , caseFoldLookupLCFG = True
  , mergeTokenFeatsLCFG = True
  , injectLemmaFeatLCFG = True
  , allowPosFallbackLCFG = True
  , allowShapeFallbackLCFG = True
  , allowUnknownFallbackLCFG = True
  , emitMultiwordMatchesLCFG = True
  , dedupeEntriesLCFG = True
  , dedupeMatchesLCFG = True
  }

data Lexicon = Lexicon {
    cfgLC :: LexiconCfg
  , surfaceIndexLC :: Map Text [LexEntry]
  , lemmaIndexLC :: Map Text [LexEntry]
  , surfaceSeqIndexLC :: Map [Text] [LexEntry]
  , lemmaSeqIndexLC :: Map [Text] [LexEntry]
  , multiwordLensLC :: [Int]
  }
  deriving stock (Eq, Show, Generic)

emptyLexicon :: LexiconCfg -> Lexicon
emptyLexicon cfg0 = Lexicon {
    cfgLC = cfg0
  , surfaceIndexLC = M.empty
  , lemmaIndexLC = M.empty
  , surfaceSeqIndexLC = M.empty
  , lemmaSeqIndexLC = M.empty
  , multiwordLensLC = []
  }

mkLexicon :: LexiconCfg -> [LexEntry] -> Lexicon
mkLexicon cfg0 entries0 = insertLexEntries entries0 (emptyLexicon cfg0)

insertLexEntries :: [LexEntry] -> Lexicon -> Lexicon
insertLexEntries entries0 lexicon0 = foldl' (flip insertLexEntry) lexicon0 entries0

insertLexEntry :: LexEntry -> Lexicon -> Lexicon
insertLexEntry entry0 lexicon0 =
  let
    cfg0 = lexicon0.cfgLC
    entry1 = ensureEntrySources entry0
  in
  case entry1.triggerLX of
    SurfaceLT form0 ->
      lexicon0 {
          surfaceIndexLC = M.insertWith (<>) (normalizeLookupText cfg0 form0) [entry1] lexicon0.surfaceIndexLC
        }
    LemmaLT lemma0 ->
      lexicon0 {
          lemmaIndexLC = M.insertWith (<>) (normalizeLookupText cfg0 lemma0) [entry1] lexicon0.lemmaIndexLC
        }
    SurfaceSeqLT forms0 ->
      lexicon0 {
          surfaceSeqIndexLC = M.insertWith (<>) (map (normalizeLookupText cfg0) forms0) [entry1] lexicon0.surfaceSeqIndexLC
        , multiwordLensLC = insertMultiwordLen (length forms0) lexicon0.multiwordLensLC
        }
    LemmaSeqLT lemmas0 ->
      lexicon0 {
          lemmaSeqIndexLC = M.insertWith (<>) (map (normalizeLookupText cfg0) lemmas0) [entry1] lexicon0.lemmaSeqIndexLC
        , multiwordLensLC = insertMultiwordLen (length lemmas0) lexicon0.multiwordLensLC
        }

lookupLexEntries :: Lexicon -> Token -> [LexEntry]
lookupLexEntries lexicon0 token0 =
  let
    cfg0 = lexicon0.cfgLC
    indexed0 = indexedLexEntries lexicon0 token0
    fallback0 = if null indexed0 then fallbackLexEntries lexicon0 token0 else []
    entries0 = indexed0 <> fallback0
    entries1 = if cfg0.dedupeEntriesLCFG then dedupeLexEntries entries0 else entries0
  in
  rankLexEntries entries1

lexicalizeToken :: Lexicon -> Token -> [LexMatch]
lexicalizeToken lexicon0 token0 =
  let
    matches0 = map (mkLexMatch [token0]) (lookupLexEntries lexicon0 token0)
    matches1 = if lexicon0.cfgLC.dedupeMatchesLCFG then dedupeLexMatches matches0 else matches0
  in
  rankLexMatches matches1

lexicalizeSent :: Lexicon -> [Token] -> [[LexEntry]]
lexicalizeSent lexicon0 tokens0 = map (lookupLexEntries lexicon0) tokens0

lexicalizeSentMatches :: Lexicon -> [Token] -> [LexMatch]
lexicalizeSentMatches lexicon0 tokens0 =
  let
    single0 = concatMap (lexicalizeToken lexicon0) tokens0
    multi0 = if lexicon0.cfgLC.emitMultiwordMatchesLCFG then lookupMultiwordMatches lexicon0 tokens0 else []
    matches0 = single0 <> multi0
    matches1 = if lexicon0.cfgLC.dedupeMatchesLCFG then dedupeLexMatches matches0 else matches0
  in
  rankLexMatches matches1

lookupMultiwordMatches :: Lexicon -> [Token] -> [LexMatch]
lookupMultiwordMatches lexicon0 tokens0 =
  let
    cfg0 = lexicon0.cfgLC
    lens0 = filter (> 1) lexicon0.multiwordLensLC
    matches0 = concatMap (matchesAtStart cfg0) [0 .. length tokens0 - 1]
    matches1 = if cfg0.dedupeMatchesLCFG then dedupeLexMatches matches0 else matches0
  in
  rankLexMatches matches1
  where
  matchesAtStart :: LexiconCfg -> Int -> [LexMatch]
  matchesAtStart cfg0 startIx0 = concatMap (matchesAtLen cfg0 startIx0) lens0
    where
    lens0 = filter (> 1) lexicon0.multiwordLensLC

  matchesAtLen :: LexiconCfg -> Int -> Int -> [LexMatch]
  matchesAtLen cfg0 startIx0 len0
    | startIx0 + len0 > length tokens0 = []
    | otherwise =
        let
          spanTokens0 = take len0 (drop startIx0 tokens0)
          surfaceKey0 = map (normalizeLookupText cfg0 . (.formTK)) spanTokens0
          lemmaKey0 = map (normalizeLookupText cfg0 . bestLemmaToken) spanTokens0
          surfaceHits0 =
            if cfg0.useSurfaceLookupLCFG then
              map (noteLexSource MultiwordSurfaceLookupLS) $
                M.findWithDefault [] surfaceKey0 lexicon0.surfaceSeqIndexLC
            else
              []
          lemmaHits0 =
            if cfg0.useLemmaLookupLCFG then
              map (noteLexSource MultiwordLemmaLookupLS) $
                M.findWithDefault [] lemmaKey0 lexicon0.lemmaSeqIndexLC
            else
              []
          entries0 = map (materializeMultiwordEntry cfg0 spanTokens0) (surfaceHits0 <> lemmaHits0)
          entries1 = if cfg0.dedupeEntriesLCFG then dedupeLexEntries entries0 else entries0
        in
        map (mkLexMatch spanTokens0) (rankLexEntries entries1)

fallbackLexEntries :: Lexicon -> Token -> [LexEntry]
fallbackLexEntries lexicon0 token0 =
  let
    cfg0 = lexicon0.cfgLC
    pos0 = if cfg0.allowPosFallbackLCFG then posFallbackEntries token0 else []
    shape0 = if null pos0 && cfg0.allowShapeFallbackLCFG then shapeFallbackEntries token0 else []
    unknown0 = if null pos0 && null shape0 && cfg0.allowUnknownFallbackLCFG then unknownFallbackEntries token0 else []
    entries0 = map (materializeSingleTokenEntry cfg0 token0) (pos0 <> shape0 <> unknown0)
    entries1 = if cfg0.dedupeEntriesLCFG then dedupeLexEntries entries0 else entries0
  in
  rankLexEntries entries1

rankLexEntries :: [LexEntry] -> [LexEntry]
rankLexEntries entries0 = sortOn lexEntrySortKey entries0

rankLexMatches :: [LexMatch] -> [LexMatch]
rankLexMatches matches0 = sortOn lexMatchSortKey matches0


defaultLexicon :: Lexicon
defaultLexicon = mkLexicon defaultLexiconCfg coreLexiconEntries

coreLexiconEntries :: [LexEntry]
coreLexiconEntries =
  determinerEntries
    <> properNameEntries
    <> pronounEntries
    <> commonNounEntries
    <> adjectiveEntries
    <> verbEntries
    <> prepositionEntries
    <> complementizerEntries
    <> whEntries
    <> conjunctionEntries
    <> multiwordEntries


determinerEntries :: [LexEntry]
determinerEntries =
  [ surfaceEntry "the" Det (featMap [(DefiniteFK, BoolF True)]) semThe (Just 1.0)
  , surfaceEntry "a" Det (featMap [(DefiniteFK, BoolF False), (QuantFK, AtomF "exists")]) semA (Just 1.0)
  , surfaceEntry "an" Det (featMap [(DefiniteFK, BoolF False), (QuantFK, AtomF "exists")]) semA (Just 1.0)
  , surfaceEntry "every" Det (featMap [(QuantFK, AtomF "forall")]) semEvery (Just 1.0)
  , surfaceEntry "this" Det M.empty Nothing (Just 0.9)
  , surfaceEntry "that" Det M.empty Nothing (Just 0.8)
  ]

properNameEntries :: [LexEntry]
properNameEntries =
  [ surfaceEntry "John" ProperN sg3Feats (constNameSemMaybe "john") (Just 1.0)
  , surfaceEntry "Mary" ProperN sg3Feats (constNameSemMaybe "mary") (Just 1.0)
  ]

pronounEntries :: [LexEntry]
pronounEntries =
  [ surfaceEntry "I" NP (pronounFeats "p1" "sg" "nom") (Just (ConstSE "speaker")) (Just 1.0)
  , surfaceEntry "me" NP (pronounFeats "p1" "sg" "obj") (Just (ConstSE "speaker")) (Just 1.0)
  , surfaceEntry "we" NP (pronounFeats "p1" "pl" "nom") (Just (ConstSE "speaker_group")) (Just 1.0)
  , surfaceEntry "us" NP (pronounFeats "p1" "pl" "obj") (Just (ConstSE "speaker_group")) (Just 1.0)
  , surfaceEntry "you" NP (featMap [(PersonFK, AtomF "p2")]) (Just (ConstSE "addressee")) (Just 1.0)
  , surfaceEntry "he" NP (pronounFeats "p3" "sg" "nom") (Just (ConstSE "he")) (Just 1.0)
  , surfaceEntry "him" NP (pronounFeats "p3" "sg" "obj") (Just (ConstSE "he")) (Just 1.0)
  , surfaceEntry "she" NP (pronounFeats "p3" "sg" "nom") (Just (ConstSE "she")) (Just 1.0)
  , surfaceEntry "her" NP (pronounFeats "p3" "sg" "obj") (Just (ConstSE "she")) (Just 1.0)
  , surfaceEntry "it" NP (pronounFeats "p3" "sg" "nom") (Just (ConstSE "it")) (Just 1.0)
  , surfaceEntry "they" NP (pronounFeats "p3" "pl" "nom") (Just (ConstSE "they")) (Just 1.0)
  , surfaceEntry "them" NP (pronounFeats "p3" "pl" "obj") (Just (ConstSE "they")) (Just 1.0)
  ]

commonNounEntries :: [LexEntry]
commonNounEntries =
  [ lemmaEntry "student" N M.empty (unaryPredSemMaybe "student") (Just 0.9)
  , lemmaEntry "boy" N M.empty (unaryPredSemMaybe "boy") (Just 0.9)
  , lemmaEntry "dog" N M.empty (unaryPredSemMaybe "dog") (Just 0.9)
  , lemmaEntry "book" N M.empty (unaryPredSemMaybe "book") (Just 0.9)
  , lemmaEntry "man" N M.empty (unaryPredSemMaybe "man") (Just 0.9)
  , lemmaEntry "telescope" N M.empty (unaryPredSemMaybe "telescope") (Just 0.9)
  , lemmaEntry "room" N M.empty (unaryPredSemMaybe "room") (Just 0.9)
  ]

adjectiveEntries :: [LexEntry]
adjectiveEntries =
  [ lemmaEntry "tall" AdjP M.empty (unaryPredSemMaybe "tall") (Just 0.9)
  , lemmaEntry "young" AdjP M.empty (unaryPredSemMaybe "young") (Just 0.85)
  , lemmaEntry "old" AdjP M.empty (unaryPredSemMaybe "old") (Just 0.85)
  ]

verbEntries :: [LexEntry]
verbEntries =
  [ surfaceEntry "saw" V (mergeFeatMapsList [pastFiniteFeats, transitiveVerbFeats]) (binaryPredSemMaybe "see") (Just 1.0)
  , surfaceEntry "read" V (mergeFeatMapsList [finiteFeats, transitiveVerbFeats]) (binaryPredSemMaybe "read") (Just 0.95)
  , surfaceEntry "buy" V transitiveVerbFeats (binaryPredSemMaybe "buy") (Just 0.95)
  , surfaceEntry "bought" V (mergeFeatMapsList [pastFiniteFeats, transitiveVerbFeats]) (binaryPredSemMaybe "buy") (Just 1.0)
  , surfaceEntry "laughed" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "laugh") (Just 1.0)
  , surfaceEntry "left" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "leave") (Just 1.0)
  , surfaceEntry "passed" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "pass") (Just 1.0)
  , surfaceEntry "barked" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "bark") (Just 1.0)
  , surfaceEntry "called" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "call") (Just 0.95)
  , surfaceEntry "called" V (mergeFeatMapsList [pastFiniteFeats, transitiveVerbFeats]) (binaryPredSemMaybe "call") (Just 0.95)
  , surfaceEntry "sang" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "sing") (Just 1.0)
  , surfaceEntry "danced" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "dance") (Just 1.0)
  , surfaceEntry "walked" V (mergeFeatMapsList [pastFiniteFeats, intransitiveVerbFeats]) (unaryVerbSemMaybe "walk") (Just 1.0)
  , lemmaEntry "see" V transitiveVerbFeats (binaryPredSemMaybe "see") (Just 0.55)
  , lemmaEntry "read" V transitiveVerbFeats (binaryPredSemMaybe "read") (Just 0.55)
  , lemmaEntry "buy" V transitiveVerbFeats (binaryPredSemMaybe "buy") (Just 0.55)
  , lemmaEntry "laugh" V intransitiveVerbFeats (unaryVerbSemMaybe "laugh") (Just 0.55)
  , lemmaEntry "leave" V intransitiveVerbFeats (unaryVerbSemMaybe "leave") (Just 0.55)
  , lemmaEntry "pass" V intransitiveVerbFeats (unaryVerbSemMaybe "pass") (Just 0.55)
  , lemmaEntry "bark" V intransitiveVerbFeats (unaryVerbSemMaybe "bark") (Just 0.55)
  , lemmaEntry "sing" V intransitiveVerbFeats (unaryVerbSemMaybe "sing") (Just 0.55)
  , lemmaEntry "dance" V intransitiveVerbFeats (unaryVerbSemMaybe "dance") (Just 0.55)
  , lemmaEntry "walk" V intransitiveVerbFeats (unaryVerbSemMaybe "walk") (Just 0.55)
  , lemmaEntry "call" V intransitiveVerbFeats (unaryVerbSemMaybe "call") (Just 0.5)
  , lemmaEntry "call" V transitiveVerbFeats (binaryPredSemMaybe "call") (Just 0.5)
  ]

prepositionEntries :: [LexEntry]
prepositionEntries =
  [ surfaceEntry "with" P M.empty (constNameSemMaybe "with") (Just 1.0)
  , surfaceEntry "into" P M.empty (constNameSemMaybe "into") (Just 0.95)
  , surfaceEntry "in" P M.empty (constNameSemMaybe "in") (Just 0.95)
  , surfaceEntry "of" P M.empty (constNameSemMaybe "of") (Just 0.95)
  , surfaceEntry "to" P M.empty (constNameSemMaybe "to") (Just 0.95)
  ]

complementizerEntries :: [LexEntry]
complementizerEntries =
  [ surfaceEntry "did" C (mergeFeatMapsList [pastFiniteFeats]) Nothing (Just 1.0)
  , surfaceEntry "do" C finiteFeats Nothing (Just 0.9)
  , surfaceEntry "does" C (mergeFeatMapsList [finiteFeats, sg3Feats]) Nothing (Just 0.9)
  , surfaceEntry "that" C M.empty Nothing (Just 0.95)
  , surfaceEntry "can" C (featMap [(MoodFK, AtomF "modal"), (FinFK, BoolF True)]) Nothing (Just 0.9)
  ]

whEntries :: [LexEntry]
whEntries =
  [ surfaceEntry "who" RelPro (mergeFeatMapsList [whFeats, gapNpFeats]) Nothing (Just 1.0)
  , surfaceEntry "who" WhNP whFeats (Just (VarSE "who")) (Just 0.95)
  , surfaceEntry "what" WhNP whFeats (Just (VarSE "what")) (Just 1.0)
  , surfaceEntry "which" WhNP whFeats (Just (VarSE "which")) (Just 0.95)
  , surfaceEntry "that" RelPro gapNpFeats Nothing (Just 0.7)
  ]

conjunctionEntries :: [LexEntry]
conjunctionEntries =
  [ surfaceEntry "and" Conj M.empty Nothing (Just 1.0)
  , surfaceEntry "or" Conj M.empty Nothing (Just 0.95)
  ]

multiwordEntries :: [LexEntry]
multiwordEntries =
  [ surfaceSeqEntry ["in", "spite", "of"] P M.empty (constNameSemMaybe "in_spite_of") (Just 1.0)
  , lemmaSeqEntry ["according", "to"] P M.empty (constNameSemMaybe "according_to") (Just 0.95)
  ]


indexedLexEntries :: Lexicon -> Token -> [LexEntry]
indexedLexEntries lexicon0 token0 =
  let
    cfg0 = lexicon0.cfgLC
    surfaceKey0 = normalizeLookupText cfg0 token0.formTK
    lemmaKey0 = normalizeLookupText cfg0 (bestLemmaToken token0)
    surfaceHits0 =
      if cfg0.useSurfaceLookupLCFG then
        map (noteLexSource SurfaceLookupLS) $
          M.findWithDefault [] surfaceKey0 lexicon0.surfaceIndexLC
      else
        []
    lemmaHits0 =
      if cfg0.useLemmaLookupLCFG then
        map (noteLexSource LemmaLookupLS) $
          M.findWithDefault [] lemmaKey0 lexicon0.lemmaIndexLC
      else
        []
    entries0 = map (materializeSingleTokenEntry cfg0 token0) (surfaceHits0 <> lemmaHits0)
    entries1 = if cfg0.dedupeEntriesLCFG then dedupeLexEntries entries0 else entries0
  in
  rankLexEntries entries1

materializeSingleTokenEntry :: LexiconCfg -> Token -> LexEntry -> LexEntry
materializeSingleTokenEntry cfg0 token0 entry0 =
  let
    tokenFeats0 = if cfg0.mergeTokenFeatsLCFG then token0.featsTK else M.empty
    lemmaFeat0 =
      if cfg0.injectLemmaFeatLCFG then
        M.singleton LemmaFK (AtomF (bestLemmaToken token0))
      else
        M.empty
    feats0 = entry0.featsLX `M.union` lemmaFeat0 `M.union` tokenFeats0
  in
  entry0 { featsLX = feats0 }

materializeMultiwordEntry :: LexiconCfg -> [Token] -> LexEntry -> LexEntry
materializeMultiwordEntry cfg0 tokens0 entry0 =
  let
    lemmaTxt0 = T.intercalate " " (map bestLemmaToken tokens0)
    lemmaFeat0 =
      if cfg0.injectLemmaFeatLCFG then
        M.singleton LemmaFK (AtomF lemmaTxt0)
      else
        M.empty
  in
  entry0 { featsLX = entry0.featsLX `M.union` lemmaFeat0 }

mkLexMatch :: [Token] -> LexEntry -> LexMatch
mkLexMatch tokens0 entry0 = LexMatch {
    catLM = entry0.catLX
  , featsLM = entry0.featsLX
  , semLM = entry0.semLX
  , weightLM = entry0.weightLX
  , sourcesLM = entry0.sourcesLX
  , tokIdsLM = map (.uidTK) tokens0
  , spanLM = spanFromTokens tokens0
  , entryLM = entry0
  }

posFallbackEntries :: Token -> [LexEntry]
posFallbackEntries token0 =
  case token0.posTK of
    ProperPos -> [mkFallbackEntry PosFallbackLS token0 ProperN 0.45]
    NounPos -> [mkFallbackEntry PosFallbackLS token0 N 0.4]
    VerbPos -> [mkFallbackEntry PosFallbackLS token0 V 0.35]
    AdjPos -> [mkFallbackEntry PosFallbackLS token0 AdjP 0.35]
    AdvPos -> [mkFallbackEntry PosFallbackLS token0 AdvP 0.35]
    DetPos -> [mkFallbackEntry PosFallbackLS token0 Det 0.45]
    PrepPos -> [mkFallbackEntry PosFallbackLS token0 P 0.45]
    PronPos -> [mkFallbackEntry PosFallbackLS token0 NP 0.45]
    ConjPos -> [mkFallbackEntry PosFallbackLS token0 Conj 0.45]
    AuxPos -> [mkFallbackEntry PosFallbackLS token0 C 0.35, mkFallbackEntry PosFallbackLS token0 V 0.2]
    CompPos -> [mkFallbackEntry PosFallbackLS token0 C 0.4]
    PartPos -> [mkFallbackEntry PosFallbackLS token0 P 0.3]
    NumPos -> [mkFallbackEntry PosFallbackLS token0 NP 0.35, mkFallbackEntry PosFallbackLS token0 N 0.2]
    ModalPos -> [mkFallbackEntry PosFallbackLS token0 C 0.35]
    PunctPos -> [mkFallbackEntry PosFallbackLS token0 PunctCat 1.0]
    InterjPos -> []
    SymPos -> [mkFallbackEntry PosFallbackLS token0 N 0.15]
    UnknownPos -> []

shapeFallbackEntries :: Token -> [LexEntry]
shapeFallbackEntries token0
  | textIsPunctOnly token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 PunctCat 0.3]
  | textIsNumeric token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 NP 0.25]
  | textStartsUpper token0.formTK && textIsAlphaWord token0.formTK =
      [mkFallbackEntry ShapeFallbackLS token0 ProperN 0.25]
  | textLooksAdverb token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 AdvP 0.18]
  | textLooksAdjective token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 AdjP 0.18]
  | textLooksVerb token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 V 0.16]
  | textIsAlphaWord token0.formTK = [mkFallbackEntry ShapeFallbackLS token0 N 0.12]
  | otherwise = []

unknownFallbackEntries :: Token -> [LexEntry]
unknownFallbackEntries token0
  | textIsPunctOnly token0.formTK = [mkFallbackEntry UnknownFallbackLS token0 PunctCat 0.05]
  | textIsAlphaWord token0.formTK = [mkFallbackEntry UnknownFallbackLS token0 N 0.05]
  | otherwise = []

mkFallbackEntry :: LexSource -> Token -> Cat -> Double -> LexEntry
mkFallbackEntry source0 token0 cat0 weight0 =
  let
    feats0 = fallbackFeatsForCat token0 cat0
    sem0 = fallbackSemForCat token0 cat0
  in
  LexEntry {
      triggerLX = SurfaceLT token0.formTK
    , catLX = cat0
    , featsLX = feats0
    , semLX = sem0
    , weightLX = Just weight0
    , sourcesLX = [source0]
    }

fallbackFeatsForCat :: Token -> Cat -> FeatMap
fallbackFeatsForCat token0 cat0 =
  let
    feats0 = M.singleton LemmaFK (AtomF (bestLemmaToken token0))
  in
  case cat0 of
    ProperN ->
      insertMissingFeat PersonFK (AtomF "p3") $
        insertMissingFeat NumberFK (AtomF "sg") feats0
    NP ->
      pronounGuessFeats token0.formTK feats0
    N ->
      guessNounFeats token0.formTK feats0
    V ->
      guessVerbFeats token0.formTK feats0
    C ->
      guessCompFeats token0.formTK feats0
    _ ->
      feats0

fallbackSemForCat :: Token -> Cat -> Maybe SemExpr
fallbackSemForCat token0 cat0 =
  let
    lemma0 = bestLemmaToken token0
  in
  case cat0 of
    ProperN -> constNameSemMaybe lemma0
    NP -> pronounSem token0.formTK <|> numericSem token0.formTK
    N -> unaryPredSemMaybe lemma0
    AdjP -> unaryPredSemMaybe lemma0
    AdvP -> unaryPredSemMaybe lemma0
    P -> constNameSemMaybe lemma0
    Conj -> constNameSemMaybe lemma0
    PunctCat -> Nothing
    _ -> Nothing

guessNounFeats :: Text -> FeatMap -> FeatMap
guessNounFeats form0 feats0 =
  let
    number0 = if looksPlural form0 then AtomF "pl" else AtomF "sg"
  in
  insertMissingFeat NumberFK number0 feats0

guessVerbFeats :: Text -> FeatMap -> FeatMap
guessVerbFeats form0 feats0 =
  let
    feats1 = insertMissingFeat FinFK (BoolF True) feats0
  in
  if looksPastVerb form0 then
    insertMissingFeat TenseFK (AtomF "past") feats1
  else
    feats1

guessCompFeats :: Text -> FeatMap -> FeatMap
guessCompFeats form0 feats0 =
  let
    lower0 = T.toCaseFold form0
    feats1 = insertMissingFeat FinFK (BoolF True) feats0
  in
  if lower0 == "did" then
    insertMissingFeat TenseFK (AtomF "past") feats1
  else
    feats1

pronounGuessFeats :: Text -> FeatMap -> FeatMap
pronounGuessFeats form0 feats0 =
  case T.toCaseFold form0 of
    "i" -> mergeFeatMapsList [pronounFeats "p1" "sg" "nom", feats0]
    "me" -> mergeFeatMapsList [pronounFeats "p1" "sg" "obj", feats0]
    "we" -> mergeFeatMapsList [pronounFeats "p1" "pl" "nom", feats0]
    "us" -> mergeFeatMapsList [pronounFeats "p1" "pl" "obj", feats0]
    "you" -> mergeFeatMapsList [featMap [(PersonFK, AtomF "p2")], feats0]
    "he" -> mergeFeatMapsList [pronounFeats "p3" "sg" "nom", feats0]
    "him" -> mergeFeatMapsList [pronounFeats "p3" "sg" "obj", feats0]
    "she" -> mergeFeatMapsList [pronounFeats "p3" "sg" "nom", feats0]
    "her" -> mergeFeatMapsList [pronounFeats "p3" "sg" "obj", feats0]
    "it" -> mergeFeatMapsList [pronounFeats "p3" "sg" "nom", feats0]
    "they" -> mergeFeatMapsList [pronounFeats "p3" "pl" "nom", feats0]
    "them" -> mergeFeatMapsList [pronounFeats "p3" "pl" "obj", feats0]
    _ -> feats0

dedupeLexEntries :: [LexEntry] -> [LexEntry]
dedupeLexEntries entries0 =
  M.elems $
    M.fromListWith mergeLexEntry
      [ (lexEntryKey entry0, entry0) | entry0 <- entries0 ]

dedupeLexMatches :: [LexMatch] -> [LexMatch]
dedupeLexMatches matches0 =
  M.elems $
    M.fromListWith mergeLexMatch
      [ (lexMatchKey match0, match0) | match0 <- matches0 ]

mergeLexEntry :: LexEntry -> LexEntry -> LexEntry
mergeLexEntry left0 right0 =
  left0 {
      weightLX = mergeWeights left0.weightLX right0.weightLX
    , sourcesLX = mergeSources left0.sourcesLX right0.sourcesLX
    , semLX = left0.semLX <|> right0.semLX
    }

mergeLexMatch :: LexMatch -> LexMatch -> LexMatch
mergeLexMatch left0 right0 =
  left0 {
      weightLM = mergeWeights left0.weightLM right0.weightLM
    , sourcesLM = mergeSources left0.sourcesLM right0.sourcesLM
    , semLM = left0.semLM <|> right0.semLM
    , entryLM = mergeLexEntry left0.entryLM right0.entryLM
    }

lexEntryKey :: LexEntry -> (Cat, FeatMap, Maybe SemExpr)
lexEntryKey entry0 = (entry0.catLX, entry0.featsLX, entry0.semLX)

lexMatchKey :: LexMatch -> ([TokId], Cat, FeatMap, Maybe SemExpr)
lexMatchKey match0 = (match0.tokIdsLM, match0.catLM, match0.featsLM, match0.semLM)

lexEntrySortKey :: LexEntry -> (Down Double, Cat, LexTrigger)
lexEntrySortKey entry0 = (Down (weightOrZero entry0.weightLX), entry0.catLX, entry0.triggerLX)

lexMatchSortKey :: LexMatch -> (Int32, Down Int32, Down Double, Cat)
lexMatchSortKey match0 =
  ( match0.spanLM.tokStartSP
  , Down (spanWidthTok match0.spanLM)
  , Down (weightOrZero match0.weightLM)
  , match0.catLM
  )

weightOrZero :: Maybe Double -> Double
weightOrZero maybeWeight0 =
  case maybeWeight0 of
    Just weight0 -> weight0
    Nothing -> 0.0

mergeWeights :: Maybe Double -> Maybe Double -> Maybe Double
mergeWeights left0 right0 =
  case (left0, right0) of
    (Nothing, x0) -> x0
    (x0, Nothing) -> x0
    (Just lhs0, Just rhs0) -> Just (max lhs0 rhs0)

mergeSources :: [LexSource] -> [LexSource] -> [LexSource]
mergeSources left0 right0 = S.toList (S.fromList (left0 <> right0))

noteLexSource :: LexSource -> LexEntry -> LexEntry
noteLexSource source0 entry0 =
  entry0 { sourcesLX = mergeSources [source0] entry0.sourcesLX }

ensureEntrySources :: LexEntry -> LexEntry
ensureEntrySources entry0 =
  if null entry0.sourcesLX then
    entry0 { sourcesLX = [CoreLexiconLS] }
  else
    entry0

insertMultiwordLen :: Int -> [Int] -> [Int]
insertMultiwordLen len0 lens0 =
  sortOn Down (S.toList (S.fromList (len0 : lens0)))

bestLemmaToken :: Token -> Text
bestLemmaToken token0 =
  if T.null token0.lemmaTK then token0.formTK else token0.lemmaTK

normalizeLookupText :: LexiconCfg -> Text -> Text
normalizeLookupText cfg0 txt0 =
  if cfg0.caseFoldLookupLCFG then T.toCaseFold txt0 else txt0

spanFromTokens :: [Token] -> Span
spanFromTokens tokens0 =
  case spanHull (map (.spanTK) tokens0) of
    Just span0 -> span0
    Nothing ->
      case tokens0 of
        token0 : _ -> token0.spanTK
        [] -> Span { charStartSP = 0, charEndSP = 0, tokStartSP = 0, tokEndSP = 0 }

insertMissingFeat :: FeatKey -> FeatVal -> FeatMap -> FeatMap
insertMissingFeat key0 val0 feats0 =
  case M.lookup key0 feats0 of
    Just _ -> feats0
    Nothing -> M.insert key0 val0 feats0

textIsPunctOnly :: Text -> Bool
textIsPunctOnly txt0 =
  not (T.null txt0) && T.all (\char0 -> isPunctuation char0 || isSymbol char0) txt0

textIsNumeric :: Text -> Bool
textIsNumeric txt0 =
  not (T.null txt0) && T.all (\char0 -> isDigit char0 || char0 == '.' || char0 == ',') txt0

textStartsUpper :: Text -> Bool
textStartsUpper txt0 =
  case T.uncons txt0 of
    Just (char0, _) -> isUpper char0
    Nothing -> False

textIsAlphaWord :: Text -> Bool
textIsAlphaWord txt0 =
  not (T.null txt0) && T.all (\char0 -> isLetter char0 || char0 == '\'' || char0 == '-') txt0

textLooksAdverb :: Text -> Bool
textLooksAdverb txt0 =
  let
    lower0 = T.toCaseFold txt0
  in
  textIsAlphaWord lower0 && any (`T.isSuffixOf` lower0) ["ly"]

textLooksAdjective :: Text -> Bool
textLooksAdjective txt0 =
  let
    lower0 = T.toCaseFold txt0
  in
  textIsAlphaWord lower0
    && any (`T.isSuffixOf` lower0) ["ous", "ive", "able", "ible", "al", "ic", "ful", "less"]

textLooksVerb :: Text -> Bool
textLooksVerb txt0 =
  let
    lower0 = T.toCaseFold txt0
  in
  any (`T.isSuffixOf` lower0) ["ed", "ing"]
    || lower0 `elem` ["saw", "did", "left", "bought", "read", "went", "came", "sang"]

looksPlural :: Text -> Bool
looksPlural txt0 =
  let
    lower0 = T.toCaseFold txt0
  in
  T.length lower0 > 1
    && "s" `T.isSuffixOf` lower0
    && not ("ss" `T.isSuffixOf` lower0)

looksPastVerb :: Text -> Bool
looksPastVerb txt0 =
  let
    lower0 = T.toCaseFold txt0
  in
  "ed" `T.isSuffixOf` lower0
    || lower0 `elem`
        [ "saw"
        , "did"
        , "left"
        , "bought"
        , "read"
        , "went"
        , "came"
        , "laughed"
        , "passed"
        , "barked"
        , "called"
        , "walked"
        , "danced"
        , "sang"
        ]

normalizeSemAtom :: Text -> Text
normalizeSemAtom txt0 =
  let
    lowered0 = T.toCaseFold txt0
    mapped0 = T.map normalizeChar lowered0
    stripped0 = T.dropWhile (== '_') (T.dropWhileEnd (== '_') mapped0)
  in
  if T.null stripped0 then "x" else stripped0
  where
  normalizeChar :: Char -> Char
  normalizeChar char0
    | isAlphaNum char0 = char0
    | otherwise = '_'

constNameSemMaybe :: Text -> Maybe SemExpr
constNameSemMaybe txt0 = Just (ConstSE (normalizeSemAtom txt0))

numericSem :: Text -> Maybe SemExpr
numericSem txt0 =
  if textIsNumeric txt0 then
    Just (ConstSE (normalizeSemAtom txt0))
  else
    Nothing

unaryPredSemMaybe :: Text -> Maybe SemExpr
unaryPredSemMaybe txt0 =
  let
    pred0 = normalizeSemAtom txt0
  in
  Just (LamSE "x" (PredSE pred0 [VarSE "x"]))

unaryVerbSemMaybe :: Text -> Maybe SemExpr
unaryVerbSemMaybe = unaryPredSemMaybe

binaryPredSemMaybe :: Text -> Maybe SemExpr
binaryPredSemMaybe txt0 =
  let
    pred0 = normalizeSemAtom txt0
  in
  Just (LamSE "y" (LamSE "x" (PredSE pred0 [VarSE "x", VarSE "y"])))

pronounSem :: Text -> Maybe SemExpr
pronounSem txt0 =
  case T.toCaseFold txt0 of
    "i" -> Just (ConstSE "speaker")
    "me" -> Just (ConstSE "speaker")
    "we" -> Just (ConstSE "speaker_group")
    "us" -> Just (ConstSE "speaker_group")
    "you" -> Just (ConstSE "addressee")
    "he" -> Just (ConstSE "he")
    "him" -> Just (ConstSE "he")
    "she" -> Just (ConstSE "she")
    "her" -> Just (ConstSE "she")
    "it" -> Just (ConstSE "it")
    "they" -> Just (ConstSE "they")
    "them" -> Just (ConstSE "they")
    _ -> Nothing

semThe :: Maybe SemExpr
semThe =
  Just $
    LamSE "p" $
      DefiniteSE "x" $
        AppSE (VarSE "p") (VarSE "x")

semA :: Maybe SemExpr
semA =
  Just $
    LamSE "p" $
      LamSE "q" $
        ExistsSE "x" $
          AndSE
            (AppSE (VarSE "p") (VarSE "x"))
            (AppSE (VarSE "q") (VarSE "x"))

semEvery :: Maybe SemExpr
semEvery =
  Just $
    LamSE "p" $
      LamSE "q" $
        ForallSE "x" $
          ImplSE
            (AppSE (VarSE "p") (VarSE "x"))
            (AppSE (VarSE "q") (VarSE "x"))

surfaceEntry :: Text -> Cat -> FeatMap -> Maybe SemExpr -> Maybe Double -> LexEntry
surfaceEntry form0 cat0 feats0 sem0 weight0 = LexEntry {
    triggerLX = SurfaceLT form0
  , catLX = cat0
  , featsLX = feats0
  , semLX = sem0
  , weightLX = weight0
  , sourcesLX = [CoreLexiconLS]
  }

lemmaEntry :: Text -> Cat -> FeatMap -> Maybe SemExpr -> Maybe Double -> LexEntry
lemmaEntry lemma0 cat0 feats0 sem0 weight0 = LexEntry {
    triggerLX = LemmaLT lemma0
  , catLX = cat0
  , featsLX = feats0
  , semLX = sem0
  , weightLX = weight0
  , sourcesLX = [CoreLexiconLS]
  }

surfaceSeqEntry :: [Text] -> Cat -> FeatMap -> Maybe SemExpr -> Maybe Double -> LexEntry
surfaceSeqEntry forms0 cat0 feats0 sem0 weight0 = LexEntry {
    triggerLX = SurfaceSeqLT forms0
  , catLX = cat0
  , featsLX = feats0
  , semLX = sem0
  , weightLX = weight0
  , sourcesLX = [CoreLexiconLS]
  }

lemmaSeqEntry :: [Text] -> Cat -> FeatMap -> Maybe SemExpr -> Maybe Double -> LexEntry
lemmaSeqEntry lemmas0 cat0 feats0 sem0 weight0 = LexEntry {
    triggerLX = LemmaSeqLT lemmas0
  , catLX = cat0
  , featsLX = feats0
  , semLX = sem0
  , weightLX = weight0
  , sourcesLX = [CoreLexiconLS]
  }

featMap :: [(FeatKey, FeatVal)] -> FeatMap
featMap = M.fromList

mergeFeatMapsList :: [FeatMap] -> FeatMap
mergeFeatMapsList = M.unions

pronounFeats :: Text -> Text -> Text -> FeatMap
pronounFeats person0 number0 case0 =
  featMap
    [ (PersonFK, AtomF person0)
    , (NumberFK, AtomF number0)
    , (CaseFK, AtomF case0)
    ]

sg3Feats :: FeatMap
sg3Feats = featMap [(PersonFK, AtomF "p3"), (NumberFK, AtomF "sg")]

whFeats :: FeatMap
whFeats = featMap [(WhFK, BoolF True)]

gapNpFeats :: FeatMap
gapNpFeats = featMap [(GapFK, AtomF "np")]

finiteFeats :: FeatMap
finiteFeats = featMap [(FinFK, BoolF True)]

pastFiniteFeats :: FeatMap
pastFiniteFeats = featMap [(FinFK, BoolF True), (TenseFK, AtomF "past")]

intransitiveVerbFeats :: FeatMap
intransitiveVerbFeats = featMap [(SubcatFK, ListF [])]

transitiveVerbFeats :: FeatMap
transitiveVerbFeats = featMap [(SubcatFK, ListF [AtomF "NP[obj]"])]