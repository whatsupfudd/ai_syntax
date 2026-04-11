{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}

module Syntax.Grammar
  ( RuleId(..)
  , SemHookId(..)
  , Symbol(..)
  , RuleSym(..)
  , Rule(..)
  , Grammar(..)
  , GrammarErr(..)
  , UnifyErr(..)
  , UnifyEnv
  , emptyGrammar
  , mkGrammar
  , defaultGrammar
  , lookupRuleById
  , lookupRulesByLhs
  , lookupPredictiveRules
  , lookupRulesByFirstCat
  , lookupRulesByFirstSymbol
  , lookupAllowedShapesByLhs
  , lookupAllowedSymbolShapesByLhs
  , catShapeAllowedByGrammar
  , symbolShapeAllowedByGrammar
  , headChildIxRule
  , ruleWeight
  , ruleSemHook
  , lhsRuleSym
  , rhsCatsRule
  , firstSymbolRule
  , firstCatRule
  , symbolCatMaybe
  , isLexSymbol
  , isNonTermSymbol
  , isGapSymbol
  , isEpsilonSymbol
  , itemCatMatches
  , varFeatVal
  , isFeatVarVal
  , applyUnifyEnvFeatVal
  , applyUnifyEnvFeatMap
  , requireFeatKeys
  , unifyFeatVal
  , unifyFeatMap
  , unifyFeatMaps
  , unifyFeatMapsWithEnv
  , unifyRuleLhs
  , unifyRuleItem
  , inheritedFeatKeysGrammar
  ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Int (Int32)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Syntax.Types

newtype RuleId = RuleId Int32
  deriving stock (Eq, Ord, Show, Generic)

newtype SemHookId = SemHookId Text
  deriving stock (Eq, Ord, Show, Generic)

data Symbol
  = NonTermSG Cat
  | LexCatSG Cat
  | GapSG GapKind
  | EpsilonSG
  deriving stock (Eq, Ord, Show, Generic)

data RuleSym = RuleSym
  { symbolRS :: Symbol
  , featsRS :: FeatMap
  }
  deriving stock (Eq, Ord, Show, Generic)

data Rule = Rule
  { uidRL :: RuleId
  , nameRL :: Text
  , lhsCatRL :: Cat
  , lhsFeatsRL :: FeatMap
  , rhsRL :: [RuleSym]
  , headChildIxRL :: Int
  , semHookRL :: Maybe SemHookId
  , weightRL :: Maybe Double
  }
  deriving stock (Eq, Ord, Show, Generic)

data Grammar = Grammar
  { rulesGR :: [Rule]
  , rulesByIdGR :: Map RuleId Rule
  , rulesByLhsGR :: Map Cat [Rule]
  , rulesByFirstCatGR :: Map Cat [Rule]
  , symbolShapesByLhsGR :: Map Cat [[Symbol]]
  , shapesByLhsGR :: Map Cat [[Cat]]
  }
  deriving stock (Eq, Show, Generic)

data GrammarErr =
    DuplicateRuleIdGE RuleId
  | EmptyRhsGE RuleId
  | InvalidHeadChildIxGE RuleId Int Int
  deriving stock (Eq, Show, Generic)

data UnifyErr =
    MissingRequiredFeatUE FeatKey
  | CategoryMismatchUE Cat Cat
  | SymbolCatMismatchUE Symbol Cat
  | FeatTypeMismatchUE FeatVal FeatVal
  | FeatAtomMismatchUE Text Text
  | FeatBoolMismatchUE Bool Bool
  | FeatIntMismatchUE Int32 Int32
  | FeatListLengthMismatchUE Int Int
  | FeatOccursCheckUE Text FeatVal
  | UnifyAtKeyUE FeatKey UnifyErr
  | UnifyAtIndexUE Int UnifyErr
  deriving stock (Eq, Show, Generic)

type UnifyEnv = Map Text FeatVal

emptyGrammar :: Grammar
emptyGrammar = Grammar { 
      rulesGR = []
    , rulesByIdGR = M.empty
    , rulesByLhsGR = M.empty
    , rulesByFirstCatGR = M.empty
    , symbolShapesByLhsGR = M.empty
    , shapesByLhsGR = M.empty
    }


mkGrammar :: [Rule] -> Either [GrammarErr] Grammar
mkGrammar rules0 =
  case validateRules rules0 of
    [] -> Right (buildGrammar rules0)
    errs0 -> Left errs0

defaultGrammar :: Grammar
defaultGrammar =
  case mkGrammar defaultRules of
    Right grammar0 -> grammar0
    Left errs0 -> error ("Syntax.Grammar.defaultGrammar: invalid built-in grammar: " <> show errs0)

lookupRuleById :: Grammar -> RuleId -> Maybe Rule
lookupRuleById grammar0 uidRule0 = M.lookup uidRule0 grammar0.rulesByIdGR

lookupRulesByLhs :: Grammar -> Cat -> [Rule]
lookupRulesByLhs grammar0 cat0 = M.findWithDefault [] cat0 grammar0.rulesByLhsGR

lookupPredictiveRules :: Grammar -> Cat -> [Rule]
lookupPredictiveRules = lookupRulesByLhs

lookupRulesByFirstCat :: Grammar -> Cat -> [Rule]
lookupRulesByFirstCat grammar0 cat0 = M.findWithDefault [] cat0 grammar0.rulesByFirstCatGR

lookupRulesByFirstSymbol :: Grammar -> Symbol -> [Rule]
lookupRulesByFirstSymbol grammar0 symbol0 =
  case symbolCatMaybe symbol0 of
    Just cat0 -> filter (\rule0 -> firstSymbolRule rule0 == Just symbol0) (lookupRulesByFirstCat grammar0 cat0)
    Nothing -> filter (\rule0 -> firstSymbolRule rule0 == Just symbol0) grammar0.rulesGR

lookupAllowedShapesByLhs :: Grammar -> Cat -> [[Cat]]
lookupAllowedShapesByLhs grammar0 cat0 = M.findWithDefault [] cat0 grammar0.shapesByLhsGR

lookupAllowedSymbolShapesByLhs :: Grammar -> Cat -> [[Symbol]]
lookupAllowedSymbolShapesByLhs grammar0 cat0 = M.findWithDefault [] cat0 grammar0.symbolShapesByLhsGR

catShapeAllowedByGrammar :: Grammar -> Cat -> [Cat] -> Bool
catShapeAllowedByGrammar grammar0 cat0 childCats0 = childCats0 `elem` lookupAllowedShapesByLhs grammar0 cat0

symbolShapeAllowedByGrammar :: Grammar -> Cat -> [Symbol] -> Bool
symbolShapeAllowedByGrammar grammar0 cat0 childSyms0 = childSyms0 `elem` lookupAllowedSymbolShapesByLhs grammar0 cat0

headChildIxRule :: Rule -> Int
headChildIxRule rule0 = rule0.headChildIxRL

ruleWeight :: Rule -> Maybe Double
ruleWeight rule0 = rule0.weightRL

ruleSemHook :: Rule -> Maybe SemHookId
ruleSemHook rule0 = rule0.semHookRL


lhsRuleSym :: Rule -> RuleSym
lhsRuleSym rule0 =
  RuleSym
    { symbolRS = NonTermSG rule0.lhsCatRL
    , featsRS = rule0.lhsFeatsRL
    }


rhsCatsRule :: Rule -> [Cat]
rhsCatsRule rule0 = map (shapeCatSymbol . (.symbolRS)) rule0.rhsRL


firstSymbolRule :: Rule -> Maybe Symbol
firstSymbolRule rule0 =
  case rule0.rhsRL of
    sym0 : _ -> Just sym0.symbolRS
    [] -> Nothing


firstCatRule :: Rule -> Maybe Cat
firstCatRule rule0 = firstJust (map (symbolCatMaybe . (.symbolRS)) rule0.rhsRL)


symbolCatMaybe :: Symbol -> Maybe Cat
symbolCatMaybe symbol0 =
  case symbol0 of
    NonTermSG cat0 -> Just cat0
    LexCatSG cat0 -> Just cat0
    GapSG {} -> Nothing
    EpsilonSG -> Nothing


isLexSymbol :: Symbol -> Bool
isLexSymbol symbol0 =
  case symbol0 of
    LexCatSG {} -> True
    _ -> False


isNonTermSymbol :: Symbol -> Bool
isNonTermSymbol symbol0 =
  case symbol0 of
    NonTermSG {} -> True
    _ -> False


isGapSymbol :: Symbol -> Bool
isGapSymbol symbol0 =
  case symbol0 of
    GapSG {} -> True
    _ -> False


isEpsilonSymbol :: Symbol -> Bool
isEpsilonSymbol symbol0 = symbol0 == EpsilonSG


itemCatMatches :: RuleSym -> Cat -> Bool
itemCatMatches item0 cat0 =
  case item0.symbolRS of
    NonTermSG cat1 -> cat1 == cat0
    LexCatSG cat1 -> cat1 == cat0
    GapSG {} -> False
    EpsilonSG -> False


varFeatVal :: Text -> FeatVal
varFeatVal txt0 =
  case T.stripPrefix "?" txt0 of
    Just rest0
      | not (T.null rest0) -> AtomF txt0
    _ -> AtomF ("?" <> txt0)


isFeatVarVal :: FeatVal -> Bool
isFeatVarVal feat0 =
  case featVarName feat0 of
    Just {} -> True
    Nothing -> False


applyUnifyEnvFeatVal :: UnifyEnv -> FeatVal -> FeatVal
applyUnifyEnvFeatVal env0 feat0 =
  case feat0 of
    AtomF txt0 ->
      case featVarName feat0 of
        Just name0 ->
          case M.lookup name0 env0 of
            Nothing -> AtomF txt0
            Just feat1 -> applyUnifyEnvFeatVal env0 feat1
        Nothing -> AtomF txt0
    BoolF {} -> feat0
    IntF {} -> feat0
    ListF feats0 -> ListF (map (applyUnifyEnvFeatVal env0) feats0)
    StructF feats0 -> StructF (M.map (applyUnifyEnvFeatVal env0) feats0)


applyUnifyEnvFeatMap :: UnifyEnv -> FeatMap -> FeatMap
applyUnifyEnvFeatMap env0 feats0 = M.map (applyUnifyEnvFeatVal env0) feats0


requireFeatKeys :: [FeatKey] -> FeatMap -> Either UnifyErr FeatMap
requireFeatKeys keys0 feats0 = foldM ensureKey feats0 keys0
  where
  ensureKey acc0 key0 =
    case M.lookup key0 acc0 of
      Just {} -> Right acc0
      Nothing -> Left (MissingRequiredFeatUE key0)


unifyFeatVal :: FeatVal -> FeatVal -> Either UnifyErr FeatVal
unifyFeatVal lhs0 rhs0 = fmap snd (unifyFeatValWithEnv M.empty lhs0 rhs0)


unifyFeatMap :: FeatMap -> FeatMap -> Either UnifyErr FeatMap
unifyFeatMap = unifyFeatMaps


unifyFeatMaps :: FeatMap -> FeatMap -> Either UnifyErr FeatMap
unifyFeatMaps lhs0 rhs0 = fmap snd (unifyFeatMapsWithEnv M.empty lhs0 rhs0)


unifyFeatMapsWithEnv :: UnifyEnv -> FeatMap -> FeatMap -> Either UnifyErr (UnifyEnv, FeatMap)
unifyFeatMapsWithEnv env0 lhs0 rhs0 = do
  (env1, merged0) <- foldM stepKey (env0, M.empty) allKeys0
  pure (env1, applyUnifyEnvFeatMap env1 merged0)
  where
  allKeys0 = S.toAscList (M.keysSet lhs0 `S.union` M.keysSet rhs0)

  stepKey (envAcc0, mergedAcc0) key0 =
    case (M.lookup key0 lhs0, M.lookup key0 rhs0) of
      (Nothing, Nothing) -> Right (envAcc0, mergedAcc0)
      (Just feat0, Nothing) ->
        Right (envAcc0, M.insert key0 (applyUnifyEnvFeatVal envAcc0 feat0) mergedAcc0)
      (Nothing, Just feat0) ->
        Right (envAcc0, M.insert key0 (applyUnifyEnvFeatVal envAcc0 feat0) mergedAcc0)
      (Just featL0, Just featR0) -> do
        (envAcc1, featU0) <- first (UnifyAtKeyUE key0) (unifyFeatValWithEnv envAcc0 featL0 featR0)
        Right (envAcc1, M.insert key0 featU0 mergedAcc0)


unifyRuleLhs :: Rule -> Cat -> FeatMap -> Either UnifyErr FeatMap
unifyRuleLhs rule0 cat0 feats0
  | rule0.lhsCatRL /= cat0 = Left (CategoryMismatchUE rule0.lhsCatRL cat0)
  | otherwise = unifyFeatMaps rule0.lhsFeatsRL feats0


unifyRuleItem :: RuleSym -> Cat -> FeatMap -> Either UnifyErr FeatMap
unifyRuleItem item0 cat0 feats0 =
  case item0.symbolRS of
    NonTermSG expected0
      | expected0 /= cat0 -> Left (SymbolCatMismatchUE item0.symbolRS cat0)
      | otherwise -> unifyFeatMaps item0.featsRS feats0
    LexCatSG expected0
      | expected0 /= cat0 -> Left (SymbolCatMismatchUE item0.symbolRS cat0)
      | otherwise -> unifyFeatMaps item0.featsRS feats0
    GapSG {} -> Left (SymbolCatMismatchUE item0.symbolRS cat0)
    EpsilonSG -> Left (SymbolCatMismatchUE item0.symbolRS cat0)


inheritedFeatKeysGrammar :: Cat -> [FeatKey]
inheritedFeatKeysGrammar cat0 =
  case cat0 of
    S -> [FinFK, TenseFK, ClauseTypeFK]
    VP -> [FinFK, TenseFK, VoiceFK, SubcatFK]
    NP -> [NumberFK, PersonFK, CaseFK, DefiniteFK, WhFK]
    CP -> [FinFK, WhFK, ClauseTypeFK]
    RelClause -> [FinFK, WhFK, GapFK]
    _ -> []


validateRules :: [Rule] -> [GrammarErr]
validateRules rules0 = duplicateRuleIdErrs rules0 <> concatMap validateRule rules0


validateRule :: Rule -> [GrammarErr]
validateRule rule0 =
  [ EmptyRhsGE rule0.uidRL | null rule0.rhsRL ]
    <> [ InvalidHeadChildIxGE rule0.uidRL rule0.headChildIxRL (length rule0.rhsRL)
       | rule0.headChildIxRL < 0 || rule0.headChildIxRL >= length rule0.rhsRL
       ]


duplicateRuleIdErrs :: [Rule] -> [GrammarErr]
duplicateRuleIdErrs rules0 = map DuplicateRuleIdGE (dupIds rules0)
  where
  dupIds xs0 = iterLoop S.empty S.empty xs0
  iterLoop :: S.Set RuleId -> S.Set RuleId -> [Rule] -> [RuleId]
  iterLoop seen0 dups0 xs0 =
    case xs0 of
      [] -> S.toAscList dups0
      rule0 : rest0 ->
        let
          uid0 = rule0.uidRL
        in
        if uid0 `S.member` seen0 then
          iterLoop seen0 (S.insert uid0 dups0) rest0
        else
          iterLoop (S.insert uid0 seen0) dups0 rest0


buildGrammar :: [Rule] -> Grammar
buildGrammar rules0 =
  Grammar
    { rulesGR = rules0
    , rulesByIdGR = M.fromList [(rule0.uidRL, rule0) | rule0 <- rules0]
    , rulesByLhsGR = foldl' (\acc0 rule0 -> insertBucket rule0.lhsCatRL rule0 acc0) M.empty rules0
    , rulesByFirstCatGR = foldl' insertFirstCatRule M.empty rules0
    , symbolShapesByLhsGR = dedupeBucketMap (foldl' insertSymbolShape M.empty rules0)
    , shapesByLhsGR = dedupeBucketMap (foldl' insertCatShape M.empty rules0)
    }
  where
  insertFirstCatRule acc0 rule0 =
    case firstCatRule rule0 of
      Nothing -> acc0
      Just cat0 -> insertBucket cat0 rule0 acc0

  insertSymbolShape acc0 rule0 = insertBucket rule0.lhsCatRL (map (.symbolRS) rule0.rhsRL) acc0
  insertCatShape acc0 rule0 = insertBucket rule0.lhsCatRL (rhsCatsRule rule0) acc0

insertBucket :: Ord k => k -> a -> Map k [a] -> Map k [a]
insertBucket key0 val0 acc0 =
  M.alter update0 key0 acc0
  where
  update0 Nothing = Just [val0]
  update0 (Just vals0) = Just (vals0 <> [val0])

dedupeBucketMap :: Ord a => Map k [a] -> Map k [a]
dedupeBucketMap = M.map (\vals0 -> S.toAscList (S.fromList vals0))

shapeCatSymbol :: Symbol -> Cat
shapeCatSymbol symbol0 =
  case symbol0 of
    NonTermSG cat0 -> cat0
    LexCatSG cat0 -> cat0
    GapSG {} -> EmptyCat
    EpsilonSG -> EmptyCat

featVarName :: FeatVal -> Maybe Text
featVarName feat0 =
  case feat0 of
    AtomF txt0 ->
      case T.stripPrefix "?" txt0 of
        Just name0
          | not (T.null name0) -> Just name0
        _ -> Nothing
    _ -> Nothing

occursFeatVar :: Text -> FeatVal -> Bool
occursFeatVar name0 feat0 =
  case feat0 of
    AtomF {} ->
      case featVarName feat0 of
        Just name1 -> name0 == name1
        Nothing -> False
    BoolF {} -> False
    IntF {} -> False
    ListF feats0 -> any (occursFeatVar name0) feats0
    StructF feats0 -> any (occursFeatVar name0) (M.elems feats0)

unifyFeatValWithEnv :: UnifyEnv -> FeatVal -> FeatVal -> Either UnifyErr (UnifyEnv, FeatVal)
unifyFeatValWithEnv env0 lhs0 rhs0 =
  let lhs1 = applyUnifyEnvFeatVal env0 lhs0
      rhs1 = applyUnifyEnvFeatVal env0 rhs0
  in case (featVarName lhs1, featVarName rhs1) of
       (Just nameL0, Just nameR0)
         | nameL0 == nameR0 -> Right (env0, lhs1)
       (Just nameL0, _) -> bindFeatVar env0 nameL0 rhs1
       (_, Just nameR0) -> bindFeatVar env0 nameR0 lhs1
       _ ->
         case (lhs1, rhs1) of
           (AtomF txtL0, AtomF txtR0)
             | txtL0 == txtR0 -> Right (env0, lhs1)
             | otherwise -> Left (FeatAtomMismatchUE txtL0 txtR0)
           (BoolF boolL0, BoolF boolR0)
             | boolL0 == boolR0 -> Right (env0, lhs1)
             | otherwise -> Left (FeatBoolMismatchUE boolL0 boolR0)
           (IntF intL0, IntF intR0)
             | intL0 == intR0 -> Right (env0, lhs1)
             | otherwise -> Left (FeatIntMismatchUE intL0 intR0)
           (ListF xs0, ListF ys0) -> do
             (env1, zs0) <- unifyFeatListsWithEnv env0 xs0 ys0
             Right (env1, ListF zs0)
           (StructF lhsMap0, StructF rhsMap0) -> do
             (env1, outMap0) <- unifyFeatMapsWithEnv env0 lhsMap0 rhsMap0
             Right (env1, StructF outMap0)
           _ -> Left (FeatTypeMismatchUE lhs1 rhs1)

bindFeatVar :: UnifyEnv -> Text -> FeatVal -> Either UnifyErr (UnifyEnv, FeatVal)
bindFeatVar env0 name0 feat0 =
  let feat1 = applyUnifyEnvFeatVal env0 feat0
      self0 = varFeatVal name0
  in case featVarName feat1 of
       Just name1
         | name0 == name1 -> Right (env0, self0)
       _ ->
         case M.lookup name0 env0 of
           Just feat2 -> unifyFeatValWithEnv env0 feat2 feat1
           Nothing
             | occursFeatVar name0 feat1 -> Left (FeatOccursCheckUE name0 feat1)
             | otherwise -> Right (M.insert name0 feat1 env0, feat1)

unifyFeatListsWithEnv :: UnifyEnv -> [FeatVal] -> [FeatVal] -> Either UnifyErr (UnifyEnv, [FeatVal])
unifyFeatListsWithEnv env0 xs0 ys0
  | length xs0 /= length ys0 = Left (FeatListLengthMismatchUE (length xs0) (length ys0))
  | otherwise = do
      (env1, zsRev0) <- foldM stepItem (env0, []) (zip3 [0 ..] xs0 ys0)
      Right (env1, reverse zsRev0)
  where
  stepItem (envAcc0, zsAcc0) (ix0, featL0, featR0) = do
    (envAcc1, featU0) <- first (UnifyAtIndexUE ix0) (unifyFeatValWithEnv envAcc0 featL0 featR0)
    Right (envAcc1, featU0 : zsAcc0)

firstJust :: [Maybe a] -> Maybe a
firstJust xs0 =
  case xs0 of
    [] -> Nothing
    Nothing : rest0 -> firstJust rest0
    Just x0 : _ -> Just x0

defaultRules :: [Rule]
defaultRules =
  [ coreRule 1 "root-s" RootCat mempty
      [nonTerm S mempty]
      0 (Just "root.pass")

  , coreRule 2 "root-cp" RootCat mempty
      [nonTerm CP mempty]
      0 (Just "root.pass")

  , coreRule 3 "s-decl" S
      (featMap
        [ (FinFK, BoolF True)
        , (TenseFK, varFeatVal "t")
        , (ClauseTypeFK, AtomF "decl")
        , (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        ])
      [ nonTerm NP (featMap
          [ (CaseFK, AtomF "nom")
          , (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      , nonTerm VP (featMap
          [ (FinFK, BoolF True)
          , (TenseFK, varFeatVal "t")
          , (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      1 (Just "s.pred")

  , coreRule 4 "s-imp" S
      (featMap
        [ (FinFK, BoolF True)
        , (TenseFK, varFeatVal "t")
        , (ClauseTypeFK, AtomF "imp")
        , (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        ])
      [ nonTerm VP (featMap
          [ (FinFK, BoolF True)
          , (TenseFK, varFeatVal "t")
          , (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      0 (Just "s.imp")

  , coreRule 5 "s-coord" S
      (featMap
        [ (ClauseTypeFK, AtomF "coord") ])
      [ nonTerm S mempty
      , lexCat Conj mempty
      , nonTerm S mempty
      ]
      0 (Just "coord")

  , coreRule 6 "cp-wh" CP
      (featMap
        [ (ClauseTypeFK, AtomF "interrogative")
        , (WhFK, BoolF True)
        , (FinFK, BoolF True)
        ])
      [ nonTerm WhNP (featMap
          [ (WhFK, BoolF True) ])
      , lexCat C (featMap
          [ (FinFK, BoolF True) ])
      , nonTerm S (featMap
          [ (FinFK, BoolF True)
          , (GapFK, AtomF "np")
          ])
      ]
      2 (Just "cp.wh")

  , coreRule 7 "cp-comp" CP
      (featMap
        [ (ClauseTypeFK, AtomF "subordinate") ])
      [ lexCat C mempty
      , nonTerm S mempty
      ]
      1 (Just "cp.comp")

  , coreRule 8 "cp-bare" CP mempty
      [nonTerm S mempty]
      0 (Just "cp.pass")

  , coreRule 9 "vp-intrans" VP
      (featMap
        [ (FinFK, varFeatVal "fin")
        , (TenseFK, varFeatVal "t")
        , (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        , (SubcatFK, ListF [])
        ])
      [ lexCat V (featMap
          [ (FinFK, varFeatVal "fin")
          , (TenseFK, varFeatVal "t")
          , (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          , (SubcatFK, ListF [])
          ])
      ]
      0 (Just "vp.intrans")

  , coreRule 10 "vp-trans" VP
      (featMap
        [ (FinFK, varFeatVal "fin")
        , (TenseFK, varFeatVal "t")
        , (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        , (SubcatFK, ListF [])
        ])
      [ lexCat V (featMap
          [ (FinFK, varFeatVal "fin")
          , (TenseFK, varFeatVal "t")
          , (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          , (SubcatFK, ListF [AtomF "NP[obj]"])
          ])
      , nonTerm NP (featMap
          [ (CaseFK, AtomF "obj") ])
      ]
      0 (Just "vp.trans")

  , coreRule 11 "vp-pp" VP mempty
      [ nonTerm VP mempty
      , nonTerm PP mempty
      ]
      0 (Just "vp.pp")

  , coreRule 12 "vp-adv-left" VP mempty
      [ nonTerm AdvP mempty
      , nonTerm VP mempty
      ]
      1 (Just "vp.adv")

  , coreRule 13 "vp-adv-right" VP mempty
      [ nonTerm VP mempty
      , nonTerm AdvP mempty
      ]
      0 (Just "vp.adv")

  , coreRule 14 "vp-coord" VP mempty
      [ nonTerm VP mempty
      , lexCat Conj mempty
      , nonTerm VP mempty
      ]
      0 (Just "coord")

  , coreRule 15 "np-proper" NP
      (featMap
        [ (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        ])
      [ lexCat ProperN (featMap
          [ (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      0 (Just "np.proper")

  , coreRule 16 "np-lex" NP mempty
      [lexCat NP mempty]
      0 (Just "np.lex")

  , coreRule 17 "np-nbar" NP
      (featMap
        [ (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        ])
      [ nonTerm NBar (featMap
          [ (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      0 (Just "np.nbar")

  , coreRule 18 "np-det" NP
      (featMap
        [ (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        , (DefiniteFK, varFeatVal "d")
        ])
      [ lexCat Det (featMap
          [ (DefiniteFK, varFeatVal "d") ])
      , nonTerm NBar (featMap
          [ (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      1 (Just "np.det")

  , coreRule 19 "np-det-rel" NP
      (featMap
        [ (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        , (DefiniteFK, varFeatVal "d")
        ])
      [ lexCat Det (featMap
          [ (DefiniteFK, varFeatVal "d") ])
      , nonTerm NBar (featMap
          [ (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      , nonTerm RelClause mempty
      ]
      1 (Just "np.det.rel")

  , coreRule 20 "np-coord" NP mempty
      [ nonTerm NP mempty
      , lexCat Conj mempty
      , nonTerm NP mempty
      ]
      0 (Just "coord")

  , coreRule 21 "nbar-n" NBar
      (featMap
        [ (NumberFK, varFeatVal "n")
        , (PersonFK, varFeatVal "p")
        ])
      [ lexCat N (featMap
          [ (NumberFK, varFeatVal "n")
          , (PersonFK, varFeatVal "p")
          ])
      ]
      0 (Just "nbar.n")

  , coreRule 22 "nbar-adj" NBar mempty
      [ nonTerm AdjP mempty
      , nonTerm NBar mempty
      ]
      1 (Just "nbar.adj")

  , coreRule 23 "nbar-pp" NBar mempty
      [ nonTerm NBar mempty
      , nonTerm PP mempty
      ]
      0 (Just "nbar.pp")

  , coreRule 24 "pp-np" PP mempty
      [ lexCat P mempty
      , nonTerm NP mempty
      ]
      0 (Just "pp")

  , coreRule 25 "pp-whnp" PP mempty
      [ lexCat P mempty
      , nonTerm WhNP mempty
      ]
      0 (Just "pp")

  , coreRule 26 "adjp-lex" AdjP mempty
      [lexCat AdjP mempty]
      0 (Just "adj.lex")

  , coreRule 27 "advp-lex" AdvP mempty
      [lexCat AdvP mempty]
      0 (Just "adv.lex")

  , coreRule 28 "whnp-lex" WhNP
      (featMap
        [ (WhFK, BoolF True) ])
      [ lexCat WhNP (featMap
          [ (WhFK, BoolF True) ])
      ]
      0 (Just "whnp.lex")

  , coreRule 29 "relcl-relpro" RelClause
      (featMap
        [ (WhFK, BoolF True)
        , (GapFK, AtomF "np")
        ])
      [ lexCat RelPro (featMap
          [ (WhFK, BoolF True) ])
      , nonTerm S (featMap
          [ (GapFK, AtomF "np") ])
      ]
      1 (Just "relcl.restrict")

  , coreRule 30 "relcl-s" RelClause mempty
      [nonTerm S mempty]
      0 (Just "relcl.pass")

  , coreRule 31 "relcl-cp" RelClause mempty
      [nonTerm CP mempty]
      0 (Just "relcl.pass")
  ]

coreRule :: Int32 -> Text -> Cat -> FeatMap -> [RuleSym] -> Int -> Maybe Text -> Rule
coreRule uid0 name0 lhsCat0 lhsFeats0 rhs0 headIx0 semHook0 =
  Rule
    { uidRL = RuleId uid0
    , nameRL = name0
    , lhsCatRL = lhsCat0
    , lhsFeatsRL = lhsFeats0
    , rhsRL = rhs0
    , headChildIxRL = headIx0
    , semHookRL = SemHookId <$> semHook0
    , weightRL = Just 1.0
    }

nonTerm :: Cat -> FeatMap -> RuleSym
nonTerm cat0 feats0 =
  RuleSym
    { symbolRS = NonTermSG cat0
    , featsRS = feats0
    }

lexCat :: Cat -> FeatMap -> RuleSym
lexCat cat0 feats0 =
  RuleSym
    { symbolRS = LexCatSG cat0
    , featsRS = feats0
    }

featMap :: [(FeatKey, FeatVal)] -> FeatMap
featMap = M.fromList