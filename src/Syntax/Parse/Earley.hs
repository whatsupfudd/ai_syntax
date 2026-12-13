{-# LANGUAGE DerivingStrategies #-}

module Syntax.Parse.Earley
  ( ParseCfg(..)
  , defaultParseCfg
  , ParseTrace(..)
  , ParseErr(..)
  , ParseResult(..)
  , parseSent
  , parseSentResult
  , parseSentDebug
  ) where

import Control.Monad (foldM, forM_, when)
import Control.Monad.State.Strict (StateT, evalStateT, get, lift, modify', put)
import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import Data.Text (Text)

import Syntax.Grammar
import Syntax.Lexicon
import Syntax.Types

data ParseCfg = ParseCfg
  { startCatsPC :: [Cat]
  , allowPartialRootsPC :: !Bool
  , requireLexicalCoveragePC :: !Bool
  , maxStepsPC :: Maybe Int
  , keepTracePC :: !Bool
  }
  deriving stock (Eq, Show)

data ParseTrace
  = SeedStartPT RuleId Int
  | PredictRulePT RuleId Int Cat
  | AdvancePT RuleId Int Cat Int Int
  | CompleteItemPT RuleId Cat Int Int
  | AddConstituentPT Cat Int Int Bool
  deriving stock (Eq, Show)

data ParseErr
  = InvalidRuleHeadIxPE RuleId Int Int
  | UnsupportedEpsilonRulePE RuleId
  | UnsupportedEpsilonSymbolPE RuleId Int
  | UnsupportedGapSymbolPE RuleId Int GapKind
  | NoLexicalHypothesesPE TokId Text
  | NoStartRulesPE [Cat]
  | StepLimitExceededPE Int
  | NoCompleteParsePE [Cat]
  | InternalParseErrPE Text
  deriving stock (Eq, Show)

data ParseResult = ParseResult
  { chartPR :: Chart
  , forestPR :: PackedForest
  , rootCountPR :: Int
  , chartColCountPR :: Int
  , itemCountPR :: Int
  , tracePR :: [ParseTrace]
  }
  deriving stock (Eq, Show)

defaultParseCfg :: ParseCfg
defaultParseCfg =
  ParseCfg
    { startCatsPC = [S, CP]
    , allowPartialRootsPC = False
    , requireLexicalCoveragePC = True
    , maxStepsPC = Just 200000
    , keepTracePC = False
    }

parseSent :: ParseCfg -> Grammar -> Lexicon -> [Token] -> Either ParseErr PackedForest
parseSent cfg0 grammar0 lexicon0 tokens0 =
  fmap (.forestPR) (parseSentResult cfg0 grammar0 lexicon0 tokens0)

parseSentResult :: ParseCfg -> Grammar -> Lexicon -> [Token] -> Either ParseErr ParseResult
parseSentResult cfg0 grammar0 lexicon0 tokens0 = do
  validateGrammarForEarley grammar0
  evalStateT runParse (initParseState cfg0 grammar0 lexicon0 tokens0)

parseSentDebug :: ParseCfg -> Grammar -> Lexicon -> [Token] -> Either ParseErr ParseResult
parseSentDebug cfg0 grammar0 lexicon0 tokens0 =
  parseSentResult (cfg0 { keepTracePC = True }) grammar0 lexicon0 tokens0

newtype OriginIx = OriginIx Int
  deriving stock (Eq, Ord, Show)

newtype DotIx = DotIx Int
  deriving stock (Eq, Ord, Show)

type Bindings = UnifyEnv

data BackPtr = BackPtr
  { catBP :: Cat
  , startBP :: Int
  , endBP :: Int
  }
  deriving stock (Eq, Ord, Show)

data PartialAlt = PartialAlt
  { backPtrsPA :: [BackPtr]
  , keysPA :: [ConstitKey]
  }
  deriving stock (Eq, Ord, Show)

data ItemKey = ItemKey
  { ruleIK :: Rule
  , dotIK :: DotIx
  , originIK :: OriginIx
  , endIK :: Int
  , bindingsIK :: Bindings
  }
  deriving stock (Eq, Ord, Show)

data EarleyItem = EarleyItem
  { keyEI :: ItemKey
  , partialAltsEI :: S.Set PartialAlt
  }
  deriving stock (Eq, Show)

data ChartCol = ChartCol
  { ixCC :: Int
  , itemsCC :: Map ItemKey EarleyItem
  }
  deriving stock (Eq, Show)

data Chart = Chart
  { colsCH :: Map Int ChartCol
  , tokenCountCH :: Int
  , itemCountCH :: Int
  }
  deriving stock (Eq, Show)

data ConstitKind
  = LexicalCK
  | PhrasalCK
  deriving stock (Eq, Ord, Show)

data ConstitKey = ConstitKey
  { kindCK :: ConstitKind
  , catCK :: Cat
  , startCK :: Int
  , endCK :: Int
  , featsCK :: FeatMap
  , semCK :: Maybe SemExpr
  }
  deriving stock (Eq, Ord, Show)

data ConstitAlt
  = LexicalCA Token
  | DerivedCA Rule [ConstitKey]
  deriving stock (Eq, Ord, Show)

data Constituent = Constituent
  { uidCT :: NodeId
  , keyCT :: ConstitKey
  , altsCT :: S.Set ConstitAlt
  }
  deriving stock (Eq, Show)

data WorkItem
  = ItemWI ItemKey
  | ConstitWI ConstitKey
  deriving stock (Eq, Ord, Show)

data ParseState = ParseState
  { cfgPS :: ParseCfg
  , grammarPS :: Grammar
  , lexiconPS :: Lexicon
  , tokensPS :: [Token]
  , chartPS :: Map Int ChartCol
  , completedPS :: Map ConstitKey Constituent
  , completedByStartPS :: Map Int (S.Set ConstitKey)
  , lexicalByStartPS :: Map Int (S.Set ConstitKey)
  , queuePS :: Seq WorkItem
  , nextNodeIdPS :: Int32
  , stepsPS :: Int
  , traceRevPS :: [ParseTrace]
  }
  deriving stock (Eq, Show)

type ParseM a = StateT ParseState (Either ParseErr) a

runParse :: ParseM ParseResult
runParse = do
  seedLexicalConstituents
  seedStartItems
  processAgenda
  rootKeys0 <- selectRootCandidates
  when (null rootKeys0) $
    startCats0 >>= \sCats0 ->
    failParse (NoCompleteParsePE sCats0)
  forest0 <- buildPackedForestFromRoots rootKeys0
  state0 <- get
  let chart0 = buildChart state0
  pure $
    ParseResult
      { chartPR = chart0
      , forestPR = forest0
      , rootCountPR = length rootKeys0
      , chartColCountPR = M.size state0.chartPS
      , itemCountPR = chart0.itemCountCH
      , tracePR = reverse state0.traceRevPS
      }
  where
  startCats0 :: ParseM [Cat]
  startCats0 = do
    state0 <- get
    pure (effectiveStartCats state0.cfgPS)

initParseState :: ParseCfg -> Grammar -> Lexicon -> [Token] -> ParseState
initParseState cfg0 grammar0 lexicon0 tokens0 =
  ParseState
    { cfgPS = cfg0
    , grammarPS = grammar0
    , lexiconPS = lexicon0
    , tokensPS = tokens0
    , chartPS = M.fromList [(ix0, ChartCol { ixCC = ix0, itemsCC = M.empty }) | ix0 <- [0 .. length tokens0]]
    , completedPS = M.empty
    , completedByStartPS = M.empty
    , lexicalByStartPS = M.empty
    , queuePS = Seq.empty
    , nextNodeIdPS = 0
    , stepsPS = 0
    , traceRevPS = []
    }

validateGrammarForEarley :: Grammar -> Either ParseErr ()
validateGrammarForEarley grammar0 =
  traverse_ validateRule0 grammar0.rulesGR
  where
  validateRule0 :: Rule -> Either ParseErr ()
  validateRule0 rule0 = do
    when (null rule0.rhsRL) $
      Left (UnsupportedEpsilonRulePE rule0.uidRL)
    when (rule0.headChildIxRL < 0 || rule0.headChildIxRL >= length rule0.rhsRL) $
      Left (InvalidRuleHeadIxPE rule0.uidRL rule0.headChildIxRL (length rule0.rhsRL))
    traverse_ (validateRhsSym rule0.uidRL) (zip [0 ..] rule0.rhsRL)

  validateRhsSym :: RuleId -> (Int, RuleSym) -> Either ParseErr ()
  validateRhsSym uidRule0 (ix0, rhs0) =
    case rhs0.symbolRS of
      EpsilonSG -> Left (UnsupportedEpsilonSymbolPE uidRule0 ix0)
      GapSG gap0 -> Left (UnsupportedGapSymbolPE uidRule0 ix0 gap0)
      _ -> Right ()

seedLexicalConstituents :: ParseM ()
seedLexicalConstituents = do
  state0 <- get
  let lexicon0 = state0.lexiconPS
  let cfg0 = state0.cfgPS
  forM_ (zip [0 ..] state0.tokensPS) $ \(ix0, token0) -> do
    -- v1 uses single-token lexicalization because PackedNode lexical leaves
    -- currently store a single Token.
    let matches0 = lexicalizeToken lexicon0 token0
    when (cfg0.requireLexicalCoveragePC && null matches0) $
      failParse (NoLexicalHypothesesPE token0.uidTK token0.formTK)
    forM_ matches0 $ \match0 -> do
      let key0 =
            ConstitKey
              { kindCK = LexicalCK
              , catCK = match0.catLM
              , startCK = ix0
              , endCK = ix0 + 1
              , featsCK = match0.featsLM
              , semCK = match0.semLM
              }
      _ <- addConstituent key0 (LexicalCA token0)
      pure ()

seedStartItems :: ParseM ()
seedStartItems = do
  state0 <- get
  let startCats0 = effectiveStartCats state0.cfgPS
  let startRules0 = concatMap (lookupRulesByLhs state0.grammarPS) startCats0
  when (null startRules0) $
    failParse (NoStartRulesPE startCats0)
  forM_ startRules0 $ \rule0 -> do
    let item0 =
          EarleyItem
            { keyEI =
                ItemKey
                  { ruleIK = rule0
                  , dotIK = DotIx 0
                  , originIK = OriginIx 0
                  , endIK = 0
                  , bindingsIK = M.empty
                  }
            , partialAltsEI = S.singleton emptyPartialAlt
            }
    addItem item0
    recordTrace (SeedStartPT rule0.uidRL 0)

processAgenda :: ParseM ()
processAgenda = do
  queue0 <- getsPS (.queuePS)
  case Seq.viewl queue0 of
    Seq.EmptyL -> pure ()
    work0 Seq.:< rest0 -> do
      modify' (\state0 -> state0 { queuePS = rest0, stepsPS = state0.stepsPS + 1 })
      checkStepLimit
      processWorkItem work0
      processAgenda

processWorkItem :: WorkItem -> ParseM ()
processWorkItem work0 =
  case work0 of
    ItemWI key0 -> do
      item0 <- lookupItem key0
      maybe (pure ()) processItem item0

    ConstitWI key0 -> do
      constituent0 <- lookupConstituent key0
      maybe (pure ()) processConstituent constituent0

processItem :: EarleyItem -> ParseM ()
processItem item0 =
  case nextSym item0 of
    Nothing ->
      completeItem item0

    Just sym0 ->
      case sym0.symbolRS of
        NonTermSG {} -> do
          predictFromItem item0 sym0
          advanceOverExisting item0 sym0

        LexCatSG {} ->
          advanceOverExisting item0 sym0

        GapSG gap0 ->
          failParse (UnsupportedGapSymbolPE item0.keyEI.ruleIK.uidRL (unDotIx item0.keyEI.dotIK) gap0)

        EpsilonSG ->
          failParse (UnsupportedEpsilonSymbolPE item0.keyEI.ruleIK.uidRL (unDotIx item0.keyEI.dotIK))

completeItem :: EarleyItem -> ParseM ()
completeItem item0 = do
  let rule0 = item0.keyEI.ruleIK
  let origin0 = unOriginIx item0.keyEI.originIK
  let end0 = item0.keyEI.endIK
  let key0 =
        ConstitKey
          { kindCK = PhrasalCK
          , catCK = rule0.lhsCatRL
          , startCK = origin0
          , endCK = end0
          , featsCK = applyBindingsFeatMap item0.keyEI.bindingsIK rule0.lhsFeatsRL
          , semCK = Nothing
          }
  forM_ (S.toList item0.partialAltsEI) $ \alt0 -> do
    _ <- addConstituent key0 (DerivedCA rule0 alt0.keysPA)
    pure ()
  recordTrace (CompleteItemPT rule0.uidRL rule0.lhsCatRL origin0 end0)

predictFromItem :: EarleyItem -> RuleSym -> ParseM ()
predictFromItem item0 sym0 =
  case sym0.symbolRS of
    NonTermSG cat0 -> do
      grammar0 <- getsPS (.grammarPS)
      let pos0 = item0.keyEI.endIK
      let expected0 = concreteFeatMap item0.keyEI.bindingsIK sym0.featsRS
      let rules0 = lookupRulesByLhs grammar0 cat0
      forM_ rules0 $ \rule0 ->
        case seedBindingsFromExpectation expected0 rule0.lhsFeatsRL of
          Left _ -> pure ()
          Right bindings0 -> do
            let childItem0 =
                  EarleyItem
                    { keyEI =
                        ItemKey
                          { ruleIK = rule0
                          , dotIK = DotIx 0
                          , originIK = OriginIx pos0
                          , endIK = pos0
                          , bindingsIK = bindings0
                          }
                    , partialAltsEI = S.singleton emptyPartialAlt
                    }
            addItem childItem0
            recordTrace (PredictRulePT rule0.uidRL pos0 cat0)

    _ ->
      pure ()

advanceOverExisting :: EarleyItem -> RuleSym -> ParseM ()
advanceOverExisting item0 sym0 = do
  candidateKeys0 <- candidateKeysForSymbolAt item0.keyEI.endIK sym0
  forM_ candidateKeys0 $ \key0 -> do
    constituent0 <- lookupConstituent key0
    maybe (pure ()) (tryAdvanceItem item0 sym0) constituent0

processConstituent :: Constituent -> ParseM ()
processConstituent constituent0 = do
  waitingItems0 <- itemsAtColumn constituent0.keyCT.startCK
  forM_ waitingItems0 $ \item0 ->
    case nextSym item0 of
      Just sym0
        | symbolMatchesConstituent sym0 constituent0.keyCT ->
            tryAdvanceItem item0 sym0 constituent0
      _ ->
        pure ()

tryAdvanceItem :: EarleyItem -> RuleSym -> Constituent -> ParseM ()
tryAdvanceItem item0 sym0 constituent0 =
  case matchPatternFeatMap item0.keyEI.bindingsIK sym0.featsRS constituent0.keyCT.featsCK of
    Left _ ->
      pure ()

    Right bindings0 -> do
      let key1 =
            ItemKey
              { ruleIK = item0.keyEI.ruleIK
              , dotIK = succDotIx item0.keyEI.dotIK
              , originIK = item0.keyEI.originIK
              , endIK = constituent0.keyCT.endCK
              , bindingsIK = bindings0
              }
      let alts1 = S.map (appendConstituent constituent0.keyCT) item0.partialAltsEI
      let item1 = EarleyItem { keyEI = key1, partialAltsEI = alts1 }
      addItem item1
      recordTrace
        (AdvancePT item0.keyEI.ruleIK.uidRL item0.keyEI.endIK constituent0.keyCT.catCK constituent0.keyCT.startCK constituent0.keyCT.endCK)

addItem :: EarleyItem -> ParseM ()
addItem item0 = do
  state0 <- get
  let end0 = item0.keyEI.endIK
  let col0 = M.findWithDefault (ChartCol { ixCC = end0, itemsCC = M.empty }) end0 state0.chartPS
  case M.lookup item0.keyEI col0.itemsCC of
    Nothing -> do
      let col1 = col0 { itemsCC = M.insert item0.keyEI item0 col0.itemsCC }
      put state0 { chartPS = M.insert end0 col1 state0.chartPS, queuePS = state0.queuePS Seq.|> ItemWI item0.keyEI }

    Just oldItem0 -> do
      let alts1 = oldItem0.partialAltsEI `S.union` item0.partialAltsEI
      when (alts1 /= oldItem0.partialAltsEI) $ do
        let item1 = oldItem0 { partialAltsEI = alts1 }
        let col1 = col0 { itemsCC = M.insert item0.keyEI item1 col0.itemsCC }
        put state0 { chartPS = M.insert end0 col1 state0.chartPS, queuePS = state0.queuePS Seq.|> ItemWI item0.keyEI }

{- Potentially buggy:
addConstituent :: ConstitKey -> ConstitAlt -> ParseM Bool
addConstituent key0 alt0 = do
  state0 <- get
  case M.lookup key0 state0.completedPS of
    Nothing -> do
      uid0 <- freshNodeId
      let constituent0 =
            Constituent
              { uidCT = uid0
              , keyCT = key0
              , altsCT = S.singleton alt0
              }
      let completed1 = M.insert key0 constituent0 state0.completedPS
      let byStart1 = M.insertWith S.union key0.startCK (S.singleton key0) state0.completedByStartPS
      let lexical1 =
            case key0.kindCK of
              LexicalCK -> M.insertWith S.union key0.startCK (S.singleton key0) state0.lexicalByStartPS
              PhrasalCK -> state0.lexicalByStartPS
      put state0
        { completedPS = completed1
        , completedByStartPS = byStart1
        , lexicalByStartPS = lexical1
        , queuePS = state0.queuePS Seq.|> ConstitWI key0
        }
      recordTrace (AddConstituentPT key0.catCK key0.startCK key0.endCK (key0.kindCK == LexicalCK))
      pure True

    Just constituent0 -> do
      let alts1 = S.insert alt0 constituent0.altsCT
      if alts1 == constituent0.altsCT then
        pure False
      else do
        let constituent1 = constituent0 { altsCT = alts1 }
        put state0 { completedPS = M.insert key0 constituent1 state0.completedPS }
        pure True
--}

addConstituent :: ConstitKey -> ConstitAlt -> ParseM Bool
addConstituent key0 alt0 = do
  state0 <- get
  case M.lookup key0 state0.completedPS of
    Nothing -> do
      uid0 <- freshNodeId

      let
        constituent0 =
          Constituent {
              uidCT = uid0
            , keyCT = key0
            , altsCT = S.singleton alt0
            }

      modify' $ \state1 ->
        let
          completed1 =
            M.insert key0 constituent0 state1.completedPS

          byStart1 =
            M.insertWith S.union
              key0.startCK
              (S.singleton key0)
              state1.completedByStartPS

          lexical1 =
            case key0.kindCK of
              LexicalCK ->
                M.insertWith S.union
                  key0.startCK
                  (S.singleton key0)
                  state1.lexicalByStartPS

              PhrasalCK ->
                state1.lexicalByStartPS
        in
        state1 {
            completedPS = completed1
          , completedByStartPS = byStart1
          , lexicalByStartPS = lexical1
          , queuePS = state1.queuePS Seq.|> ConstitWI key0
          }

      recordTrace
        (AddConstituentPT
          key0.catCK
          key0.startCK
          key0.endCK
          (key0.kindCK == LexicalCK))

      pure True

    Just constituent0 -> do
      let
        alts1 = S.insert alt0 constituent0.altsCT

      if alts1 == constituent0.altsCT then
        pure False
      else do
        let
          constituent1 = constituent0 {
              altsCT = alts1
            }

        modify' $ \state1 ->
          state1 {
              completedPS =
                M.insert key0 constituent1 state1.completedPS
            }

        pure True

selectRootCandidates :: ParseM [ConstitKey]
selectRootCandidates = do
  state0 <- get
  let startCats0 = effectiveStartCats state0.cfgPS
  let tokenCount0 = length state0.tokensPS
  let allConstituents0 = M.elems state0.completedPS
  let exact0 =
        sortOn (.uidCT)
          [ constituent0
          | constituent0 <- allConstituents0
          , constituent0.keyCT.catCK `elem` startCats0
          , constituent0.keyCT.startCK == 0
          , constituent0.keyCT.endCK == tokenCount0
          ]
  if not (null exact0) || not state0.cfgPS.allowPartialRootsPC then
    pure [constituent0.keyCT | constituent0 <- exact0]
  else do
    let prefix0 =
          [ constituent0
          | constituent0 <- allConstituents0
          , constituent0.keyCT.catCK `elem` startCats0
          , constituent0.keyCT.startCK == 0
          ]
    case maximumMaybe [constituent0.keyCT.endCK | constituent0 <- prefix0] of
      Nothing ->
        pure []

      Just bestEnd0 ->
        pure
          [ constituent0.keyCT
          | constituent0 <- sortOn (.uidCT) prefix0
          , constituent0.keyCT.endCK == bestEnd0
          ]

buildPackedForestFromRoots :: [ConstitKey] -> ParseM PackedForest
buildPackedForestFromRoots rootKeys0 = do
  state0 <- get
  lift $
    buildPackedForestFromRootsPure
      state0.tokensPS
      state0.completedPS
      state0.nextNodeIdPS
      rootKeys0

buildPackedForestFromRootsPure :: [Token] -> Map ConstitKey Constituent -> Int32 -> [ConstitKey] -> Either ParseErr PackedForest
buildPackedForestFromRootsPure tokens0 completed0 nextNodeId0 rootKeys0 = do
  let uniqRoots0 = S.toList (S.fromList rootKeys0)
  let reachable0 = collectReachable completed0 uniqRoots0
  let reachableConstituents0 =
        sortOn (.uidCT)
          [ constituent0
          | key0 <- S.toList reachable0
          , Just constituent0 <- [M.lookup key0 completed0]
          ]
  (nextAlt0, nodes0) <- foldM (buildPackedNode tokens0 completed0) (0, M.empty) reachableConstituents0
  rootChildIds0 <- traverse (lookupConstituentNodeId completed0) uniqRoots0
  let rootSpans0 = [spanForWindow tokens0 key0.startCK key0.endCK | key0 <- uniqRoots0]
  let rootSpan0 = fromMaybe (fullSentenceSpan tokens0) (spanHull rootSpans0)
  let rootAlts0 =
        [ PackedAlt
            { uidPA = AltId altIx0
            , headChildIxPA = 0
            , childrenPA = [childId0]
            }
        | (altIx0, childId0) <- zip [nextAlt0 ..] rootChildIds0
        ]
  let rootNodeId0 = NodeId nextNodeId0
  let rootNode0 =
        BranchPN
          { uidBPN = rootNodeId0
          , catBPN = RootCat
          , featsBPN = M.empty
          , semBPN = Nothing
          , spanBPN = rootSpan0
          , altsBPN = rootAlts0
          }
  pure $
    PackedForest
      { rootPF = rootNodeId0
      , nodesPF = M.insert rootNodeId0 rootNode0 nodes0
      }

buildPackedNode :: [Token] -> Map ConstitKey Constituent -> (Int32, Map NodeId PackedNode) -> Constituent -> Either ParseErr (Int32, Map NodeId PackedNode)
buildPackedNode tokens0 completed0 (nextAlt0, nodes0) constituent0 =
  case constituent0.keyCT.kindCK of
    LexicalCK -> do
      token0 <- lexicalTokenFromConstituent constituent0
      let node0 =
            LeafPN
              { uidLPN = constituent0.uidCT
              , catLPN = constituent0.keyCT.catCK
              , featsLPN = constituent0.keyCT.featsCK
              , semLPN = constituent0.keyCT.semCK
              , tokLPN = token0
              }
      pure (nextAlt0, M.insert constituent0.uidCT node0 nodes0)

    PhrasalCK -> do
      (nextAlt1, alts0) <- foldM buildAlt0 (nextAlt0, []) (S.toList constituent0.altsCT)
      let node0 =
            BranchPN
              { uidBPN = constituent0.uidCT
              , catBPN = constituent0.keyCT.catCK
              , featsBPN = constituent0.keyCT.featsCK
              , semBPN = constituent0.keyCT.semCK
              , spanBPN = spanForWindow tokens0 constituent0.keyCT.startCK constituent0.keyCT.endCK
              , altsBPN = alts0
              }
      pure (nextAlt1, M.insert constituent0.uidCT node0 nodes0)
  where
  buildAlt0 (nextAlt1, acc0) alt0 =
    case alt0 of
      LexicalCA {} ->
        failLeft "phrasal constituent unexpectedly contains lexical alternative"

      DerivedCA rule0 childKeys0 -> do
        childIds0 <- traverse (lookupConstituentNodeId completed0) childKeys0
        let alt1 =
              PackedAlt
                { uidPA = AltId nextAlt1
                , headChildIxPA = rule0.headChildIxRL
                , childrenPA = childIds0
                }
        pure (nextAlt1 + 1, acc0 <> [alt1])

lexicalTokenFromConstituent :: Constituent -> Either ParseErr Token
lexicalTokenFromConstituent constituent0 =
  case [token0 | LexicalCA token0 <- S.toList constituent0.altsCT] of
    token0 : _ -> Right token0
    [] -> failLeft "lexical constituent without lexical token"

lookupConstituentNodeId :: Map ConstitKey Constituent -> ConstitKey -> Either ParseErr NodeId
lookupConstituentNodeId completed0 key0 =
  case M.lookup key0 completed0 of
    Nothing -> failLeft "packed forest materialization referenced a missing constituent"
    Just constituent0 -> Right constituent0.uidCT

collectReachable :: Map ConstitKey Constituent -> [ConstitKey] -> S.Set ConstitKey
collectReachable completed0 roots0 = go0 S.empty roots0
  where
  go0 seen0 pending0 =
    case pending0 of
      [] ->
        seen0

      key0 : rest0
        | S.member key0 seen0 ->
            go0 seen0 rest0

        | otherwise ->
            case M.lookup key0 completed0 of
              Nothing ->
                go0 (S.insert key0 seen0) rest0

              Just constituent0 ->
                let children0 =
                      concat
                        [ childKeys0
                        | DerivedCA _ childKeys0 <- S.toList constituent0.altsCT
                        ]
                in go0 (S.insert key0 seen0) (children0 <> rest0)

buildChart :: ParseState -> Chart
buildChart state0 =
  let itemCount0 = sum [M.size col0.itemsCC | col0 <- M.elems state0.chartPS]
  in Chart
      { colsCH = state0.chartPS
      , tokenCountCH = length state0.tokensPS
      , itemCountCH = itemCount0
      }

checkStepLimit :: ParseM ()
checkStepLimit = do
  state0 <- get
  case state0.cfgPS.maxStepsPC of
    Nothing ->
      pure ()

    Just max0 ->
      when (state0.stepsPS > max0) $
        failParse (StepLimitExceededPE state0.stepsPS)

lookupItem :: ItemKey -> ParseM (Maybe EarleyItem)
lookupItem key0 = do
  state0 <- get
  pure $ do
    col0 <- M.lookup key0.endIK state0.chartPS
    M.lookup key0 col0.itemsCC

lookupConstituent :: ConstitKey -> ParseM (Maybe Constituent)
lookupConstituent key0 = do
  state0 <- get
  pure (M.lookup key0 state0.completedPS)

itemsAtColumn :: Int -> ParseM [EarleyItem]
itemsAtColumn ix0 = do
  state0 <- get
  pure $
    case M.lookup ix0 state0.chartPS of
      Nothing -> []
      Just col0 -> M.elems col0.itemsCC

candidateKeysForSymbolAt :: Int -> RuleSym -> ParseM [ConstitKey]
candidateKeysForSymbolAt ix0 sym0 = do
  state0 <- get
  let raw0 =
        case sym0.symbolRS of
          LexCatSG {} -> maybe [] S.toList (M.lookup ix0 state0.lexicalByStartPS)
          NonTermSG {} -> maybe [] S.toList (M.lookup ix0 state0.completedByStartPS)
          GapSG {} -> []
          EpsilonSG -> []
  pure [key0 | key0 <- raw0, symbolMatchesConstituent sym0 key0]

symbolMatchesConstituent :: RuleSym -> ConstitKey -> Bool
symbolMatchesConstituent sym0 key0 =
  case sym0.symbolRS of
    LexCatSG cat0 ->
      cat0 == key0.catCK && key0.kindCK == LexicalCK

    NonTermSG cat0 ->
      cat0 == key0.catCK

    GapSG {} ->
      False

    EpsilonSG ->
      False

nextSym :: EarleyItem -> Maybe RuleSym
nextSym item0 =
  safeIndex (unDotIx item0.keyEI.dotIK) item0.keyEI.ruleIK.rhsRL

appendConstituent :: ConstitKey -> PartialAlt -> PartialAlt
appendConstituent key0 alt0 =
  alt0
    { backPtrsPA = alt0.backPtrsPA <> [backPtrFromKey key0]
    , keysPA = alt0.keysPA <> [key0]
    }

backPtrFromKey :: ConstitKey -> BackPtr
backPtrFromKey key0 =
  BackPtr
    { catBP = key0.catCK
    , startBP = key0.startCK
    , endBP = key0.endCK
    }

emptyPartialAlt :: PartialAlt
emptyPartialAlt =
  PartialAlt
    { backPtrsPA = []
    , keysPA = []
    }

effectiveStartCats :: ParseCfg -> [Cat]
effectiveStartCats cfg0
  | not (null cfg0.startCatsPC) = cfg0.startCatsPC
  | otherwise = [S, CP]

fullSentenceSpan :: [Token] -> Span
fullSentenceSpan tokens0 =
  if null tokens0 then
    Span { charStartSP = 0, charEndSP = 0, tokStartSP = 0, tokEndSP = 0 }
  else
    spanForWindow tokens0 0 (length tokens0)

spanForWindow :: [Token] -> Int -> Int -> Span
spanForWindow tokens0 start0 end0
  | start0 < end0 =
      let left0 = tokens0 !! start0
          right0 = tokens0 !! (end0 - 1)
      in Span
          { charStartSP = left0.spanTK.charStartSP
          , charEndSP = right0.spanTK.charEndSP
          , tokStartSP = left0.spanTK.tokStartSP
          , tokEndSP = right0.spanTK.tokEndSP
          }
  | otherwise =
      zeroWidthBoundary tokens0 start0

zeroWidthBoundary :: [Token] -> Int -> Span
zeroWidthBoundary tokens0 ix0
  | null tokens0 =
      Span { charStartSP = 0, charEndSP = 0, tokStartSP = 0, tokEndSP = 0 }

  | ix0 <= 0 =
      let tok0 = head tokens0
      in Span
          { charStartSP = tok0.spanTK.charStartSP
          , charEndSP = tok0.spanTK.charStartSP
          , tokStartSP = tok0.spanTK.tokStartSP
          , tokEndSP = tok0.spanTK.tokStartSP
          }

  | ix0 >= length tokens0 =
      let tok0 = last tokens0
      in Span
          { charStartSP = tok0.spanTK.charEndSP
          , charEndSP = tok0.spanTK.charEndSP
          , tokStartSP = tok0.spanTK.tokEndSP
          , tokEndSP = tok0.spanTK.tokEndSP
          }

  | otherwise =
      let tok0 = tokens0 !! ix0
      in Span
          { charStartSP = tok0.spanTK.charStartSP
          , charEndSP = tok0.spanTK.charStartSP
          , tokStartSP = tok0.spanTK.tokStartSP
          , tokEndSP = tok0.spanTK.tokStartSP
          }

succDotIx :: DotIx -> DotIx
succDotIx (DotIx ix0) = DotIx (ix0 + 1)

unDotIx :: DotIx -> Int
unDotIx (DotIx ix0) = ix0

unOriginIx :: OriginIx -> Int
unOriginIx (OriginIx ix0) = ix0

recordTrace :: ParseTrace -> ParseM ()
recordTrace trace0 = do
  keep0 <- getsPS (.cfgPS.keepTracePC)
  when keep0 $
    modify' (\state0 -> state0 { traceRevPS = trace0 : state0.traceRevPS })

freshNodeId :: ParseM NodeId
freshNodeId = do
  state0 <- get
  let nodeId0 = NodeId state0.nextNodeIdPS
  put state0 { nextNodeIdPS = state0.nextNodeIdPS + 1 }
  pure nodeId0

getsPS :: (ParseState -> a) -> ParseM a
getsPS f0 = do
  state0 <- get
  pure (f0 state0)

failParse :: ParseErr -> ParseM a
failParse err0 = lift (Left err0)

failLeft :: Text -> Either ParseErr a
failLeft txt0 = Left (InternalParseErrPE txt0)

safeIndex :: Int -> [a] -> Maybe a
safeIndex ix0 xs0
  | ix0 < 0 = Nothing
  | otherwise =
      case drop ix0 xs0 of
        x0 : _ -> Just x0
        [] -> Nothing

maximumMaybe :: Ord a => [a] -> Maybe a
maximumMaybe xs0 =
  case xs0 of
    [] -> Nothing
    x0 : rest0 -> Just (foldl max x0 rest0)

applyBindingsFeatMap :: Bindings -> FeatMap -> FeatMap
applyBindingsFeatMap bindings0 feats0 = applyUnifyEnvFeatMap bindings0 feats0

concreteFeatMap :: Bindings -> FeatMap -> FeatMap
concreteFeatMap = applyBindingsFeatMap

seedBindingsFromExpectation :: FeatMap -> FeatMap -> Either UnifyErr Bindings
seedBindingsFromExpectation expected0 lhsFeats0 = do
  (bindings0, _) <- unifyFeatMapsWithEnv M.empty lhsFeats0 expected0
  pure bindings0

matchPatternFeatMap :: Bindings -> FeatMap -> FeatMap -> Either UnifyErr Bindings
matchPatternFeatMap bindings0 pattern0 actual0 = do
  (bindings1, _) <- unifyFeatMapsWithEnv bindings0 pattern0 actual0
  pure bindings1