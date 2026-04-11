module Syntax.Semantics
  ( SemCfg(..)
  , defaultSemCfg
  , SemEnv(..)
  , defaultSemEnv
  , DetKind(..)
  , SemSeed(..)
  , SemErr(..)
  , interpretTree
  , interpretTreeWithEnv
  , interpretLeaf
  , composeBranch
  , betaReduceSem
  , simplifySemExpr
  ) where

import Control.Applicative ((<|>))
import Control.Monad.State.Strict (StateT (..), evalStateT, get, put, runStateT)
import Data.Char (isAlphaNum)
import Data.Int (Int32)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Syntax.Types

data SemCfg = SemCfg
  { preferStoredLeafSemCfg :: !Bool
  , allowStoredBranchSemFallbackCfg :: !Bool
  , betaReduceSemCfg :: !Bool
  , lowerCaseSymbolsCfg :: !Bool
  , sanitizeSymbolsCfg :: !Bool
  , existentializeBareNpcfg :: !Bool
  , requireClosedRootSemCfg :: !Bool
  }
  deriving (Eq, Show)

defaultSemCfg :: SemCfg
defaultSemCfg = SemCfg
  { preferStoredLeafSemCfg = False
  , allowStoredBranchSemFallbackCfg = True
  , betaReduceSemCfg = True
  , lowerCaseSymbolsCfg = True
  , sanitizeSymbolsCfg = True
  , existentializeBareNpcfg = True
  , requireClosedRootSemCfg = False
  }

data SemEnv = SemEnv
  { nextFreshVarSEV :: !Int32
  , coindexedGapVarsSEV :: !(Map Int32 Text)
  }
  deriving (Eq, Show)

defaultSemEnv :: SemEnv
defaultSemEnv = SemEnv
  { nextFreshVarSEV = 0
  , coindexedGapVarsSEV = M.empty
  }

data DetKind
  = DefiniteDK
  | ExistentialDK
  | UniversalDK
  | BareDK
  deriving (Eq, Ord, Show)

data SemSeed
  = EntitySSD SemExpr
  | QuantSSD SemExpr
  | UnarySSD SemExpr
  | VerbSSD (Maybe Int) Text
  | PrepSSD Text
  | DetSSD DetKind
  | ClauseSSD SemExpr
  | NullSSD
  deriving (Eq, Show)

data SemErr
  = MissingSemanticsForNodeSE NodeId Cat
  | MissingLexicalSemSE TokId Cat Text
  | UnsupportedLeafCatSE NodeId Cat
  | UnsupportedBranchShapeSE (Maybe NodeId) Cat [Cat]
  | UnsupportedCombinationSE (Maybe NodeId) Cat Text
  | MissingOpenVariableSE (Maybe NodeId) Cat
  | MultipleOpenVariablesSE (Maybe NodeId) Cat [Text]
  | DanglingOpenVariablesSE Cat [Text]
  deriving (Eq, Show)

data OpenKind
  = GapOV
  | WhOV
  deriving (Eq, Ord, Show)

data OpenVar = OpenVar
  { nameOV :: !Text
  , kindOV :: !OpenKind
  }
  deriving (Eq, Ord, Show)

data SemVal
  = EntitySV SemExpr [OpenVar]
  | QuantSV SemExpr [OpenVar]
  | UnarySV SemExpr [OpenVar]
  | VerbSV (Maybe Int) Text [OpenVar]
  | PrepSV Text [OpenVar]
  | DetSV DetKind [OpenVar]
  | ClauseSV SemExpr [OpenVar]
  deriving (Eq, Show)

type SemM a = StateT SemEnv (Either SemErr) a

interpretTree :: SemCfg -> SynTree -> Either SemErr SemExpr
interpretTree cfg tree0 = fmap fst (interpretTreeWithEnv cfg defaultSemEnv tree0)

interpretTreeWithEnv :: SemCfg -> SemEnv -> SynTree -> Either SemErr (SemExpr, SemEnv)
interpretTreeWithEnv cfg env0 tree0 =
  runStateT
    (do
      maybeVal0 <- interpretNode cfg tree0
      val0 <- case maybeVal0 of
        Just val1 -> pure val1
        Nothing -> liftEither $ Left (MissingSemanticsForNodeSE (uidSyn tree0) (catSyn tree0))
      finalizeSemVal cfg (catSyn tree0) val0)
    env0

interpretLeaf :: SemCfg -> Cat -> Token -> FeatMap -> Maybe SemExpr
interpretLeaf cfg cat0 tok0 feats0 = inferLeafSeed cfg cat0 tok0 feats0 >>= seedToExpr

composeBranch :: SemCfg -> Cat -> [SynTree] -> Either SemErr SemExpr
composeBranch cfg cat0 children0 =
  fmap fst $
    runStateT
      (do
        childVals0 <- traverse (interpretNode cfg) children0
        val0 <- composeBranchVal cfg Nothing cat0 children0 childVals0
        finalizeSemVal cfg cat0 val0)
      defaultSemEnv

interpretNode :: SemCfg -> SynTree -> SemM (Maybe SemVal)
interpretNode cfg tree0 =
  case tree0 of
    LeafST {} -> interpretLeafNode cfg tree0
    GapST {} -> Just <$> interpretGapNode tree0
    BranchST {} -> interpretBranchNode cfg tree0

interpretLeafNode :: SemCfg -> SynTree -> SemM (Maybe SemVal)
interpretLeafNode cfg tree0 =
  case tree0 of
    LeafST {} ->
      let
        lexical0 = inferLeafVal cfg tree0.catLSN tree0.tokLSN tree0.featsLSN
        stored0 = tree0.semLSN >>= wrapStoredLeafSem tree0.catLSN tree0.featsLSN tree0.tokLSN
        chosen0 =
          if cfg.preferStoredLeafSemCfg
            then stored0 <|> lexical0
            else lexical0 <|> stored0
      in
      case chosen0 of
        Just val0 -> pure (Just val0)
        Nothing
          | isSemanticallyEmptyLeaf tree0 -> pure Nothing
          | otherwise -> liftEither $ Left (MissingLexicalSemSE tree0.tokLSN.uidTK tree0.catLSN tree0.tokLSN.formTK)
    _ -> pure Nothing

interpretGapNode :: SynTree -> SemM SemVal
interpretGapNode tree0 =
  case tree0 of
    GapST {} -> do
      var0 <- gapVarText tree0
      let
        openKind0 =
          if tree0.catGSN == WhNP || featTruthy WhFK tree0.featsGSN
            then WhOV
            else GapOV
        opens0 = [OpenVar var0 openKind0]
      pure $
        case tree0.gapGSN of
          TraceClause -> ClauseSV (VarSE var0) opens0
          _ -> EntitySV (VarSE var0) opens0
    _ -> liftEither $ Left (UnsupportedLeafCatSE (uidSyn tree0) (catSyn tree0))

interpretBranchNode :: SemCfg -> SynTree -> SemM (Maybe SemVal)
interpretBranchNode cfg tree0 =
  case tree0 of
    BranchST {} -> do
      childVals0 <- traverse (interpretNode cfg) tree0.childrenBSN
      result0 <- trySemM (composeBranchVal cfg (Just tree0.uidBSN) tree0.catBSN tree0.childrenBSN childVals0)
      case result0 of
        Right val0 -> pure (Just val0)
        Left err0 ->
          case tree0.semBSN >>= wrapStoredBranchSem tree0.catBSN of
            Just val1 | cfg.allowStoredBranchSemFallbackCfg -> pure (Just val1)
            _ -> liftEither (Left err0)
    _ -> pure Nothing

composeBranchVal :: SemCfg -> Maybe NodeId -> Cat -> [SynTree] -> [Maybe SemVal] -> SemM SemVal
composeBranchVal cfg uidNode0 cat0 children0 childVals0 = do
  let
    kept0 = [(child0, val0) | (child0, val0) <- zip children0 childVals0, catSyn child0 /= PunctCat]
    children1 = map fst kept0
    childVals1 = map snd kept0
    childCats1 = map catSyn children1

  case (cat0, childCats1) of
    (RootCat, [_]) -> requireValAt uidNode0 cat0 0 children1 childVals1

    (CP, [WhNP, C, S]) -> do
      wh0 <- optionalValAt 0 childVals1
      clause0 <- requireValAt uidNode0 cat0 2 children1 childVals1
      makeQuestionClause uidNode0 wh0 clause0

    (CP, [WhNP, S]) -> do
      wh0 <- optionalValAt 0 childVals1
      clause0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      makeQuestionClause uidNode0 wh0 clause0

    (CP, [C, S]) -> requireValAt uidNode0 cat0 1 children1 childVals1
    (CP, [S]) -> requireValAt uidNode0 cat0 0 children1 childVals1

    (RelClause, [RelPro, S]) -> do
      clause0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      makeRelativePredicate uidNode0 clause0

    (RelClause, [RelPro, CP]) -> do
      clause0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      makeRelativePredicate uidNode0 clause0

    (RelClause, [S]) -> do
      clause0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      makeRelativePredicate uidNode0 clause0

    (RelClause, [CP]) -> do
      clause0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      makeRelativePredicate uidNode0 clause0

    (_, [_, Conj, _]) -> do
      left0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      right0 <- requireValAt uidNode0 cat0 2 children1 childVals1
      combineCoordVal uidNode0 cat0 left0 right0

    (S, [NP, VP]) -> do
      subj0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      pred0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineSentence uidNode0 subj0 pred0

    (S, [VP]) -> requireValAt uidNode0 cat0 0 children1 childVals1

    (VP, [V]) -> do
      head0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      combineVHead uidNode0 head0

    (VP, [V, NP]) -> do
      verb0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      obj0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineVerbObject uidNode0 verb0 obj0

    (VP, [V, WhNP]) -> do
      verb0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      obj0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineVerbObject uidNode0 verb0 obj0

    (VP, [VP, PP]) -> do
      head0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      mod0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineUnaryModifiers uidNode0 cat0 head0 mod0

    (PP, [P, NP]) -> do
      prep0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      obj0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combinePrepObject uidNode0 prep0 obj0

    (PP, [P, WhNP]) -> do
      prep0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      obj0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combinePrepObject uidNode0 prep0 obj0

    (NP, [Det, NBar]) -> do
      det0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      pred0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      applyDetToRestrictor uidNode0 det0 pred0

    (NP, [Det, NBar, RelClause]) -> do
      det0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      base0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      rel0 <- requireValAt uidNode0 cat0 2 children1 childVals1
      pred0 <- combineUnaryModifiers uidNode0 NBar base0 rel0
      applyDetToRestrictor uidNode0 det0 pred0

    (NP, [_]) -> do
      child0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      normalizeSingleNp cfg child0

    (NBar, [N]) -> requireValAt uidNode0 cat0 0 children1 childVals1

    (NBar, [AdjP, NBar]) -> do
      mod0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      head0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineUnaryModifiers uidNode0 cat0 head0 mod0

    (NBar, [NBar, PP]) -> do
      head0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      mod0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineUnaryModifiers uidNode0 cat0 head0 mod0

    (NBar, [NBar, RelClause]) -> do
      head0 <- requireValAt uidNode0 cat0 0 children1 childVals1
      mod0 <- requireValAt uidNode0 cat0 1 children1 childVals1
      combineUnaryModifiers uidNode0 cat0 head0 mod0

    (AdjP, [_]) -> requireValAt uidNode0 cat0 0 children1 childVals1
    (AdvP, [_]) -> requireValAt uidNode0 cat0 0 children1 childVals1

    _ ->
      case catMaybes childVals1 of
        [only0]
          | cat0 == NP -> normalizeSingleNp cfg only0
          | otherwise -> pure only0
        _ -> liftEither $ Left (UnsupportedBranchShapeSE uidNode0 cat0 childCats1)

normalizeSingleNp :: SemCfg -> SemVal -> SemM SemVal
normalizeSingleNp cfg val0 =
  case val0 of
    UnarySV pred0 opens0
      | cfg.existentializeBareNpcfg -> do
          quant0 <- buildQuantExpr BareDK pred0
          pure (QuantSV quant0 opens0)
      | otherwise -> pure val0
    _ -> pure val0

combineSentence :: Maybe NodeId -> SemVal -> SemVal -> SemM SemVal
combineSentence uidNode0 subj0 pred0 =
  case (subj0, pred0) of
    (EntitySV entity0 opensL0, UnarySV pred1 opensR0) ->
      pure $ ClauseSV (AppSE pred1 entity0) (mergeOpenVars (opensL0 <> opensR0))
    (QuantSV quant0 opensL0, UnarySV pred1 opensR0) ->
      pure $ ClauseSV (AppSE quant0 pred1) (mergeOpenVars (opensL0 <> opensR0))
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 S ("cannot compose sentence from " <> describeSemVal subj0 <> " and " <> describeSemVal pred0))

combineVHead :: Maybe NodeId -> SemVal -> SemM SemVal
combineVHead uidNode0 val0 =
  case val0 of
    UnarySV {} -> pure val0
    VerbSV arity0 sym0 opens0
      | arity0 == Just 2 ->
          liftEither $
            Left (UnsupportedCombinationSE uidNode0 VP ("transitive verb without complement: " <> sym0))
      | otherwise -> do
          subj0 <- freshVar "x"
          pure $ UnarySV (LamSE subj0 (PredSE sym0 [VarSE subj0])) opens0
    _ ->
      liftEither $
        Left (UnsupportedCombinationSE uidNode0 VP ("cannot treat as verbal head: " <> describeSemVal val0))

combineVerbObject :: Maybe NodeId -> SemVal -> SemVal -> SemM SemVal
combineVerbObject uidNode0 verb0 obj0 =
  case (verb0, obj0) of
    (VerbSV _ sym0 opensL0, EntitySV entity0 opensR0) -> do
      subj0 <- freshVar "x"
      pure $ UnarySV (LamSE subj0 (PredSE sym0 [VarSE subj0, entity0])) (mergeOpenVars (opensL0 <> opensR0))
    (VerbSV _ sym0 opensL0, QuantSV quant0 opensR0) -> do
      subj0 <- freshVar "x"
      objVar0 <- freshVar "y"
      let scope0 = LamSE objVar0 (PredSE sym0 [VarSE subj0, VarSE objVar0])
      pure $ UnarySV (LamSE subj0 (AppSE quant0 scope0)) (mergeOpenVars (opensL0 <> opensR0))
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 VP ("cannot compose verb phrase from " <> describeSemVal verb0 <> " and " <> describeSemVal obj0))

combinePrepObject :: Maybe NodeId -> SemVal -> SemVal -> SemM SemVal
combinePrepObject uidNode0 prep0 obj0 =
  case (prep0, obj0) of
    (PrepSV sym0 opensL0, EntitySV entity0 opensR0) -> do
      head0 <- freshVar "x"
      pure $ UnarySV (LamSE head0 (PredSE sym0 [VarSE head0, entity0])) (mergeOpenVars (opensL0 <> opensR0))
    (PrepSV sym0 opensL0, QuantSV quant0 opensR0) -> do
      head0 <- freshVar "x"
      objVar0 <- freshVar "y"
      let scope0 = LamSE objVar0 (PredSE sym0 [VarSE head0, VarSE objVar0])
      pure $ UnarySV (LamSE head0 (AppSE quant0 scope0)) (mergeOpenVars (opensL0 <> opensR0))
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 PP ("cannot compose prepositional phrase from " <> describeSemVal prep0 <> " and " <> describeSemVal obj0))

combineUnaryModifiers :: Maybe NodeId -> Cat -> SemVal -> SemVal -> SemM SemVal
combineUnaryModifiers uidNode0 cat0 head0 mod0 =
  case (head0, mod0) of
    (UnarySV headExpr0 opensL0, UnarySV modExpr0 opensR0) -> do
      var0 <- freshVar "x"
      let body0 = AndSE (AppSE headExpr0 (VarSE var0)) (AppSE modExpr0 (VarSE var0))
      pure $ UnarySV (LamSE var0 body0) (mergeOpenVars (opensL0 <> opensR0))
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 cat0 ("cannot combine unary modifiers from " <> describeSemVal head0 <> " and " <> describeSemVal mod0))

applyDetToRestrictor :: Maybe NodeId -> SemVal -> SemVal -> SemM SemVal
applyDetToRestrictor uidNode0 det0 pred0 =
  case (det0, pred0) of
    (DetSV kind0 opensL0, UnarySV predExpr0 opensR0) -> do
      quant0 <- buildQuantExpr kind0 predExpr0
      pure $ QuantSV quant0 (mergeOpenVars (opensL0 <> opensR0))
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 NP ("cannot apply determiner " <> describeSemVal det0 <> " to " <> describeSemVal pred0))

makeRelativePredicate :: Maybe NodeId -> SemVal -> SemM SemVal
makeRelativePredicate uidNode0 clause0 =
  case clause0 of
    UnarySV {} -> pure clause0
    ClauseSV expr0 opens0 -> do
      open0 <- chooseSingleOpen uidNode0 RelClause opens0
      pure $ UnarySV (LamSE open0.nameOV expr0) (removeOpenVar open0.nameOV opens0)
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 RelClause ("cannot build relative clause semantics from " <> describeSemVal clause0))

makeQuestionClause :: Maybe NodeId -> Maybe SemVal -> SemVal -> SemM SemVal
makeQuestionClause uidNode0 wh0 clause0 =
  case clause0 of
    ClauseSV expr0 opens0 -> do
      var0 <- chooseQuestionVar uidNode0 opens0 wh0
      pure $ ClauseSV (QuestionSE var0 expr0) (removeOpenVar var0 opens0)
    UnarySV pred0 opens0 -> do
      var0 <- chooseQuestionVar uidNode0 opens0 wh0
      pure $ ClauseSV (QuestionSE var0 (AppSE pred0 (VarSE var0))) (removeOpenVar var0 opens0)
    _ ->
      liftEither $
        Left
          (UnsupportedCombinationSE uidNode0 CP ("cannot build question semantics from " <> describeSemVal clause0))

combineCoordVal :: Maybe NodeId -> Cat -> SemVal -> SemVal -> SemM SemVal
combineCoordVal uidNode0 cat0 left0 right0 =
  case (left0, right0) of
    (ClauseSV leftExpr0 opensL0, ClauseSV rightExpr0 opensR0) ->
      pure $ ClauseSV (AndSE leftExpr0 rightExpr0) (mergeOpenVars (opensL0 <> opensR0))
    (UnarySV leftExpr0 opensL0, UnarySV rightExpr0 opensR0) -> do
      var0 <- freshVar "x"
      let body0 = AndSE (AppSE leftExpr0 (VarSE var0)) (AppSE rightExpr0 (VarSE var0))
      pure $ UnarySV (LamSE var0 body0) (mergeOpenVars (opensL0 <> opensR0))
    _ -> do
      leftQ0 <- liftToQuant uidNode0 cat0 left0
      rightQ0 <- liftToQuant uidNode0 cat0 right0
      case (leftQ0, rightQ0) of
        (QuantSV leftExpr0 opensL0, QuantSV rightExpr0 opensR0) -> do
          pred0 <- freshVar "P"
          pure $
            QuantSV
              (LamSE pred0 (AndSE (AppSE leftExpr0 (VarSE pred0)) (AppSE rightExpr0 (VarSE pred0))))
              (mergeOpenVars (opensL0 <> opensR0))
        _ ->
          liftEither $
            Left
              (UnsupportedCombinationSE uidNode0 cat0 ("cannot coordinate " <> describeSemVal left0 <> " and " <> describeSemVal right0))

liftToQuant :: Maybe NodeId -> Cat -> SemVal -> SemM SemVal
liftToQuant _uidNode0 _cat0 val0 =
  case val0 of
    QuantSV {} -> pure val0
    EntitySV entity0 opens0 -> do
      pred0 <- freshVar "P"
      pure $ QuantSV (LamSE pred0 (AppSE (VarSE pred0) entity0)) opens0
    _ ->
      pure val0

requireValAt :: Maybe NodeId -> Cat -> Int -> [SynTree] -> [Maybe SemVal] -> SemM SemVal
requireValAt uidNode0 cat0 ix0 children0 childVals0 =
  case safeIndex ix0 (zip children0 childVals0) of
    Just (child0, Just val0) -> pure val0
    Just (child0, Nothing) -> liftEither $ Left (MissingSemanticsForNodeSE (uidSyn child0) (catSyn child0))
    Nothing -> liftEither $ Left (UnsupportedBranchShapeSE uidNode0 cat0 (map catSyn children0))

optionalValAt :: Int -> [Maybe SemVal] -> SemM (Maybe SemVal)
optionalValAt ix0 childVals0 =
  case safeIndex ix0 childVals0 of
    Just val0 -> pure val0
    Nothing -> pure Nothing

finalizeSemVal :: SemCfg -> Cat -> SemVal -> SemM SemExpr
finalizeSemVal cfg cat0 val0 = do
  let
    opens0 = mergeOpenVars (openVarsSemVal val0)
    expr0 = semValToExpr val0
    expr1 = if cfg.betaReduceSemCfg then simplifySemExpr expr0 else expr0
  if cfg.requireClosedRootSemCfg && cat0 `elem` [RootCat, S, CP] && not (null opens0)
    then liftEither $ Left (DanglingOpenVariablesSE cat0 (map (.nameOV) opens0))
    else pure expr1

inferLeafVal :: SemCfg -> Cat -> Token -> FeatMap -> Maybe SemVal
inferLeafVal cfg cat0 tok0 feats0
  | isWhCategoryOrToken cat0 tok0 feats0 =
      let var0 = whVarText tok0
      in Just (EntitySV (VarSE var0) [OpenVar var0 WhOV])
  | otherwise =
      inferLeafSeed cfg cat0 tok0 feats0 >>= seedToSemVal

inferLeafSeed :: SemCfg -> Cat -> Token -> FeatMap -> Maybe SemSeed
inferLeafSeed cfg cat0 tok0 feats0 =
  let
    sym0 = normalizedSymbol cfg (preferredLexeme tok0)
  in
  case cat0 of
    ProperN -> Just (EntitySSD (ConstSE sym0))
    NP
      | tok0.posTK `elem` [ProperPos, PronPos] -> Just (EntitySSD (ConstSE sym0))
      | tok0.posTK == NounPos -> Just (UnarySSD (lexicalUnaryExpr sym0))
      | otherwise -> Nothing
    N -> Just (UnarySSD (lexicalUnaryExpr sym0))
    NBar -> Just (UnarySSD (lexicalUnaryExpr sym0))
    AdjP -> Just (UnarySSD (lexicalUnaryExpr sym0))
    AdvP -> Just (UnarySSD (lexicalUnaryExpr sym0))
    V
      | tok0.posTK `elem` [AuxPos, ModalPos] -> Just NullSSD
      | otherwise -> Just (VerbSSD (lookupSubcatArity feats0) sym0)
    P -> Just (PrepSSD sym0)
    Det -> Just (DetSSD (detKindFromToken tok0 feats0))
    WhNP -> Just (EntitySSD (VarSE (whVarText tok0)))
    RelPro -> Just NullSSD
    Conj -> Just NullSSD
    C -> Just NullSSD
    PunctCat -> Just NullSSD
    EmptyCat -> Just NullSSD
    _ -> Nothing

seedToSemVal :: SemSeed -> Maybe SemVal
seedToSemVal seed0 =
  case seed0 of
    EntitySSD expr0 -> Just (EntitySV expr0 [])
    QuantSSD expr0 -> Just (QuantSV expr0 [])
    UnarySSD expr0 -> Just (UnarySV expr0 [])
    VerbSSD arity0 sym0 -> Just (VerbSV arity0 sym0 [])
    PrepSSD sym0 -> Just (PrepSV sym0 [])
    DetSSD kind0 -> Just (DetSV kind0 [])
    ClauseSSD expr0 -> Just (ClauseSV expr0 [])
    NullSSD -> Nothing

seedToExpr :: SemSeed -> Maybe SemExpr
seedToExpr seed0 =
  case seed0 of
    EntitySSD expr0 -> Just expr0
    QuantSSD expr0 -> Just expr0
    UnarySSD expr0 -> Just expr0
    VerbSSD arity0 sym0 ->
      Just $
        case arity0 of
          Just 1 -> lexicalUnaryExpr sym0
          _ -> lexicalBinaryExpr sym0
    PrepSSD sym0 -> Just (lexicalBinaryExpr sym0)
    DetSSD kind0 -> Just (detLexExpr kind0)
    ClauseSSD expr0 -> Just expr0
    NullSSD -> Nothing

wrapStoredLeafSem :: Cat -> FeatMap -> Token -> SemExpr -> Maybe SemVal
wrapStoredLeafSem cat0 feats0 tok0 expr0 =
  case cat0 of
    ProperN -> Just (EntitySV expr0 [])
    WhNP -> Just (EntitySV expr0 [])
    NP
      | tok0.posTK `elem` [ProperPos, PronPos] -> Just (EntitySV expr0 [])
      | otherwise -> Just (QuantSV expr0 [])
    N -> Just (UnarySV expr0 [])
    NBar -> Just (UnarySV expr0 [])
    AdjP -> Just (UnarySV expr0 [])
    AdvP -> Just (UnarySV expr0 [])
    V
      | lookupSubcatArity feats0 == Just 1 -> Just (UnarySV expr0 [])
      | otherwise -> Nothing
    VP -> Just (UnarySV expr0 [])
    PP -> Just (UnarySV expr0 [])
    S -> Just (ClauseSV expr0 [])
    CP -> Just (ClauseSV expr0 [])
    RelClause -> Just (UnarySV expr0 [])
    _ -> Nothing

wrapStoredBranchSem :: Cat -> SemExpr -> Maybe SemVal
wrapStoredBranchSem cat0 expr0 =
  case cat0 of
    RootCat -> Just (ClauseSV expr0 [])
    S -> Just (ClauseSV expr0 [])
    CP -> Just (ClauseSV expr0 [])
    NP -> Just (QuantSV expr0 [])
    NBar -> Just (UnarySV expr0 [])
    VP -> Just (UnarySV expr0 [])
    PP -> Just (UnarySV expr0 [])
    AdjP -> Just (UnarySV expr0 [])
    AdvP -> Just (UnarySV expr0 [])
    RelClause -> Just (UnarySV expr0 [])
    _ -> Nothing

buildQuantExpr :: DetKind -> SemExpr -> SemM SemExpr
buildQuantExpr kind0 restrictor0 = do
  scopeVar0 <- freshVar "Q"
  xVar0 <- freshVar "x"
  let
    restrict0 = AppSE restrictor0 (VarSE xVar0)
    scope0 = AppSE (VarSE scopeVar0) (VarSE xVar0)
  pure $
    case kind0 of
      DefiniteDK -> LamSE scopeVar0 (AppSE (VarSE scopeVar0) (DefiniteSE xVar0 restrict0))
      UniversalDK -> LamSE scopeVar0 (ForallSE xVar0 (ImplSE restrict0 scope0))
      ExistentialDK -> LamSE scopeVar0 (ExistsSE xVar0 (AndSE restrict0 scope0))
      BareDK -> LamSE scopeVar0 (ExistsSE xVar0 (AndSE restrict0 scope0))

detLexExpr :: DetKind -> SemExpr
detLexExpr kind0 =
  let
    pVar0 = "P"
    qVar0 = "Q"
    xVar0 = "x"
    restrict0 = AppSE (VarSE pVar0) (VarSE xVar0)
    scope0 = AppSE (VarSE qVar0) (VarSE xVar0)
  in
  case kind0 of
    DefiniteDK -> LamSE pVar0 (LamSE qVar0 (AppSE (VarSE qVar0) (DefiniteSE xVar0 restrict0)))
    UniversalDK -> LamSE pVar0 (LamSE qVar0 (ForallSE xVar0 (ImplSE restrict0 scope0)))
    ExistentialDK -> LamSE pVar0 (LamSE qVar0 (ExistsSE xVar0 (AndSE restrict0 scope0)))
    BareDK -> LamSE pVar0 (LamSE qVar0 (ExistsSE xVar0 (AndSE restrict0 scope0)))

lexicalUnaryExpr :: Text -> SemExpr
lexicalUnaryExpr sym0 = LamSE "x" (PredSE sym0 [VarSE "x"])

lexicalBinaryExpr :: Text -> SemExpr
lexicalBinaryExpr sym0 = LamSE "y" (LamSE "x" (PredSE sym0 [VarSE "x", VarSE "y"]))

chooseQuestionVar :: Maybe NodeId -> [OpenVar] -> Maybe SemVal -> SemM Text
chooseQuestionVar uidNode0 clauseOpens0 wh0 =
  case mergeOpenVars clauseOpens0 of
    [open0] -> pure open0.nameOV
    [] ->
      case maybe [] openVarsSemVal wh0 of
        [open0] -> pure open0.nameOV
        [] -> liftEither $ Left (MissingOpenVariableSE uidNode0 CP)
        opens1 -> liftEither $ Left (MultipleOpenVariablesSE uidNode0 CP (map (.nameOV) opens1))
    opens1 -> liftEither $ Left (MultipleOpenVariablesSE uidNode0 CP (map (.nameOV) opens1))

chooseSingleOpen :: Maybe NodeId -> Cat -> [OpenVar] -> SemM OpenVar
chooseSingleOpen uidNode0 cat0 opens0 =
  case mergeOpenVars opens0 of
    [open0] -> pure open0
    [] -> liftEither $ Left (MissingOpenVariableSE uidNode0 cat0)
    many0 -> liftEither $ Left (MultipleOpenVariablesSE uidNode0 cat0 (map (.nameOV) many0))

openVarsSemVal :: SemVal -> [OpenVar]
openVarsSemVal val0 =
  case val0 of
    EntitySV _ opens0 -> opens0
    QuantSV _ opens0 -> opens0
    UnarySV _ opens0 -> opens0
    VerbSV _ _ opens0 -> opens0
    PrepSV _ opens0 -> opens0
    DetSV _ opens0 -> opens0
    ClauseSV _ opens0 -> opens0

semValToExpr :: SemVal -> SemExpr
semValToExpr val0 =
  case val0 of
    EntitySV expr0 _ -> expr0
    QuantSV expr0 _ -> expr0
    UnarySV expr0 _ -> expr0
    VerbSV arity0 sym0 _ ->
      case arity0 of
        Just 1 -> lexicalUnaryExpr sym0
        _ -> lexicalBinaryExpr sym0
    PrepSV sym0 _ -> lexicalBinaryExpr sym0
    DetSV kind0 _ -> detLexExpr kind0
    ClauseSV expr0 _ -> expr0

describeSemVal :: SemVal -> Text
describeSemVal val0 =
  case val0 of
    EntitySV {} -> "entity"
    QuantSV {} -> "quantifier"
    UnarySV {} -> "unary predicate"
    VerbSV {} -> "verb"
    PrepSV {} -> "preposition"
    DetSV {} -> "determiner"
    ClauseSV {} -> "clause"

mergeOpenVars :: [OpenVar] -> [OpenVar]
mergeOpenVars opens0 =
  M.elems $
    foldl'
      (\acc0 open0 -> M.insertWith preferWhOpen open0.nameOV open0 acc0)
      M.empty
      opens0

preferWhOpen :: OpenVar -> OpenVar -> OpenVar
preferWhOpen new0 old0
  | new0.kindOV == WhOV = new0
  | old0.kindOV == WhOV = old0
  | otherwise = old0

removeOpenVar :: Text -> [OpenVar] -> [OpenVar]
removeOpenVar name0 = filter (\open0 -> open0.nameOV /= name0)

trySemM :: SemM a -> SemM (Either SemErr a)
trySemM action0 = do
  env0 <- get
  case runStateT action0 env0 of
    Left err0 -> pure (Left err0)
    Right (val0, env1) -> put env1 >> pure (Right val0)

freshVar :: Text -> SemM Text
freshVar prefix0 = do
  env0 <- get
  let n0 = env0.nextFreshVarSEV
  put env0 { nextFreshVarSEV = n0 + 1 }
  pure (prefix0 <> "_" <> T.pack (show n0))

gapVarText :: SynTree -> SemM Text
gapVarText tree0 =
  case tree0 of
    GapST {} ->
      case tree0.coindexGSN of
        Just ix0 -> do
          env0 <- get
          case M.lookup ix0 env0.coindexedGapVarsSEV of
            Just var0 -> pure var0
            Nothing -> do
              var0 <- freshVar "g"
              put env0 { coindexedGapVarsSEV = M.insert ix0 var0 env0.coindexedGapVarsSEV }
              pure var0
        Nothing -> freshVar "g"
    _ -> freshVar "g"

preferredLexeme :: Token -> Text
preferredLexeme tok0
  | T.null tok0.lemmaTK = tok0.formTK
  | otherwise = tok0.lemmaTK

normalizedSymbol :: SemCfg -> Text -> Text
normalizedSymbol cfg txt0 =
  let
    base0 = if T.null txt0 then "unknown" else txt0
    lower0 = if cfg.lowerCaseSymbolsCfg then T.toLower base0 else base0
    clean0 =
      if cfg.sanitizeSymbolsCfg
        then sanitizeSymbolText lower0
        else lower0
  in
  if T.null clean0 then "unknown" else clean0

sanitizeSymbolText :: Text -> Text
sanitizeSymbolText txt0 =
  let
    mapped0 = T.map (\ch0 -> if isAlphaNum ch0 then ch0 else '_') txt0
    stripped0 = T.dropAround (== '_') mapped0
  in
  if T.null stripped0 then "unknown" else stripped0

whVarText :: Token -> Text
whVarText tok0 =
  case tok0.uidTK of
    TokId n0 -> "wh_" <> T.pack (show n0)

detKindFromToken :: Token -> FeatMap -> DetKind
detKindFromToken tok0 feats0 =
  let
    lex0 = T.toLower (preferredLexeme tok0)
  in
  case M.lookup QuantFK feats0 of
    Just (AtomF "forall") -> UniversalDK
    Just (AtomF "universal") -> UniversalDK
    Just (AtomF "exists") -> ExistentialDK
    Just (AtomF "existential") -> ExistentialDK
    _ ->
      case M.lookup DefiniteFK feats0 of
        Just (BoolF True) -> DefiniteDK
        Just (AtomF "true") -> DefiniteDK
        _
          | lex0 `elem` ["every", "each", "all"] -> UniversalDK
          | lex0 `elem` ["a", "an", "some"] -> ExistentialDK
          | lex0 `elem` ["the", "this", "that", "these", "those"] -> DefiniteDK
          | otherwise -> BareDK

lookupSubcatArity :: FeatMap -> Maybe Int
lookupSubcatArity feats0 =
  case M.lookup SubcatFK feats0 of
    Just (ListF xs0) -> Just (if null xs0 then 1 else 2)
    Just (AtomF txt0)
      | txt0 == "[]" -> Just 1
      | otherwise -> Just 2
    _ -> Nothing

isWhCategoryOrToken :: Cat -> Token -> FeatMap -> Bool
isWhCategoryOrToken cat0 tok0 feats0 =
  cat0 == WhNP || featTruthy WhFK feats0 || T.toLower (preferredLexeme tok0) `elem` ["what", "who", "whom", "which"]

isSemanticallyEmptyLeaf :: SynTree -> Bool
isSemanticallyEmptyLeaf tree0 =
  case tree0 of
    LeafST {} ->
      tree0.catLSN `elem` [C, Conj, PunctCat, RelPro, EmptyCat]
        || tree0.tokLSN.posTK `elem` [PunctPos]
        || (tree0.catLSN == V && tree0.tokLSN.posTK `elem` [AuxPos, ModalPos])
    _ -> False

featTruthy :: FeatKey -> FeatMap -> Bool
featTruthy key0 feats0 =
  case M.lookup key0 feats0 of
    Just (BoolF True) -> True
    Just (AtomF "true") -> True
    Just (AtomF "+") -> True
    _ -> False

catSyn :: SynTree -> Cat
catSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.catLSN
    GapST {} -> tree0.catGSN
    BranchST {} -> tree0.catBSN

uidSyn :: SynTree -> NodeId
uidSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.uidLSN
    GapST {} -> tree0.uidGSN
    BranchST {} -> tree0.uidBSN

safeIndex :: Int -> [a] -> Maybe a
safeIndex ix0 xs0
  | ix0 < 0 = Nothing
  | otherwise =
      case drop ix0 xs0 of
        x0 : _ -> Just x0
        [] -> Nothing

liftEither :: Either e a -> StateT s (Either e) a
liftEither either0 =
  case either0 of
    Left err0 -> StateT (\_ -> Left err0)
    Right val0 -> pure val0

betaReduceSem :: SemExpr -> SemExpr
betaReduceSem = simplifySemExpr

simplifySemExpr :: SemExpr -> SemExpr
simplifySemExpr expr0 =
  let expr1 = simplifyStep expr0
  in if expr1 == expr0 then expr0 else simplifySemExpr expr1

simplifyStep :: SemExpr -> SemExpr
simplifyStep expr0 =
  case expr0 of
    VarSE {} -> expr0
    ConstSE {} -> expr0
    PredSE name0 args0 -> PredSE name0 (map simplifyStep args0)
    AppSE fun0 arg0 ->
      let
        fun1 = simplifyStep fun0
        arg1 = simplifyStep arg0
      in
      case fun1 of
        LamSE var0 body0 -> simplifyStep (substSem var0 arg1 body0)
        _ -> AppSE fun1 arg1
    LamSE var0 body0 -> LamSE var0 (simplifyStep body0)
    AndSE left0 right0 -> AndSE (simplifyStep left0) (simplifyStep right0)
    OrSE left0 right0 -> OrSE (simplifyStep left0) (simplifyStep right0)
    NotSE inner0 -> NotSE (simplifyStep inner0)
    ImplSE left0 right0 -> ImplSE (simplifyStep left0) (simplifyStep right0)
    ForallSE var0 body0 -> ForallSE var0 (simplifyStep body0)
    ExistsSE var0 body0 -> ExistsSE var0 (simplifyStep body0)
    DefiniteSE var0 body0 -> DefiniteSE var0 (simplifyStep body0)
    QuestionSE var0 body0 -> QuestionSE var0 (simplifyStep body0)

substSem :: Text -> SemExpr -> SemExpr -> SemExpr
substSem var0 repl0 expr0 =
  case expr0 of
    VarSE var1
      | var1 == var0 -> repl0
      | otherwise -> expr0
    ConstSE {} -> expr0
    PredSE name0 args0 -> PredSE name0 (map (substSem var0 repl0) args0)
    AppSE fun0 arg0 -> AppSE (substSem var0 repl0 fun0) (substSem var0 repl0 arg0)
    LamSE bound0 body0 -> substBinder LamSE bound0 body0
    AndSE left0 right0 -> AndSE (substSem var0 repl0 left0) (substSem var0 repl0 right0)
    OrSE left0 right0 -> OrSE (substSem var0 repl0 left0) (substSem var0 repl0 right0)
    NotSE inner0 -> NotSE (substSem var0 repl0 inner0)
    ImplSE left0 right0 -> ImplSE (substSem var0 repl0 left0) (substSem var0 repl0 right0)
    ForallSE bound0 body0 -> substBinder ForallSE bound0 body0
    ExistsSE bound0 body0 -> substBinder ExistsSE bound0 body0
    DefiniteSE bound0 body0 -> substBinder DefiniteSE bound0 body0
    QuestionSE bound0 body0 -> substBinder QuestionSE bound0 body0
  where
    replFv0 = freeVarsSem repl0

    substBinder mk0 bound0 body0
      | bound0 == var0 = mk0 bound0 body0
      | bound0 `S.member` replFv0 =
          let
            avoid0 = freeVarsSem body0 <> replFv0 <> S.singleton var0
            fresh0 = freshLike bound0 avoid0
            renamed0 = substSem bound0 (VarSE fresh0) body0
          in
          mk0 fresh0 (substSem var0 repl0 renamed0)
      | otherwise =
          mk0 bound0 (substSem var0 repl0 body0)

freeVarsSem :: SemExpr -> Set Text
freeVarsSem expr0 =
  case expr0 of
    VarSE var0 -> S.singleton var0
    ConstSE {} -> S.empty
    PredSE _ args0 -> S.unions (map freeVarsSem args0)
    AppSE fun0 arg0 -> freeVarsSem fun0 <> freeVarsSem arg0
    LamSE var0 body0 -> S.delete var0 (freeVarsSem body0)
    AndSE left0 right0 -> freeVarsSem left0 <> freeVarsSem right0
    OrSE left0 right0 -> freeVarsSem left0 <> freeVarsSem right0
    NotSE inner0 -> freeVarsSem inner0
    ImplSE left0 right0 -> freeVarsSem left0 <> freeVarsSem right0
    ForallSE var0 body0 -> S.delete var0 (freeVarsSem body0)
    ExistsSE var0 body0 -> S.delete var0 (freeVarsSem body0)
    DefiniteSE var0 body0 -> S.delete var0 (freeVarsSem body0)
    QuestionSE var0 body0 -> S.delete var0 (freeVarsSem body0)

freshLike :: Text -> Set Text -> Text
freshLike base0 used0
  | base0 `S.notMember` used0 = base0
  | otherwise = go (0 :: Int)
  where
    go n0 =
      let cand0 = base0 <> "_" <> T.pack (show n0)
      in if cand0 `S.member` used0 then go (n0 + 1) else cand0
