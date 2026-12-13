{-# LANGUAGE DerivingStrategies #-}
module Syntax.Normalize
  ( NormalizeCfg(..)
  , defaultNormalizeCfg
  , NormalizeErr(..)
  , normalizeForest
  , normalizeWithAlts
  , normalizeTree
  , rebuildFromForest
  , collapseUnary
  , recomputeTree
  ) where

import Control.Applicative ((<|>))
import Control.Monad (when, unless)

import Data.Foldable (foldlM, traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import qualified Data.Set as S

import Syntax.Types


data NormalizeCfg = NormalizeCfg {
    collapseUnaryCfg :: !Bool
  , dropPunctLeafCfg :: !Bool
  , preserveSemCfg :: !Bool
  , strictHeadCheckCfg :: !Bool
  , rewriteCoordCfg :: !Bool
  }
  deriving stock (Eq, Show)


defaultNormalizeCfg :: NormalizeCfg
defaultNormalizeCfg = NormalizeCfg {
      collapseUnaryCfg = True
    , dropPunctLeafCfg = False
    , preserveSemCfg = True
    , strictHeadCheckCfg = True
    , rewriteCoordCfg = False
    }


data NormalizeErr =
    MissingPackedNodeNE NodeId
  | MissingAltChoiceNE NodeId
  | AltIndexOutOfRangeNE NodeId Int
  | EmptyChildrenNE NodeId
  | InvalidHeadIxNE NodeId Int
  | ChildlessBranchNE NodeId
  | CannotPropagateHeadNE NodeId
  | EmptySpanHullNE NodeId
  | HeadTokenOutsideSpanNE NodeId TokId Span Span
  deriving stock (Eq, Show)

type AltChooser = PackedNode -> Either NormalizeErr PackedAlt


normalizeForest :: NormalizeCfg -> PackedForest -> Either NormalizeErr SynTree
normalizeForest cfg forest = do
  tree0 <- rebuildFromForest forest.rootPF chooseFirstAlt forest
  normalizeTree cfg tree0

normalizeWithAlts :: NormalizeCfg -> AltChoiceMap -> PackedForest -> Either NormalizeErr SynTree
normalizeWithAlts cfg altChoices forest = do
  tree0 <- rebuildFromForest forest.rootPF (chooseAltFromMap altChoices) forest
  normalizeTree cfg tree0


normalizeTree :: NormalizeCfg -> SynTree -> Either NormalizeErr SynTree
normalizeTree cfg tree0 = do
  tree1 <- normalizeLocal cfg tree0
  let
    tree2 = if cfg.collapseUnaryCfg then collapseUnary tree1 else tree1
  tree3 <- recomputeTree cfg tree2
  tree4 <- if cfg.dropPunctLeafCfg then
        recomputeTree cfg (dropPunctLeaf tree3)
    else
      pure tree3
  finalizeTree cfg tree4


rebuildFromForest :: NodeId -> AltChooser -> PackedForest -> Either NormalizeErr SynTree
rebuildFromForest uidRoot chooseAlt forest = iterNode uidRoot
  where
  nodeMap :: Map NodeId PackedNode
  nodeMap = forest.nodesPF

  iterNode :: NodeId -> Either NormalizeErr SynTree
  iterNode uidNode0 = do
    packed0 <- maybe (Left (MissingPackedNodeNE uidNode0)) Right (M.lookup uidNode0 nodeMap)
    case packed0 of
      LeafPN {} -> pure $ LeafST {
                uidLSN = packed0.uidLPN
              , catLSN = packed0.catLPN
              , featsLSN = packed0.featsLPN
              , spanLSN = packed0.tokLPN.spanTK
              , headTokLSN = packed0.tokLPN.uidTK
              , semLSN = packed0.semLPN
              , tokLSN = packed0.tokLPN
              }
      BranchPN {} -> do
        alt0 <- chooseAlt packed0
        when (null alt0.childrenPA) $ Left (EmptyChildrenNE uidNode0)
        when (alt0.headChildIxPA < 0 || alt0.headChildIxPA >= length alt0.childrenPA) $
          Left (InvalidHeadIxNE uidNode0 alt0.headChildIxPA)
        children0 <- traverse iterNode alt0.childrenPA
        pure $ BranchST {
              uidBSN = packed0.uidBPN
            , catBSN = packed0.catBPN
            , featsBSN = packed0.featsBPN
            , spanBSN = packed0.spanBPN
            , headChildIxBSN = alt0.headChildIxPA
            , headTokBSN = TokId (-1)
            , semBSN = packed0.semBPN
            , childrenBSN = children0
            }


chooseFirstAlt :: AltChooser
chooseFirstAlt packed0 =
  case packed0 of
    LeafPN {} -> Left (MissingAltChoiceNE packed0.uidLPN)
    BranchPN {} ->
      case packed0.altsBPN of
        alt0 : _ -> Right alt0
        [] -> Left (MissingAltChoiceNE packed0.uidBPN)


chooseAltFromMap :: AltChoiceMap -> AltChooser
chooseAltFromMap altChoices packed0 =
  case packed0 of
    LeafPN {} -> Left (MissingAltChoiceNE packed0.uidLPN)
    BranchPN {} ->
      case M.lookup packed0.uidBPN altChoices of
        Nothing -> chooseFirstAlt packed0
        Just ix0
          | ix0 < 0 -> Left (AltIndexOutOfRangeNE packed0.uidBPN ix0)
          | otherwise ->
              case drop ix0 packed0.altsBPN of
                alt0 : _ -> Right alt0
                [] -> Left (AltIndexOutOfRangeNE packed0.uidBPN ix0)


normalizeLocal :: NormalizeCfg -> SynTree -> Either NormalizeErr SynTree
normalizeLocal cfg tree0 =
  case tree0 of
    LeafST {} -> pure tree0
    GapST {} -> pure tree0
    BranchST {} -> do
      children0 <- traverse (normalizeLocal cfg) tree0.childrenBSN
      let tree1 = tree0 { childrenBSN = children0 }
      pure $ if cfg.rewriteCoordCfg then
          rewriteCoord tree1
        else
          tree1

collapseUnary :: SynTree -> SynTree
collapseUnary tree0 =
  case tree0 of
    LeafST {} -> tree0
    GapST {} -> tree0
    BranchST {} ->
      let
        children0 = fmap collapseUnary tree0.childrenBSN
        tree1 = tree0 { childrenBSN = children0 }
      in
      case tree1.childrenBSN of
        [child0]
          | canCollapseUnary tree1 child0 -> mergeUnary tree1 child0
        _ -> tree1


canCollapseUnary :: SynTree -> SynTree -> Bool
canCollapseUnary parent0 child0 =
  case (parent0, child0) of
    (BranchST {}, BranchST {}) -> sameOrProjectiveCat parent0.catBSN child0.catBSN
    _ -> False


sameOrProjectiveCat :: Cat -> Cat -> Bool
sameOrProjectiveCat parentCat childCat =
  parentCat == childCat
    || (parentCat, childCat) `elem` [ (NP, NBar), (VP, V), (CP, S), (RelClause, S) ]


mergeUnary :: SynTree -> SynTree -> SynTree
mergeUnary parent0 child0 =
  case (parent0, child0) of
    (BranchST {}, BranchST {}) -> BranchST {
          uidBSN = parent0.uidBSN
        , catBSN = parent0.catBSN
        , featsBSN = mergeFeatMaps parent0.featsBSN child0.featsBSN
        , spanBSN = parent0.spanBSN
        , headChildIxBSN = child0.headChildIxBSN
        , headTokBSN = child0.headTokBSN
        , semBSN = parent0.semBSN <|> child0.semBSN
        , childrenBSN = child0.childrenBSN
        }
    _ -> parent0


recomputeTree :: NormalizeCfg -> SynTree -> Either NormalizeErr SynTree
recomputeTree cfg tree0 =
  case tree0 of
    LeafST {} -> pure $ tree0 { spanLSN = tree0.tokLSN.spanTK, headTokLSN = tree0.tokLSN.uidTK }
    GapST {} -> pure tree0
    BranchST {} -> do
      children0 <- traverse (recomputeTree cfg) tree0.childrenBSN
      when (null children0) $ Left (ChildlessBranchNE tree0.uidBSN)
      when (tree0.headChildIxBSN < 0 || tree0.headChildIxBSN >= length children0) $
        Left (InvalidHeadIxNE tree0.uidBSN tree0.headChildIxBSN)
      span0 <- spanFromChildren tree0.uidBSN children0
      headTok0 <- headTokFromChildren tree0.uidBSN tree0.headChildIxBSN children0
      let
        feats0 = propagateBranchFeats tree0.catBSN tree0.featsBSN tree0.headChildIxBSN children0
      pure $ tree0 {
            childrenBSN = children0
          , spanBSN = span0
          , headTokBSN = headTok0
          , featsBSN = feats0
          }


spanFromChildren :: NodeId -> [SynTree] -> Either NormalizeErr Span
spanFromChildren uidNode0 children0 =
  let
    spans0 = map spanSynNode (preferredSpanChildren children0)
  in
  maybe (Left (EmptySpanHullNE uidNode0)) Right (spanHull spans0)


preferredSpanChildren :: [SynTree] -> [SynTree]
preferredSpanChildren children0 =
  let
    nongap0 = filter (not . isGapSyn) children0
  in
  if null nongap0 then children0 else nongap0


headTokFromChildren :: NodeId -> Int -> [SynTree] -> Either NormalizeErr TokId
headTokFromChildren uidNode0 headIx0 children0 =
  case drop headIx0 children0 of
    child0 : _ ->
      case headTokSyn child0 of
        Just tokId0 -> Right tokId0
        Nothing -> Left (CannotPropagateHeadNE uidNode0)
    [] -> Left (InvalidHeadIxNE uidNode0 headIx0)


propagateBranchFeats :: Cat -> FeatMap -> Int -> [SynTree] -> FeatMap
propagateBranchFeats cat0 feats0 headIx0 children0 =
  case drop headIx0 children0 of
    child0 : _ ->
      let
        inherited0 = pickInheritedFeats cat0 (getFeatsNode child0)
      in
      mergeFeatMaps inherited0 feats0
    [] -> feats0


pickInheritedFeats :: Cat -> FeatMap -> FeatMap
pickInheritedFeats cat0 feats0 = M.restrictKeys feats0 (inheritedFeatKeys cat0)


inheritedFeatKeys :: Cat -> S.Set FeatKey
inheritedFeatKeys cat0 = S.fromList $
    case cat0 of
      S -> [FinFK, TenseFK, ClauseTypeFK]
      VP -> [FinFK, TenseFK, VoiceFK, SubcatFK]
      NP -> [NumberFK, PersonFK, CaseFK, DefiniteFK, WhFK]
      CP -> [FinFK, WhFK, ClauseTypeFK]
      RelClause -> [FinFK, WhFK, GapFK]
      _ -> []


mergeFeatMaps :: FeatMap -> FeatMap -> FeatMap
mergeFeatMaps inherited0 explicit0 = explicit0 `M.union` inherited0


dropPunctLeaf :: SynTree -> SynTree
dropPunctLeaf tree0 =
  case tree0 of
    LeafST {} -> tree0
    GapST {} -> tree0
    BranchST {} ->
      let
        children0 = fmap dropPunctLeaf tree0.childrenBSN
        kept0 = filter (not . isPunctOnly) children0
        finalChildren0 = if null kept0 then children0 else kept0
      in tree0 { childrenBSN = finalChildren0 }


isPunctOnly :: SynTree -> Bool
isPunctOnly tree0 =
  case tree0 of
    LeafST {} -> tree0.catLSN == PunctCat || tree0.tokLSN.posTK == PunctPos
    _ -> False


rewriteCoord :: SynTree -> SynTree
rewriteCoord = id


finalizeTree :: NormalizeCfg -> SynTree -> Either NormalizeErr SynTree
finalizeTree cfg tree0 = do
  checkBranchHeads tree0
  when cfg.strictHeadCheckCfg $ checkHeadInsideSpan tree0
  pure tree0


checkBranchHeads :: SynTree -> Either NormalizeErr ()
checkBranchHeads tree0 =
  case tree0 of
    LeafST {} -> pure ()
    GapST {} -> pure ()
    BranchST {} -> do
      when (null tree0.childrenBSN) $ Left (ChildlessBranchNE tree0.uidBSN)
      when (tree0.headChildIxBSN < 0 || tree0.headChildIxBSN >= length tree0.childrenBSN) $
        Left (InvalidHeadIxNE tree0.uidBSN tree0.headChildIxBSN)
      traverse_ checkBranchHeads tree0.childrenBSN


checkHeadInsideSpan :: SynTree -> Either NormalizeErr ()
checkHeadInsideSpan tree0 =
  case tree0 of
    LeafST {} -> pure ()
    GapST {} -> pure ()
    BranchST {} -> do
      case findLeafByTokId tree0.headTokBSN tree0 of
        Nothing -> Left (CannotPropagateHeadNE tree0.uidBSN)
        Just leaf0 ->
          let
            spanBranch0 = tree0.spanBSN
            spanLeaf0 = spanSynNode leaf0
          in
          unless (spanContains spanBranch0 spanLeaf0) $
            Left (HeadTokenOutsideSpanNE tree0.uidBSN tree0.headTokBSN spanBranch0 spanLeaf0)
      traverse_ checkHeadInsideSpan tree0.childrenBSN


findLeafByTokId :: TokId -> SynTree -> Maybe SynTree
findLeafByTokId tokId0 tree0 =
  case tree0 of
    leaf0@LeafST {} -> if leaf0.tokLSN.uidTK == tokId0 then
        Just leaf0
      else
        Nothing
    GapST {} -> Nothing
    BranchST {} -> firstJust (map (findLeafByTokId tokId0) tree0.childrenBSN)

firstJust :: [Maybe a] -> Maybe a
firstJust maybes0 =
  case catMaybes maybes0 of
    x0 : _ -> Just x0
    [] -> Nothing