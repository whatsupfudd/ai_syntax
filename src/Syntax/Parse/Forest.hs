{-# LANGUAGE DerivingStrategies #-}
module Syntax.Parse.Forest
  ( PackedLeafSeed(..)
  , PackedBranchSeed(..)
  , PackedLeafKey(..)
  , PackedBranchKey(..)
  , PackedAltKey(..)
  , AltChoice(..)
  , AmbiguityHotspot(..)
  , ForestStats(..)
  , ForestErr(..)
  , ForestBuilder(..)
  , emptyForestBuilder
  , initForestBuilder
  , builderNodeCount
  , builderAltCount
  , internLeaf
  , internBranchAlt
  , finalizeForest
  , validateForest
  , lookupNodePF
  , altsNodePF
  , choicesNodePF
  , childrenNodePF
  , childrenPackedNode
  , reachableNodeIds
  , reachableNodes
  , ambiguousNodes
  , forestStats
  , enumerateAltChoices
  , rootChoices
  , analysisCount
  , analysisCountBounded
  ) where

import Control.Monad (when)
import Data.Foldable (foldlM, traverse_)
import Data.Int (Int32)
import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)

import Syntax.Types

data PackedLeafSeed = PackedLeafSeed {
    catPLS :: Cat
  , featsPLS :: FeatMap
  , semPLS :: Maybe SemExpr
  , tokPLS :: Token
  }
  deriving stock (Eq, Ord, Show)

data PackedBranchSeed = PackedBranchSeed {
    catPBS :: Cat
  , featsPBS :: FeatMap
  , semPBS :: Maybe SemExpr
  , spanPBS :: Span
  , headChildIxPBS :: Int
  , childrenPBS :: [NodeId]
  }
  deriving stock (Eq, Ord, Show)

data PackedLeafKey = PackedLeafKey {
    catPLK :: Cat
  , featsPLK :: FeatMap
  , semPLK :: Maybe SemExpr
  , tokPLK :: Token
  }
  deriving stock (Eq, Ord, Show)

data PackedBranchKey = PackedBranchKey {
    catPBK :: Cat
  , featsPBK :: FeatMap
  , semPBK :: Maybe SemExpr
  , spanPBK :: Span
  }
  deriving stock (Eq, Ord, Show)

data PackedAltKey = PackedAltKey {
    headChildIxPAK :: Int
  , childrenPAK :: [NodeId]
  }
  deriving stock (Eq, Ord, Show)

data AltChoice = AltChoice {
    uidNodeAC :: NodeId
  , altIxAC :: Int
  , altAC :: PackedAlt
  }
  deriving stock (Eq, Ord, Show)

data AmbiguityHotspot = AmbiguityHotspot {
    uidNodeAHS :: NodeId
  , catAHS :: Cat
  , spanAHS :: Maybe Span
  , altCountAHS :: Int
  }
  deriving stock (Eq, Ord, Show)

data ForestStats = ForestStats {
    nodeCountFS :: Int
  , leafCountFS :: Int
  , branchCountFS :: Int
  , altCountFS :: Int
  , ambiguousNodeCountFS :: Int
  , maxAltCountFS :: Int
  }
  deriving stock (Eq, Ord, Show)

data ForestErr =
    RootNodeMissingFE NodeId
  | ReferencedNodeMissingFE NodeId
  | ChildNodeMissingFE NodeId NodeId
  | EmptyAlternativesFE NodeId
  | EmptyChildrenFE Cat Span
  | InvalidHeadChildIxFE Cat Span Int Int
  | CannotExtendLeafNodeFE NodeId
  | CycleDetectedFE NodeId NodeId
  | InvariantViolationFE Text
  deriving stock (Eq, Show)

data ForestBuilder = ForestBuilder {
    nextNodeIdFB :: NodeId
  , nextAltIdFB :: AltId
  , nodesFB :: Map NodeId PackedNode
  , leafIndexFB :: Map PackedLeafKey NodeId
  , branchIndexFB :: Map PackedBranchKey NodeId
  , altIndexFB :: Map NodeId (Map PackedAltKey AltId)
  }
  deriving stock (Eq, Show)

emptyForestBuilder :: ForestBuilder
emptyForestBuilder = ForestBuilder {
    nextNodeIdFB = NodeId 0
  , nextAltIdFB = AltId 0
  , nodesFB = M.empty
  , leafIndexFB = M.empty
  , branchIndexFB = M.empty
  , altIndexFB = M.empty
  }

initForestBuilder :: ForestBuilder
initForestBuilder = emptyForestBuilder

builderNodeCount :: ForestBuilder -> Int
builderNodeCount builder0 = M.size builder0.nodesFB

builderAltCount :: ForestBuilder -> Int
builderAltCount builder0 = sum (map altCountPackedNode (M.elems builder0.nodesFB))

internLeaf :: PackedLeafSeed -> ForestBuilder -> (NodeId, ForestBuilder)
internLeaf seed0 builder0 =
  let
    key0 = leafKeyFromSeed seed0
  in
  case M.lookup key0 builder0.leafIndexFB of
    Just uidNode0 -> (uidNode0, builder0)
    Nothing ->
      let
        (uidNode0, builder1) = freshNodeId builder0
        node0 = LeafPN {
            uidLPN = uidNode0
          , catLPN = seed0.catPLS
          , featsLPN = seed0.featsPLS
          , semLPN = seed0.semPLS
          , tokLPN = seed0.tokPLS
          }
        builder2 = builder1 {
            nodesFB = M.insert uidNode0 node0 builder1.nodesFB
          , leafIndexFB = M.insert key0 uidNode0 builder1.leafIndexFB
          }
      in
      (uidNode0, builder2)

internBranchAlt :: PackedBranchSeed -> ForestBuilder -> Either ForestErr (NodeId, ForestBuilder)
internBranchAlt seed0 builder0 = do
  validateBranchSeed builder0 seed0
  let
    branchKey0 = branchKeyFromSeed seed0
    altKey0 = altKeyFromSeed seed0
  case M.lookup branchKey0 builder0.branchIndexFB of
    Nothing -> do
      let
        (uidNode0, builder1) = freshNodeId builder0
        (uidAlt0, builder2) = freshAltId builder1
        alt0 = PackedAlt {
            uidPA = uidAlt0
          , headChildIxPA = seed0.headChildIxPBS
          , childrenPA = seed0.childrenPBS
          }
        node0 = BranchPN {
            uidBPN = uidNode0
          , catBPN = seed0.catPBS
          , featsBPN = seed0.featsPBS
          , semBPN = seed0.semPBS
          , spanBPN = seed0.spanPBS
          , altsBPN = [alt0]
          }
        builder3 = builder2 {
            nodesFB = M.insert uidNode0 node0 builder2.nodesFB
          , branchIndexFB = M.insert branchKey0 uidNode0 builder2.branchIndexFB
          , altIndexFB = M.insert uidNode0 (M.singleton altKey0 uidAlt0) builder2.altIndexFB
          }
      pure (uidNode0, builder3)
    Just uidNode0 ->
      case M.lookup uidNode0 builder0.nodesFB of
        Nothing -> Left (InvariantViolationFE "branch index points at missing packed node")
        Just LeafPN {} -> Left (CannotExtendLeafNodeFE uidNode0)
        Just branch0@BranchPN {} ->
          case M.lookup uidNode0 builder0.altIndexFB >>= M.lookup altKey0 of
            Just _ -> Right (uidNode0, builder0)
            Nothing -> do
              ensureNoCycle builder0 uidNode0 seed0.childrenPBS
              let
                (uidAlt0, builder1) = freshAltId builder0
                alt0 = PackedAlt {
                    uidPA = uidAlt0
                  , headChildIxPA = seed0.headChildIxPBS
                  , childrenPA = seed0.childrenPBS
                  }
                node1 = branch0 { altsBPN = branch0.altsBPN <> [alt0] }
                altMap0 = M.findWithDefault M.empty uidNode0 builder1.altIndexFB
                builder2 = builder1 {
                    nodesFB = M.insert uidNode0 node1 builder1.nodesFB
                  , altIndexFB = M.insert uidNode0 (M.insert altKey0 uidAlt0 altMap0) builder1.altIndexFB
                  }
              pure (uidNode0, builder2)

finalizeForest :: NodeId -> ForestBuilder -> Either ForestErr PackedForest
finalizeForest uidRoot0 builder0 = do
  validateReachableFrom uidRoot0 builder0.nodesFB
  let
    reachable0 = collectReachableIds uidRoot0 builder0.nodesFB
  pure $
    PackedForest {
        rootPF = uidRoot0
      , nodesPF = M.restrictKeys builder0.nodesFB reachable0
      }

validateForest :: PackedForest -> Either ForestErr ()
validateForest forest0 = validateReachableFrom forest0.rootPF forest0.nodesPF

lookupNodePF :: NodeId -> PackedForest -> Maybe PackedNode
lookupNodePF uidNode0 forest0 = M.lookup uidNode0 forest0.nodesPF

altsNodePF :: NodeId -> PackedForest -> [PackedAlt]
altsNodePF uidNode0 forest0 =
  case lookupNodePF uidNode0 forest0 of
    Just BranchPN { altsBPN = alts0 } -> alts0
    _ -> []

choicesNodePF :: NodeId -> PackedForest -> [AltChoice]
choicesNodePF uidNode0 forest0 =
  [ AltChoice {
        uidNodeAC = uidNode0
      , altIxAC = ix0
      , altAC = alt0
      }
  | (ix0, alt0) <- zip [0 ..] (altsNodePF uidNode0 forest0)
  ]

childrenNodePF :: NodeId -> PackedForest -> [NodeId]
childrenNodePF uidNode0 forest0 =
  case lookupNodePF uidNode0 forest0 of
    Nothing -> []
    Just node0 -> childrenPackedNode node0

childrenPackedNode :: PackedNode -> [NodeId]
childrenPackedNode packed0 =
  case packed0 of
    LeafPN {} -> []
    BranchPN { altsBPN = alts0 } -> orderedUnique (concatMap (\alt0 -> alt0.childrenPA) alts0)

reachableNodeIds :: PackedForest -> [NodeId]
reachableNodeIds forest0 = S.toAscList (collectReachableIds forest0.rootPF forest0.nodesPF)

reachableNodes :: PackedForest -> [PackedNode]
reachableNodes forest0 = mapMaybe (\uidNode0 -> lookupNodePF uidNode0 forest0) (reachableNodeIds forest0)

ambiguousNodes :: PackedForest -> [AmbiguityHotspot]
ambiguousNodes forest0 =
  sortOn (\hot0 -> (negate hot0.altCountAHS, hot0.uidNodeAHS)) $
    mapMaybe toHotspot (reachableNodes forest0)
  where
  toHotspot :: PackedNode -> Maybe AmbiguityHotspot
  toHotspot packed0 =
    case packed0 of
      LeafPN {} -> Nothing
      BranchPN {
          uidBPN = uidNode0
        , catBPN = cat0
        , spanBPN = span0
        , altsBPN = alts0
        } ->
          let
            altCount0 = length alts0
          in
          if altCount0 > 1 then
            Just $
              AmbiguityHotspot {
                  uidNodeAHS = uidNode0
                , catAHS = cat0
                , spanAHS = Just span0
                , altCountAHS = altCount0
                }
          else
            Nothing

forestStats :: PackedForest -> ForestStats
forestStats forest0 =
  let
    nodes0 = reachableNodes forest0
    leafCount0 = length [() | LeafPN {} <- nodes0]
    branchAltCounts0 = [length alts0 | BranchPN { altsBPN = alts0 } <- nodes0]
    branchCount0 = length branchAltCounts0
    altCount0 = sum branchAltCounts0
    ambiguousNodeCount0 = length (filter (> 1) branchAltCounts0)
    maxAltCount0 =
      case branchAltCounts0 of
        [] -> 0
        _ -> maximum branchAltCounts0
  in
  ForestStats {
      nodeCountFS = length nodes0
    , leafCountFS = leafCount0
    , branchCountFS = branchCount0
    , altCountFS = altCount0
    , ambiguousNodeCountFS = ambiguousNodeCount0
    , maxAltCountFS = maxAltCount0
    }

enumerateAltChoices :: NodeId -> PackedForest -> [AltChoiceMap]
enumerateAltChoices uidNode0 forest0 =
  S.toList (S.fromList (enumerateAltChoicesRaw uidNode0 forest0))

rootChoices :: PackedForest -> [AltChoiceMap]
rootChoices forest0 = enumerateAltChoices forest0.rootPF forest0

analysisCount :: PackedForest -> Integer
analysisCount forest0 = toInteger (length (rootChoices forest0))

analysisCountBounded :: Integer -> PackedForest -> Maybe Integer
analysisCountBounded limit0 forest0
  | limit0 < 0 = Nothing
  | otherwise = go S.empty 0 (enumerateAltChoicesRaw forest0.rootPF forest0)
  where
  go :: S.Set AltChoiceMap -> Integer -> [AltChoiceMap] -> Maybe Integer
  go _ acc0 [] = Just acc0
  go seen0 acc0 (choice0 : rest0)
    | choice0 `S.member` seen0 = go seen0 acc0 rest0
    | otherwise =
        let
          acc1 = acc0 + 1
        in
        if acc1 > limit0 then
          Nothing
        else
          go (S.insert choice0 seen0) acc1 rest0

leafKeyFromSeed :: PackedLeafSeed -> PackedLeafKey
leafKeyFromSeed seed0 =
  PackedLeafKey {
      catPLK = seed0.catPLS
    , featsPLK = seed0.featsPLS
    , semPLK = seed0.semPLS
    , tokPLK = seed0.tokPLS
    }

branchKeyFromSeed :: PackedBranchSeed -> PackedBranchKey
branchKeyFromSeed seed0 =
  PackedBranchKey {
      catPBK = seed0.catPBS
    , featsPBK = seed0.featsPBS
    , semPBK = seed0.semPBS
    , spanPBK = seed0.spanPBS
    }

altKeyFromSeed :: PackedBranchSeed -> PackedAltKey
altKeyFromSeed seed0 =
  PackedAltKey {
      headChildIxPAK = seed0.headChildIxPBS
    , childrenPAK = seed0.childrenPBS
    }

validateBranchSeed :: ForestBuilder -> PackedBranchSeed -> Either ForestErr ()
validateBranchSeed builder0 seed0 = do
  let
    childCount0 = length seed0.childrenPBS
  when (childCount0 == 0) $
    Left (EmptyChildrenFE seed0.catPBS seed0.spanPBS)
  when (seed0.headChildIxPBS < 0 || seed0.headChildIxPBS >= childCount0) $
    Left (InvalidHeadChildIxFE seed0.catPBS seed0.spanPBS seed0.headChildIxPBS childCount0)
  traverse_ExistingChild builder0 seed0.childrenPBS

traverse_ExistingChild :: ForestBuilder -> [NodeId] -> Either ForestErr ()
traverse_ExistingChild builder0 =
  traverse_ step0
  where
  step0 :: NodeId -> Either ForestErr ()
  step0 uidNode0 =
    when (M.notMember uidNode0 builder0.nodesFB) $
      Left (ReferencedNodeMissingFE uidNode0)

ensureNoCycle :: ForestBuilder -> NodeId -> [NodeId] -> Either ForestErr ()
ensureNoCycle builder0 uidTarget0 children0 =
  case firstCycle0 children0 of
    Just child0 -> Left (CycleDetectedFE uidTarget0 child0)
    Nothing -> Right ()
  where
  firstCycle0 :: [NodeId] -> Maybe NodeId
  firstCycle0 uidNodes0 =
    case filter (\uidNode0 -> descendsToNode builder0 uidNode0 uidTarget0) uidNodes0 of
      uidNode1 : _ -> Just uidNode1
      [] -> Nothing

descendsToNode :: ForestBuilder -> NodeId -> NodeId -> Bool
descendsToNode builder0 uidStart0 uidTarget0 = go S.empty uidStart0
  where
  go :: S.Set NodeId -> NodeId -> Bool
  go seen0 uidNode0
    | uidNode0 == uidTarget0 = True
    | uidNode0 `S.member` seen0 = False
    | otherwise =
        case M.lookup uidNode0 builder0.nodesFB of
          Nothing -> False
          Just packed0 ->
            let
              seen1 = S.insert uidNode0 seen0
            in
            any (go seen1) (childrenPackedNode packed0)

validateReachableFrom :: NodeId -> Map NodeId PackedNode -> Either ForestErr ()
validateReachableFrom uidRoot0 nodeMap0 = do
  when (M.notMember uidRoot0 nodeMap0) $
    Left (RootNodeMissingFE uidRoot0)
  _ <- go S.empty S.empty uidRoot0
  pure ()
  where
  go :: S.Set NodeId -> S.Set NodeId -> NodeId -> Either ForestErr (S.Set NodeId)
  go grey0 black0 uidNode0
    | uidNode0 `S.member` black0 = Right black0
    | uidNode0 `S.member` grey0 = Left (CycleDetectedFE uidNode0 uidNode0)
    | otherwise =
        case M.lookup uidNode0 nodeMap0 of
          Nothing -> Left (RootNodeMissingFE uidNode0)
          Just LeafPN {} -> Right (S.insert uidNode0 black0)
          Just BranchPN {
              catBPN = cat0
            , spanBPN = span0
            , altsBPN = alts0
            } -> do
              when (null alts0) $
                Left (EmptyAlternativesFE uidNode0)
              let
                grey1 = S.insert uidNode0 grey0
              black1 <- foldlM (walkAlt grey1 uidNode0 cat0 span0) black0 alts0
              Right (S.insert uidNode0 black1)

  walkAlt :: S.Set NodeId -> NodeId -> Cat -> Span -> S.Set NodeId -> PackedAlt -> Either ForestErr (S.Set NodeId)
  walkAlt grey0 uidParent0 cat0 span0 black0 alt0 = do
    let
      childCount0 = length alt0.childrenPA
    when (childCount0 == 0) $
      Left (EmptyChildrenFE cat0 span0)
    when (alt0.headChildIxPA < 0 || alt0.headChildIxPA >= childCount0) $
      Left (InvalidHeadChildIxFE cat0 span0 alt0.headChildIxPA childCount0)
    foldlM (walkChild grey0 uidParent0) black0 alt0.childrenPA

  walkChild :: S.Set NodeId -> NodeId -> S.Set NodeId -> NodeId -> Either ForestErr (S.Set NodeId)
  walkChild grey0 uidParent0 black0 uidChild0 =
    case M.lookup uidChild0 nodeMap0 of
      Nothing -> Left (ChildNodeMissingFE uidParent0 uidChild0)
      Just _
        | uidChild0 `S.member` grey0 -> Left (CycleDetectedFE uidParent0 uidChild0)
        | otherwise -> go grey0 black0 uidChild0

collectReachableIds :: NodeId -> Map NodeId PackedNode -> S.Set NodeId
collectReachableIds uidRoot0 nodeMap0 = go S.empty uidRoot0
  where
  go :: S.Set NodeId -> NodeId -> S.Set NodeId
  go seen0 uidNode0
    | uidNode0 `S.member` seen0 = seen0
    | otherwise =
        case M.lookup uidNode0 nodeMap0 of
          Nothing -> seen0
          Just packed0 ->
            foldl' go (S.insert uidNode0 seen0) (childrenPackedNode packed0)

enumerateAltChoicesRaw :: NodeId -> PackedForest -> [AltChoiceMap]
enumerateAltChoicesRaw uidNode0 forest0 =
  case lookupNodePF uidNode0 forest0 of
    Nothing -> []
    Just LeafPN {} -> [M.empty]
    Just BranchPN { altsBPN = alts0 } ->
      concatMap expandAlt (zip [0 ..] alts0)
  where
  expandAlt :: (Int, PackedAlt) -> [AltChoiceMap]
  expandAlt (ix0, alt0) =
    let
      childChoices0 = map (\uidChild0 -> enumerateAltChoicesRaw uidChild0 forest0) alt0.childrenPA
      mergedChildren0 = combineChoiceMapLists childChoices0
    in
    map (M.insert uidNode0 ix0) mergedChildren0

combineChoiceMapLists :: [[AltChoiceMap]] -> [AltChoiceMap]
combineChoiceMapLists choiceSets0 =
  foldl' step0 [M.empty] choiceSets0
  where
  step0 :: [AltChoiceMap] -> [AltChoiceMap] -> [AltChoiceMap]
  step0 acc0 next0 = do
    left0 <- acc0
    right0 <- next0
    maybe [] pure (mergeChoiceMaps left0 right0)

mergeChoiceMaps :: AltChoiceMap -> AltChoiceMap -> Maybe AltChoiceMap
mergeChoiceMaps left0 right0 =
  let
    shared0 = M.intersectionWith (,) left0 right0
    consistent0 = all (\(lhs0, rhs0) -> lhs0 == rhs0) shared0
  in
  if consistent0 then
    Just (M.union left0 right0)
  else
    Nothing

altCountPackedNode :: PackedNode -> Int
altCountPackedNode packed0 =
  case packed0 of
    LeafPN {} -> 0
    BranchPN { altsBPN = alts0 } -> length alts0

freshNodeId :: ForestBuilder -> (NodeId, ForestBuilder)
freshNodeId builder0 =
  let
    uidNode0 = builder0.nextNodeIdFB
    builder1 = builder0 { nextNodeIdFB = succNodeId uidNode0 }
  in
  (uidNode0, builder1)

freshAltId :: ForestBuilder -> (AltId, ForestBuilder)
freshAltId builder0 =
  let
    uidAlt0 = builder0.nextAltIdFB
    builder1 = builder0 { nextAltIdFB = succAltId uidAlt0 }
  in
  (uidAlt0, builder1)

succNodeId :: NodeId -> NodeId
succNodeId uidNode0 =
  case uidNode0 of
    NodeId n0 -> NodeId (n0 + 1)

succAltId :: AltId -> AltId
succAltId uidAlt0 =
  case uidAlt0 of
    AltId n0 -> AltId (n0 + 1)

orderedUnique :: Ord a => [a] -> [a]
orderedUnique xs0 = go S.empty xs0
  where
  go :: Ord a => S.Set a -> [a] -> [a]
  go _ [] = []
  go seen0 (x0 : rest0)
    | x0 `S.member` seen0 = go seen0 rest0
    | otherwise = x0 : go (S.insert x0 seen0) rest0