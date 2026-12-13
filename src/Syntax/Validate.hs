module Syntax.Validate
  ( ValidateCfg(..)
  , defaultValidateCfg
  , ValidateErr(..)
  , validateTree
  , collectValidationErrs
  , validateSpans
  , validateHeads
  , validateLeaves
  , validateCats
  , validateFeatures
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import Syntax.Types
import Data.Maybe (catMaybes)


data ValidateCfg = ValidateCfg {
    allowZeroWidthGapCfg :: !Bool
  , requireHeadInsideSpanCfg :: !Bool
  , requireLeafCatPosCompatCfg :: !Bool
  , requireChildSpanContainmentCfg :: !Bool
  , requireContiguousChildrenCfg :: !Bool
  , requireSimpleAgreementCfg :: !Bool
  , requireKnownHeadTokenCfg :: !Bool
  , requireHeadMatchesHeadChildCfg :: !Bool
  }
  deriving (Eq, Show)


defaultValidateCfg :: ValidateCfg
defaultValidateCfg = ValidateCfg {
    allowZeroWidthGapCfg = True
  , requireHeadInsideSpanCfg = True
  , requireLeafCatPosCompatCfg = True
  , requireChildSpanContainmentCfg = True
  , requireContiguousChildrenCfg = False
  , requireSimpleAgreementCfg = True
  , requireKnownHeadTokenCfg = True
  , requireHeadMatchesHeadChildCfg = True
  }


data ValidateErr =
    EmptyBranchVE NodeId
  | InvalidHeadChildIxVE NodeId Int Int
  | ParentSpanMismatchVE NodeId Span Span
  | ChildSpanOutsideParentVE NodeId NodeId Span Span
  | NonContiguousChildrenVE NodeId [(NodeId, Span)]
  | LeafSpanMismatchVE NodeId Span Span
  | LeafHeadMismatchVE NodeId TokId TokId
  | HeadChildHasNoHeadVE NodeId Int
  | HeadTokenMissingVE NodeId TokId
  | HeadTokenOutsideSpanVE NodeId TokId Span Span
  | HeadTokenMismatchFromHeadChildVE NodeId TokId TokId
  | GapWidthMismatchVE NodeId Span
  | LeafCatPosMismatchVE NodeId Cat Pos
  | FeatureMismatchVE NodeId Text
  | AgreementMismatchVE NodeId Text
  | CategoryShapeMismatchVE NodeId Cat [Cat]
  deriving (Eq, Show)


validateTree :: ValidateCfg -> SynTree -> Either [ValidateErr] ()
validateTree cfg tree0 =
  case collectValidationErrs cfg tree0 of
    [] -> Right ()
    errs0 -> Left errs0


collectValidationErrs :: ValidateCfg -> SynTree -> [ValidateErr]
collectValidationErrs cfg tree0 =
  validateSpans cfg tree0 <> validateHeads cfg tree0 <> validateLeaves cfg tree0
    <> validateCats cfg tree0 <> validateFeatures cfg tree0


validateSpans :: ValidateCfg -> SynTree -> [ValidateErr]
validateSpans cfg = iterTree
  where
  iterTree tree0 =
    case tree0 of
      LeafST {} -> validateLeafSpan tree0
      GapST {} -> validateGapSpan cfg tree0
      BranchST {} -> validateBranchSpan cfg tree0 <> concatMap iterTree tree0.childrenBSN


validateHeads :: ValidateCfg -> SynTree -> [ValidateErr]
validateHeads cfg = iterTree
  where
  iterTree tree0 =
    case tree0 of
      LeafST {} -> validateLeafHead tree0
      GapST {} -> []
      BranchST {} -> validateBranchHead cfg tree0 <> concatMap iterTree tree0.childrenBSN


validateLeaves :: ValidateCfg -> SynTree -> [ValidateErr]
validateLeaves cfg = iterTree
  where
  iterTree tree0 =
    case tree0 of
      LeafST {} -> validateLeafCatPos cfg tree0
      GapST {} -> []
      BranchST {} -> concatMap iterTree tree0.childrenBSN


validateCats :: ValidateCfg -> SynTree -> [ValidateErr]
validateCats _cfg = iterTree
  where
  iterTree tree0 =
      case tree0 of
        LeafST {} -> []
        GapST {} -> []
        BranchST {} -> validateBranchCatShape tree0 <> concatMap iterTree tree0.childrenBSN

validateFeatures :: ValidateCfg -> SynTree -> [ValidateErr]
validateFeatures cfg = iterTree
  where
  iterTree tree0 =
      localFeatureErrs cfg tree0 <> recurse tree0
  recurse tree0 =
    case tree0 of
      LeafST {} -> []
      GapST {} -> []
      BranchST {} -> concatMap iterTree tree0.childrenBSN


validateLeafSpan :: SynTree -> [ValidateErr]
validateLeafSpan tree0 =
  case tree0 of
    LeafST {} ->
      let
        spanTok0 = tree0.tokLSN.spanTK
        spanNode0 = tree0.spanLSN
      in
      [LeafSpanMismatchVE tree0.uidLSN spanNode0 spanTok0 | spanNode0 /= spanTok0]
    _ -> []


validateGapSpan :: ValidateCfg -> SynTree -> [ValidateErr]
validateGapSpan cfg tree0 =
  case tree0 of
    GapST {} ->
      let
        span0 = tree0.spanGSN
        zeroWidth0 = isZeroWidthSpan span0
      in
      [GapWidthMismatchVE tree0.uidGSN span0 | not cfg.allowZeroWidthGapCfg && zeroWidth0]
    _ -> []


validateBranchSpan :: ValidateCfg -> SynTree -> [ValidateErr]
validateBranchSpan cfg tree0 =
  case tree0 of
    BranchST {} ->
      let
        children0 = tree0.childrenBSN
        errsEmpty0 = [EmptyBranchVE tree0.uidBSN | null children0]
        errsContain0 = if cfg.requireChildSpanContainmentCfg then
            concatMap (validateChildInside tree0) children0
          else
            []
        errsHull0 = case preferredSpanChildren children0 of
          [] -> []
          children1 -> case spanHull (map spanSynNode children1) of
            Nothing -> []
            Just expected0 -> [ParentSpanMismatchVE tree0.uidBSN tree0.spanBSN expected0 | tree0.spanBSN /= expected0]
        errsContig0 = if cfg.requireContiguousChildrenCfg then
              validateContiguousChildren tree0
            else
              []
      in errsEmpty0 <> errsContain0 <> errsHull0 <> errsContig0
    _ -> []


validateChildInside :: SynTree -> SynTree -> [ValidateErr]
validateChildInside parent0 child0 =
  let
    spanParent0 = parent0.spanBSN
    spanChild0 = spanSynNode child0
  in
  [ChildSpanOutsideParentVE parent0.uidBSN (uidSynNode child0) spanParent0 spanChild0 | not (spanContains spanParent0 spanChild0)]


validateContiguousChildren :: SynTree -> [ValidateErr]
validateContiguousChildren tree0 =
  case tree0 of
    BranchST {} ->
      let
        concrete0 = filter (not . isGapSyn) tree0.childrenBSN
        sorted0 = sortOn (\child0 -> (spanSynNode child0).tokStartSP) concrete0
      in
      [NonContiguousChildrenVE tree0.uidBSN [(uidSynNode child0, spanSynNode child0) | child0 <- sorted0] | not (childrenContiguous sorted0)]
    _ -> []


childrenContiguous :: [SynTree] -> Bool
childrenContiguous children0 =
  case children0 of
    [] -> True
    [_] -> True
    left0 : right0 : rest0 ->
      (spanSynNode left0).tokEndSP == (spanSynNode right0).tokStartSP && childrenContiguous (right0 : rest0)

validateLeafHead :: SynTree -> [ValidateErr]
validateLeafHead tree0 =
  case tree0 of
    LeafST {} ->
      let
        stored0 = tree0.headTokLSN
        actual0 = tree0.tokLSN.uidTK
      in
      [LeafHeadMismatchVE tree0.uidLSN stored0 actual0 | stored0 /= actual0]
    _ -> []


validateBranchHead :: ValidateCfg -> SynTree -> [ValidateErr]
validateBranchHead cfg tree0 =
  case tree0 of
    BranchST {} ->
      let
        children0 = tree0.childrenBSN
        childCount0 = length children0
        headIx0 = tree0.headChildIxBSN
        errsIx0 =
          [InvalidHeadChildIxVE tree0.uidBSN headIx0 childCount0 | headIx0 < 0 || headIx0 >= childCount0]

        errsHeadChild0 = case safeIndex headIx0 children0 of
          Nothing -> []
          Just child0 -> case headTokSyn child0 of
              Nothing -> [HeadChildHasNoHeadVE tree0.uidBSN headIx0]
              Just expectedHead0 ->
                [HeadTokenMismatchFromHeadChildVE tree0.uidBSN tree0.headTokBSN expectedHead0 | cfg.requireHeadMatchesHeadChildCfg && tree0.headTokBSN /= expectedHead0]

        errsKnown0 = case findLeafByTokId tree0.headTokBSN tree0 of
            Nothing -> [HeadTokenMissingVE tree0.uidBSN tree0.headTokBSN | cfg.requireKnownHeadTokenCfg]
            Just leaf0 ->
              [HeadTokenOutsideSpanVE tree0.uidBSN tree0.headTokBSN tree0.spanBSN leaf0.spanLSN | cfg.requireHeadInsideSpanCfg && not (spanContains tree0.spanBSN leaf0.spanLSN)]
      in
      errsIx0 <> errsHeadChild0 <> errsKnown0
    _ -> []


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


validateLeafCatPos :: ValidateCfg -> SynTree -> [ValidateErr]
validateLeafCatPos cfg tree0 =
  case tree0 of
    LeafST {}
      | cfg.requireLeafCatPosCompatCfg -> [LeafCatPosMismatchVE tree0.uidLSN tree0.catLSN tree0.tokLSN.posTK | not (catPosCompatible tree0.catLSN tree0.tokLSN.posTK)]
      | otherwise -> []
    _ -> []


catPosCompatible :: Cat -> Pos -> Bool
catPosCompatible cat0 pos0 =
  case cat0 of
    RootCat -> False
    S -> False
    CP -> False
    NP -> pos0 `elem` [ProperPos, PronPos, NounPos]
    NBar -> pos0 == NounPos
    VP -> False
    PP -> False
    AdjP -> pos0 == AdjPos
    AdvP -> pos0 == AdvPos
    Det -> pos0 `elem` [DetPos, PronPos]
    N -> pos0 `elem` [NounPos, PronPos]
    V -> pos0 `elem` [VerbPos, AuxPos, ModalPos]
    P -> pos0 `elem` [PrepPos, PartPos]
    Conj -> pos0 == ConjPos
    ProperN -> pos0 `elem` [ProperPos, PronPos]
    RelClause -> False
    RelPro -> pos0 `elem` [PronPos, DetPos]
    WhNP -> pos0 `elem` [PronPos, DetPos]
    C -> pos0 `elem` [CompPos, AuxPos, ModalPos]
    PunctCat -> pos0 == PunctPos
    EmptyCat -> True


validateBranchCatShape :: SynTree -> [ValidateErr]
validateBranchCatShape tree0 =
  case tree0 of
    BranchST {} ->
      let
        childCats0 = map catSynNode tree0.childrenBSN
      in
      [CategoryShapeMismatchVE tree0.uidBSN tree0.catBSN childCats0 | not (catShapeAllowed tree0.catBSN childCats0)]
    _ -> []


catShapeAllowed :: Cat -> [Cat] -> Bool
catShapeAllowed cat0 childCats0 =
  case cat0 of
    RootCat -> childCats0 `elem` [[S], [CP], [RootCat]]
    S -> childCats0 `elem` [[NP, VP], [VP], [S, Conj, S]]
    CP -> childCats0 `elem` [[WhNP, C, S], [C, S], [S]]
    NP -> not (null childCats0)
    NBar -> not (null childCats0)
    VP -> not (null childCats0) && any isVerbalCat childCats0
    PP -> childCats0 `elem` [[P, NP], [P, WhNP]]
    AdjP -> not (null childCats0)
    AdvP -> not (null childCats0)
    RelClause -> childCats0 `elem` [[RelPro, S], [S], [CP]]
    Det -> False
    N -> False
    V -> False
    P -> False
    Conj -> False
    ProperN -> False
    RelPro -> False
    WhNP -> False
    C -> False
    PunctCat -> False
    EmptyCat -> False


isVerbalCat :: Cat -> Bool
isVerbalCat cat0 = cat0 `elem` [V, VP]


localFeatureErrs :: ValidateCfg -> SynTree -> [ValidateErr]
localFeatureErrs cfg tree0 =
  case tree0 of
    LeafST {} -> validateLeafFeatures tree0
    GapST {} -> validateGapFeatures tree0
    BranchST {} -> validateBranchFeatures cfg tree0


validateLeafFeatures :: SynTree -> [ValidateErr]
validateLeafFeatures tree0 =
  case tree0 of
    LeafST {} ->
      let 
        lemmaFeat0 = lookupAtom LemmaFK tree0.featsLSN
        lemmaTok0 = tree0.tokLSN.lemmaTK
      in
      [FeatureMismatchVE tree0.uidLSN
          ("lemma feature mismatch: expected " <> lemmaTok0 <> ", found " <> lemmaFeat0)
        | Just lemmaFeat0 <- [lemmaFeat0], lemmaFeat0 /= lemmaTok0]
    _ -> []


validateGapFeatures :: SynTree -> [ValidateErr]
validateGapFeatures tree0 =
  case tree0 of
    GapST {} ->
      case M.lookup GapFK tree0.featsGSN of
        Nothing -> []
        Just (BoolF True) -> []
        Just (AtomF "true") -> []
        Just _ -> [FeatureMismatchVE tree0.uidGSN "gap node has non-gap-like GapFK feature"]
    _ -> []


validateBranchFeatures :: ValidateCfg -> SynTree -> [ValidateErr]
validateBranchFeatures cfg tree0 =
  case tree0 of
    BranchST {} -> agreementErrs cfg tree0 <> branchHeadFeatureErrs tree0
    _ -> []


agreementErrs :: ValidateCfg -> SynTree -> [ValidateErr]
agreementErrs cfg tree0
  | not cfg.requireSimpleAgreementCfg = []
  | otherwise =
      case tree0 of
        BranchST {}
          | tree0.catBSN == S ->
              case tree0.childrenBSN of
                [subj0, pred0]
                  | catSynNode subj0 == NP && catSynNode pred0 == VP ->
                      checkAgreementPair tree0.uidBSN subj0 pred0
                _ -> []
        _ -> []


checkAgreementPair :: NodeId -> SynTree -> SynTree -> [ValidateErr]
checkAgreementPair uidNode0 subj0 pred0 =
  let
    numberSubj0 = lookupAtom NumberFK (getFeatsNode subj0)
    numberPred0 = lookupAtom NumberFK (getFeatsNode pred0)
    personSubj0 = lookupAtom PersonFK (getFeatsNode subj0)
    personPred0 = lookupAtom PersonFK (getFeatsNode pred0)
    errsNumber0 = case (numberSubj0, numberPred0) of
      (Just lhs0, Just rhs0)
        | lhs0 /= rhs0 ->
            [AgreementMismatchVE uidNode0 ("number disagreement: subject=" <> lhs0 <> ", predicate=" <> rhs0)]
      _ -> []
    errsPerson0 = case (personSubj0, personPred0) of
        (Just lhs0, Just rhs0)
          | lhs0 /= rhs0 ->
              [AgreementMismatchVE uidNode0 ("person disagreement: subject=" <> lhs0 <> ", predicate=" <> rhs0)]
        _ -> []
  in
  errsNumber0 <> errsPerson0


branchHeadFeatureErrs :: SynTree -> [ValidateErr]
branchHeadFeatureErrs tree0 =
  case tree0 of
    BranchST {} ->
      case safeIndex tree0.headChildIxBSN tree0.childrenBSN of
        Nothing -> []
        Just headChild0 -> concatMap (checkInheritedKey tree0.uidBSN tree0.featsBSN (getFeatsNode headChild0)) (inheritedFeatKeys tree0.catBSN)
    _ -> []


checkInheritedKey :: NodeId -> FeatMap -> FeatMap -> FeatKey -> [ValidateErr]
checkInheritedKey uidNode0 branchFeats0 headFeats0 key0 =
  case (M.lookup key0 branchFeats0, M.lookup key0 headFeats0) of
    (Just valBranch0, Just valHead0)
      | valBranch0 /= valHead0 ->
          [FeatureMismatchVE uidNode0 ("head-inherited feature mismatch on " <> featKeyText key0)]
    _ -> []


inheritedFeatKeys :: Cat -> [FeatKey]
inheritedFeatKeys cat0 =
  case cat0 of
    S -> [FinFK, TenseFK, ClauseTypeFK]
    VP -> [FinFK, TenseFK, VoiceFK, SubcatFK]
    NP -> [NumberFK, PersonFK, CaseFK, DefiniteFK, WhFK]
    CP -> [FinFK, WhFK, ClauseTypeFK]
    RelClause -> [FinFK, WhFK, GapFK]
    _ -> []


lookupAtom :: FeatKey -> FeatMap -> Maybe Text
lookupAtom key0 feats0 =
  case M.lookup key0 feats0 of
    Just (AtomF txt0) -> Just txt0
    _ -> Nothing


safeIndex :: Int -> [a] -> Maybe a
safeIndex ix0 xs0
  | ix0 < 0 = Nothing
  | otherwise =
      case drop ix0 xs0 of
        x0 : _ -> Just x0
        [] -> Nothing


featKeyText :: FeatKey -> Text
featKeyText key0 =
  case key0 of
    NumberFK -> "number"
    PersonFK -> "person"
    GenderFK -> "gender"
    TenseFK -> "tense"
    MoodFK -> "mood"
    FinFK -> "finiteness"
    CaseFK -> "case"
    WhFK -> "wh"
    GapFK -> "gap"
    VoiceFK -> "voice"
    ClauseTypeFK -> "clauseType"
    DefiniteFK -> "definite"
    SubcatFK -> "subcat"
    LemmaFK -> "lemma"
    QuantFK -> "quant"
    IndexFK -> "index"
    PolarityFK -> "polarity"
    CustomFK txt0 -> txt0


preferredSpanChildren :: [SynTree] -> [SynTree]
preferredSpanChildren children0 =
  let
    concrete0 = filter (not . isGapSyn) children0
  in
  if null concrete0 then children0 else concrete0