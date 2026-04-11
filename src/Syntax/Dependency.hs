{-# LANGUAGE DerivingStrategies #-}
module Syntax.Dependency
  ( DepCfg(..)
  , defaultDepCfg
  , DepErr(..)
  , DepDerivationNote(..)
  , deriveDeps
  , deriveDepsWithNotes
  , deriveDepsValidated
  , validateDeps
  , rootArc
  ) where

import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S

import Syntax.Types
import Syntax.Validate (ValidateCfg, ValidateErr)
import qualified Syntax.Validate as V

data DepCfg = DepCfg {
    includeRootArcCfg :: !Bool
  , includePunctArcsCfg :: !Bool
  , deriveAuxArcsCfg :: !Bool
  , deriveCompArcsCfg :: !Bool
  , deriveIObjArcsCfg :: !Bool
  , deriveRelClauseArcsCfg :: !Bool
  , dedupeDepArcsCfg :: !Bool
  , validateDepOutputCfg :: !Bool
  , strictTreeChecksCfg :: !Bool
  , rootTokCfg :: !TokId
  }
  deriving stock (Eq, Show)

defaultDepCfg :: DepCfg
defaultDepCfg = DepCfg {
    includeRootArcCfg = True
  , includePunctArcsCfg = False
  , deriveAuxArcsCfg = True
  , deriveCompArcsCfg = True
  , deriveIObjArcsCfg = True
  , deriveRelClauseArcsCfg = True
  , dedupeDepArcsCfg = True
  , validateDepOutputCfg = True
  , strictTreeChecksCfg = True
  , rootTokCfg = TokId (-1)
  }

data DepErr =
    EmptyBranchDE NodeId
  | InvalidHeadChildIxDE NodeId Int Int
  | MissingHeadTokDE NodeId
  | MissingChildHeadTokDE NodeId NodeId DepRel
  | HeadChildHasNoHeadDE NodeId Int
  | HeadChildMismatchDE NodeId TokId TokId
  | RootlessTreeDE NodeId
  | DuplicateDepArcDE DepArc
  | SelfLoopDepArcDE DepArc
  | RootArcCountDE Int
  | MalformedRootArcDE DepArc
  | MultipleHeadsForDepDE TokId [DepArc]
  | ValidateTreeDE ValidateErr
  deriving stock (Eq, Show)

data DepDerivationNote =
    AddedRootArcDN DepArc
  | AddedLocalArcDN NodeId DepArc
  deriving stock (Eq, Ord, Show)

data DepBuild = DepBuild {
    arcsDB :: [DepArc]
  , notesDB :: [DepDerivationNote]
  , errsDB :: [DepErr]
  }

instance Semigroup DepBuild where
  build0 <> build1 =
    DepBuild {
        arcsDB = build0.arcsDB <> build1.arcsDB
      , notesDB = build0.notesDB <> build1.notesDB
      , errsDB = build0.errsDB <> build1.errsDB
      }

instance Monoid DepBuild where
  mempty = DepBuild [] [] []

deriveDeps :: DepCfg -> SynTree -> Either [DepErr] [DepArc]
deriveDeps cfg tree0 = fmap fst (deriveDepsWithNotes cfg tree0)

deriveDepsWithNotes :: DepCfg -> SynTree -> Either [DepErr] ([DepArc], [DepDerivationNote])
deriveDepsWithNotes cfg tree0 =
  let
    rootChecks0 = case headTokSyn tree0 of
      Nothing -> depErr (RootlessTreeDE (uidSyn tree0))
      Just _ -> mempty

    build0 = rootChecks0 <> deriveTreeDeps cfg tree0

    build1 = if cfg.includeRootArcCfg then
        case headTokSyn tree0 of
          Nothing -> build0
          Just tokId0 -> build0 <> depRoot (rootArc cfg tokId0)
      else
        build0

    arcs0 = if cfg.dedupeDepArcsCfg then dedupeDepArcs build1.arcsDB else build1.arcsDB
    errs0 = build1.errsDB
    errs1 = if null errs0 && cfg.validateDepOutputCfg then validateDeps cfg arcs0 else []
  in
  case errs0 <> errs1 of
    [] -> Right (arcs0, build1.notesDB)
    errs2 -> Left errs2

deriveDepsValidated :: DepCfg -> ValidateCfg -> SynTree -> Either [DepErr] [DepArc]
deriveDepsValidated cfg validateCfg tree0 =
  case V.validateTree validateCfg tree0 of
    Left errs0 -> Left (map ValidateTreeDE errs0)
    Right () -> deriveDeps cfg tree0

validateDeps :: DepCfg -> [DepArc] -> [DepErr]
validateDeps cfg arcs0 =
  let
    uniqueArcs0 = dedupeDepArcs arcs0

    countMap0 = M.fromListWith (+) [(arc0, 1 :: Int) | arc0 <- arcs0]
    errsDup0 =
      [ DuplicateDepArcDE arc0
      | (arc0, count0) <- M.toList countMap0
      , count0 > 1
      ]

    errsSelf0 =
      [ SelfLoopDepArcDE arc0
      | arc0 <- uniqueArcs0
      , arc0.headTokDA == arc0.depTokDA
      ]

    rootArcs0 = filter (\arc0 -> arc0.relDA == RootRL) uniqueArcs0
    errsRootCount0 =
      [RootArcCountDE (length rootArcs0) | cfg.includeRootArcCfg && length rootArcs0 /= 1]

    errsMalformedRoot0 =
      [ MalformedRootArcDE arc0
      | arc0 <- uniqueArcs0
      , arc0.relDA == RootRL
      , arc0.headTokDA /= cfg.rootTokCfg || arc0.depTokDA == cfg.rootTokCfg
      ] <>
      [ MalformedRootArcDE arc0
      | arc0 <- uniqueArcs0
      , arc0.relDA /= RootRL
      , arc0.headTokDA == cfg.rootTokCfg || arc0.depTokDA == cfg.rootTokCfg
      ]

    incomingMap0 = M.fromListWith (<>) [(arc0.depTokDA, [arc0]) | arc0 <- uniqueArcs0]
    errsMulti0 =
      [ MultipleHeadsForDepDE depTok0 depArcs0
      | (depTok0, depArcs0) <- M.toList incomingMap0
      , length depArcs0 > 1
      ]
  in
  errsDup0 <> errsSelf0 <> errsRootCount0 <> errsMalformedRoot0 <> errsMulti0

rootArc :: DepCfg -> TokId -> DepArc
rootArc cfg tokId0 =
  DepArc {
      headTokDA = cfg.rootTokCfg
    , depTokDA = tokId0
    , relDA = RootRL
    }

deriveTreeDeps :: DepCfg -> SynTree -> DepBuild
deriveTreeDeps cfg tree0 =
  case tree0 of
    LeafST {} -> mempty
    GapST {} -> mempty
    BranchST {} ->
      checkBranchBasics cfg tree0
        <> mconcat (map (deriveTreeDeps cfg) tree0.childrenBSN)
        <> deriveLocalBranch cfg tree0

checkBranchBasics :: DepCfg -> SynTree -> DepBuild
checkBranchBasics cfg tree0 =
  case tree0 of
    LeafST {} -> mempty
    GapST {} -> mempty
    BranchST {} ->
      let
        childCount0 = length tree0.childrenBSN
        errs0 = [EmptyBranchDE tree0.uidBSN | childCount0 == 0]
        errs1 = [InvalidHeadChildIxDE tree0.uidBSN tree0.headChildIxBSN childCount0 | tree0.headChildIxBSN < 0 || tree0.headChildIxBSN >= childCount0]
        errs2 = if cfg.strictTreeChecksCfg then
            case safeIndex tree0.headChildIxBSN tree0.childrenBSN of
              Nothing -> []
              Just child0 ->
                case headTokSyn child0 of
                  Nothing -> [HeadChildHasNoHeadDE tree0.uidBSN tree0.headChildIxBSN]
                  Just expectedHead0 ->
                    [HeadChildMismatchDE tree0.uidBSN tree0.headTokBSN expectedHead0 | tree0.headTokBSN /= expectedHead0]
          else
            []
      in
      depErrs (errs0 <> errs1 <> errs2)

deriveLocalBranch :: DepCfg -> SynTree -> DepBuild
deriveLocalBranch cfg tree0 =
  case tree0 of
    LeafST {} -> mempty
    GapST {} -> mempty
    BranchST {} ->
      let
        childPairs0 = zip [0 ..] tree0.childrenBSN
        nonHeadPairs0 = [pair0 | pair0@(ix0, _) <- childPairs0, ix0 /= tree0.headChildIxBSN]
      in
      punctArcs cfg tree0 nonHeadPairs0
        <> coordArcs tree0 nonHeadPairs0
        <> auxMarkerArcs cfg tree0 nonHeadPairs0
        <> compMarkerArcs cfg tree0 nonHeadPairs0
        <> case tree0.catBSN of
            RootCat -> mempty
            S -> subjectArcs tree0 nonHeadPairs0 <> ppAttachArcs tree0 nonHeadPairs0 <> advArcs tree0 nonHeadPairs0
            CP -> mempty
            NP -> detArcs tree0 nonHeadPairs0 <> adjArcs tree0 nonHeadPairs0 <> ppAttachArcs tree0 nonHeadPairs0 <> relClauseArcs cfg tree0 nonHeadPairs0
            NBar -> adjArcs tree0 nonHeadPairs0 <> ppAttachArcs tree0 nonHeadPairs0 <> relClauseArcs cfg tree0 nonHeadPairs0
            VP -> objectArcs cfg tree0 nonHeadPairs0 <> ppAttachArcs tree0 nonHeadPairs0 <> advArcs tree0 nonHeadPairs0 <> clausalCompArcs cfg tree0 nonHeadPairs0
            PP -> pcompArcs tree0 nonHeadPairs0
            AdjP -> advArcs tree0 nonHeadPairs0
            AdvP -> advArcs tree0 nonHeadPairs0
            RelClause -> ppAttachArcs tree0 nonHeadPairs0 <> advArcs tree0 nonHeadPairs0
            Det -> mempty
            N -> mempty
            V -> mempty
            P -> mempty
            Conj -> mempty
            ProperN -> mempty
            RelPro -> mempty
            WhNP -> mempty
            C -> mempty
            PunctCat -> mempty
            EmptyCat -> mempty

subjectArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
subjectArcs tree0 childPairs0 =
  case firstMatchingChild isSubjectCandidate childPairs0 of
    Nothing -> mempty
    Just child0 -> emitParentChildRel tree0 NSubjRL child0

objectArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
objectArcs cfg tree0 childPairs0 =
  let
    nominalArgs0 = [child0 | (_, child0) <- childPairs0, isObjectCandidate child0]
    nominalBuild0 =
      case nominalArgs0 of
        [] -> mempty
        [obj0] -> emitParentChildRel tree0 ObjRL obj0
        first0 : second0 : rest0 ->
          if cfg.deriveIObjArcsCfg then
              emitParentChildRel tree0 IObjRL first0
                <> emitParentChildRel tree0 ObjRL second0
                <> mconcat [emitParentChildRel tree0 ObjRL child0 | child0 <- rest0]
            else
              mconcat [emitParentChildRel tree0 ObjRL child0 | child0 <- nominalArgs0]
  in
  nominalBuild0

clausalCompArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
clausalCompArcs cfg tree0 childPairs0
  | not cfg.deriveCompArcsCfg = mempty
  | otherwise =
      mconcat
        [ emitParentChildRel tree0 CompRL child0
        | (_, child0) <- childPairs0
        , isClausalComplementCandidate child0
        ]

detArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
detArcs tree0 childPairs0 =
  mconcat
    [ emitParentChildRel tree0 DetRL child0
    | (_, child0) <- childPairs0
    , isDetCandidate child0
    ]

adjArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
adjArcs tree0 childPairs0 =
  mconcat
    [ emitParentChildRel tree0 AdjModRL child0
    | (_, child0) <- childPairs0
    , isAdjCandidate child0
    ]

advArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
advArcs tree0 childPairs0 =
  mconcat
    [ emitParentChildRel tree0 AdvModRL child0
    | (_, child0) <- childPairs0
    , isAdvCandidate child0
    ]

ppAttachArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
ppAttachArcs tree0 childPairs0 =
  mconcat
    [ emitParentChildRel tree0 PrepRL child0
    | (_, child0) <- childPairs0
    , isPPCandidate child0
    ]

pcompArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
pcompArcs tree0 childPairs0 =
  mconcat
    [ emitParentChildRel tree0 PCompRL child0
    | (_, child0) <- childPairs0
    , isPPCompCandidate child0
    ]

relClauseArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
relClauseArcs cfg tree0 childPairs0
  | not cfg.deriveRelClauseArcsCfg = mempty
  | otherwise =
      mconcat
        [ emitParentChildRel tree0 RelClauseRL child0
        | (_, child0) <- childPairs0
        , isRelClauseCandidate child0
        ]

coordArcs :: SynTree -> [(Int, SynTree)] -> DepBuild
coordArcs tree0 childPairs0 =
  case headChildMaybe tree0 of
    Nothing -> mempty
    Just headChild0 ->
      let
        hasConj0 = any (isConjCandidate . snd) childPairs0
        conjuncts0 =
          [ child0
          | (_, child0) <- childPairs0
          , isCoordPeer headChild0 child0
          ]
      in
      if hasConj0 then
          mconcat [emitParentChildRel tree0 ConjRL child0 | child0 <- conjuncts0]
        else
          mempty

punctArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
punctArcs cfg tree0 childPairs0
  | not cfg.includePunctArcsCfg = mempty
  | otherwise =
      mconcat
        [ emitParentChildRel tree0 PunctRL child0
        | (_, child0) <- childPairs0
        , isPunctCandidate child0
        ]

auxMarkerArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
auxMarkerArcs cfg tree0 childPairs0
  | not cfg.deriveAuxArcsCfg = mempty
  | otherwise =
      mconcat
        [ emitParentChildRel tree0 AuxRL child0
        | (_, child0) <- childPairs0
        , isAuxCandidate child0
        ]

compMarkerArcs :: DepCfg -> SynTree -> [(Int, SynTree)] -> DepBuild
compMarkerArcs cfg tree0 childPairs0
  | not cfg.deriveCompArcsCfg = mempty
  | otherwise =
      mconcat
        [ emitParentChildRel tree0 CompRL child0
        | (_, child0) <- childPairs0
        , isCompMarkerCandidate child0
        ]

emitParentChildRel :: SynTree -> DepRel -> SynTree -> DepBuild
emitParentChildRel parent0 rel0 child0 =
  case headTokSyn parent0 of
    Nothing -> depErr (MissingHeadTokDE (uidSyn parent0))
    Just headTok0 ->
      case headTokSyn child0 of
        Nothing -> depErr (MissingChildHeadTokDE (uidSyn parent0) (uidSyn child0) rel0)
        Just depTok0 ->
          let
            arc0 = DepArc {
                headTokDA = headTok0
              , depTokDA = depTok0
              , relDA = rel0
              }
          in
          DepBuild {
              arcsDB = [arc0]
            , notesDB = [AddedLocalArcDN (uidSyn parent0) arc0]
            , errsDB = []
            }

depRoot :: DepArc -> DepBuild
depRoot arc0 =
  DepBuild {
      arcsDB = [arc0]
    , notesDB = [AddedRootArcDN arc0]
    , errsDB = []
    }

depErr :: DepErr -> DepBuild
depErr err0 = DepBuild [] [] [err0]

depErrs :: [DepErr] -> DepBuild
depErrs errs0 = DepBuild [] [] errs0

uidSyn :: SynTree -> NodeId
uidSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.uidLSN
    GapST {} -> tree0.uidGSN
    BranchST {} -> tree0.uidBSN

catSyn :: SynTree -> Cat
catSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.catLSN
    GapST {} -> tree0.catGSN
    BranchST {} -> tree0.catBSN

headChildMaybe :: SynTree -> Maybe SynTree
headChildMaybe tree0 =
  case tree0 of
    BranchST {} -> safeIndex tree0.headChildIxBSN tree0.childrenBSN
    _ -> Nothing

firstMatchingChild :: (SynTree -> Bool) -> [(Int, SynTree)] -> Maybe SynTree
firstMatchingChild predicate0 childPairs0 =
  case [child0 | (_, child0) <- childPairs0, predicate0 child0] of
    child0 : _ -> Just child0
    [] -> Nothing

safeIndex :: Int -> [a] -> Maybe a
safeIndex ix0 xs0
  | ix0 < 0 = Nothing
  | otherwise =
      case drop ix0 xs0 of
        x0 : _ -> Just x0
        [] -> Nothing

dedupeDepArcs :: [DepArc] -> [DepArc]
dedupeDepArcs arcs0 =
  reverse $
    snd $
      foldl'
        (\(seen0, acc0) arc0 ->
          if S.member arc0 seen0 then
              (seen0, acc0)
            else
              (S.insert arc0 seen0, arc0 : acc0))
        (S.empty, [])
        arcs0

isSubjectCandidate :: SynTree -> Bool
isSubjectCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == NP

isObjectCandidate :: SynTree -> Bool
isObjectCandidate child0 =
  not (isGapSyn child0) && catSyn child0 `elem` [NP, WhNP]

isClausalComplementCandidate :: SynTree -> Bool
isClausalComplementCandidate child0 =
  not (isGapSyn child0) && catSyn child0 `elem` [S, CP]

isDetCandidate :: SynTree -> Bool
isDetCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == Det

isAdjCandidate :: SynTree -> Bool
isAdjCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == AdjP

isAdvCandidate :: SynTree -> Bool
isAdvCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == AdvP

isPPCandidate :: SynTree -> Bool
isPPCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == PP

isPPCompCandidate :: SynTree -> Bool
isPPCompCandidate child0 =
  not (isGapSyn child0) && catSyn child0 `elem` [NP, WhNP]

isRelClauseCandidate :: SynTree -> Bool
isRelClauseCandidate child0 =
  not (isGapSyn child0) && catSyn child0 == RelClause

isConjCandidate :: SynTree -> Bool
isConjCandidate child0 = catSyn child0 == Conj

isPunctCandidate :: SynTree -> Bool
isPunctCandidate child0 =
  case child0 of
    LeafST {} -> child0.catLSN == PunctCat || child0.tokLSN.posTK == PunctPos
    _ -> False

isAuxCandidate :: SynTree -> Bool
isAuxCandidate child0 =
  case child0 of
    LeafST {} -> child0.tokLSN.posTK `elem` [AuxPos, ModalPos]
    _ -> False

isCompMarkerCandidate :: SynTree -> Bool
isCompMarkerCandidate child0 =
  case child0 of
    LeafST {} -> child0.catLSN == C && child0.tokLSN.posTK == CompPos
    _ -> False

isCoordPeer :: SynTree -> SynTree -> Bool
isCoordPeer headChild0 child0 =
  not (isGapSyn child0)
    && not (isPunctCandidate child0)
    && not (isConjCandidate child0)
    && coordPeerCat (catSyn headChild0) (catSyn child0)

coordPeerCat :: Cat -> Cat -> Bool
coordPeerCat catLeft0 catRight0 =
  catLeft0 == catRight0
    || (isNominalCat catLeft0 && isNominalCat catRight0)
    || (isVerbalCat catLeft0 && isVerbalCat catRight0)
    || (isClausalCat catLeft0 && isClausalCat catRight0)
    || (isAdjectivalCat catLeft0 && isAdjectivalCat catRight0)
    || (isAdverbialCat catLeft0 && isAdverbialCat catRight0)

isNominalCat :: Cat -> Bool
isNominalCat cat0 = cat0 `elem` [NP, NBar, N, ProperN, WhNP]

isVerbalCat :: Cat -> Bool
isVerbalCat cat0 = cat0 `elem` [V, VP]

isClausalCat :: Cat -> Bool
isClausalCat cat0 = cat0 `elem` [RootCat, S, CP, RelClause]

isAdjectivalCat :: Cat -> Bool
isAdjectivalCat cat0 = cat0 == AdjP

isAdverbialCat :: Cat -> Bool
isAdverbialCat cat0 = cat0 == AdvP
