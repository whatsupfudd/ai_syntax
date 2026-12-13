{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveGeneric #-}
module Syntax.Types where

import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

newtype SentId = SentId Int32
  deriving stock (Eq, Ord, Show, Generic)

newtype TokId = TokId Int32
  deriving stock (Eq, Ord, Show, Generic)

newtype NodeId = NodeId Int32
  deriving stock (Eq, Ord, Show, Generic)

newtype AltId = AltId Int32
  deriving stock (Eq, Ord, Show, Generic)

data Span = Span { 
    charStartSP :: Int32
  , charEndSP :: Int32
  , tokStartSP :: Int32
  , tokEndSP :: Int32
  }
  deriving stock (Eq, Ord, Show, Generic)

data Pos =
    NounPos
  | VerbPos
  | AdjPos
  | AdvPos
  | DetPos
  | PrepPos
  | PronPos
  | ProperPos
  | ConjPos
  | AuxPos
  | CompPos
  | PartPos
  | NumPos
  | ModalPos
  | InterjPos
  | SymPos
  | PunctPos
  | UnknownPos
  deriving stock (Eq, Ord, Show, Generic)

data Cat =
    RootCat
  | S
  | CP
  | NP
  | NBar
  | VP
  | PP
  | AdjP
  | AdvP
  | Det
  | N
  | V
  | P
  | Conj
  | ProperN
  | RelClause
  | RelPro
  | WhNP
  | C
  | PunctCat
  | EmptyCat
  deriving stock (Eq, Ord, Show, Generic)

data FeatKey =
    NumberFK
  | PersonFK
  | GenderFK
  | TenseFK
  | MoodFK
  | FinFK
  | CaseFK
  | WhFK
  | GapFK
  | VoiceFK
  | ClauseTypeFK
  | DefiniteFK
  | SubcatFK
  | LemmaFK
  | QuantFK
  | IndexFK
  | PolarityFK
  | CustomFK Text
  deriving stock (Eq, Ord, Show, Generic)

data FeatVal =
    AtomF Text
  | BoolF Bool
  | IntF Int32
  | ListF [FeatVal]
  | StructF (Map FeatKey FeatVal)
  deriving stock (Eq, Ord, Show, Generic)

type FeatMap = Map FeatKey FeatVal

data Token = Token {
    uidTK :: TokId
  , sentTK :: SentId
  , formTK :: Text
  , lemmaTK :: Text
  , posTK :: Pos
  , featsTK :: FeatMap
  , spanTK :: Span
  }
  deriving stock (Eq, Ord, Show, Generic)

data GapKind =
    TraceNP
  | TracePP
  | TraceClause
  | SilentHead
  deriving stock (Eq, Ord, Show, Generic)

data SemExpr =
    VarSE Text
  | ConstSE Text
  | PredSE Text [SemExpr]
  | AppSE SemExpr SemExpr
  | LamSE Text SemExpr
  | AndSE SemExpr SemExpr
  | OrSE SemExpr SemExpr
  | NotSE SemExpr
  | ImplSE SemExpr SemExpr
  | ForallSE Text SemExpr
  | ExistsSE Text SemExpr
  | DefiniteSE Text SemExpr
  | QuestionSE Text SemExpr
  deriving stock (Eq, Ord, Show, Generic)

data SynTree =
    LeafST {
        uidLSN :: NodeId
      , catLSN :: Cat
      , featsLSN :: FeatMap
      , spanLSN :: Span
      , headTokLSN :: TokId
      , semLSN :: Maybe SemExpr
      , tokLSN :: Token
      }
  | GapST {
        uidGSN :: NodeId
      , catGSN :: Cat
      , featsGSN :: FeatMap
      , spanGSN :: Span
      , semGSN :: Maybe SemExpr
      , gapGSN :: GapKind
      , coindexGSN :: Maybe Int32
      }
  | BranchST {
        uidBSN :: NodeId
      , catBSN :: Cat
      , featsBSN :: FeatMap
      , spanBSN :: Span
      , headChildIxBSN :: Int
      , headTokBSN :: TokId
      , semBSN :: Maybe SemExpr
      , childrenBSN :: [SynTree]
      }
  deriving stock (Eq, Show, Generic)


-- Total selectors for the sum type. Constructor-specific record selectors
-- are only appropriate after matching that constructor.
uidSynNode :: SynTree -> NodeId
uidSynNode tree0 = case tree0 of
  LeafST {} -> tree0.uidLSN
  GapST {} -> tree0.uidGSN
  BranchST {} -> tree0.uidBSN

catSynNode :: SynTree -> Cat
catSynNode tree0 = case tree0 of
  LeafST {} -> tree0.catLSN
  GapST {} -> tree0.catGSN
  BranchST {} -> tree0.catBSN

spanSynNode :: SynTree -> Span
spanSynNode tree0 = case tree0 of
  LeafST {} -> tree0.spanLSN
  GapST {} -> tree0.spanGSN
  BranchST {} -> tree0.spanBSN

getFeatsNode :: SynTree -> FeatMap
getFeatsNode tree0 =
  case tree0 of
    LeafST {} -> tree0.featsLSN
    GapST {} -> tree0.featsGSN
    BranchST {} -> tree0.featsBSN


data DepRel =
    RootRL
  | NSubjRL
  | ObjRL
  | IObjRL
  | DetRL
  | AdjModRL
  | AdvModRL
  | PCompRL
  | PrepRL
  | RelClauseRL
  | AuxRL
  | CompRL
  | ConjRL
  | PunctRL
  | UnknownRL
  deriving stock (Eq, Ord, Show, Generic)

data DepArc = DepArc {
    headTokDA :: TokId
  , depTokDA :: TokId
  , relDA :: DepRel
  }
  deriving stock (Eq, Ord, Show, Generic)

data PackedAlt = PackedAlt {
    uidPA :: AltId
  , headChildIxPA :: Int
  , childrenPA :: [NodeId]
  }
  deriving stock (Eq, Ord, Show, Generic)

data PackedNode =
    LeafPN {
        uidLPN :: NodeId
      , catLPN :: Cat
      , featsLPN :: FeatMap
      , semLPN :: Maybe SemExpr
      , tokLPN :: Token
      }
  | BranchPN {
        uidBPN :: NodeId
      , catBPN :: Cat
      , featsBPN :: FeatMap
      , semBPN :: Maybe SemExpr
      , spanBPN :: Span
      , altsBPN :: [PackedAlt]
      }
  deriving stock (Eq, Show, Generic)

data PackedForest = PackedForest {
    rootPF :: NodeId
  , nodesPF :: Map NodeId PackedNode
  }
  deriving stock (Eq, Show, Generic)

type AltChoiceMap = Map NodeId Int

spanWidthChar :: Span -> Int32
spanWidthChar span0 = span0.charEndSP - span0.charStartSP

spanWidthTok :: Span -> Int32
spanWidthTok span0 = span0.tokEndSP - span0.tokStartSP

isZeroWidthSpan :: Span -> Bool
isZeroWidthSpan span0 = span0.charStartSP == span0.charEndSP && span0.tokStartSP == span0.tokEndSP

spanContains :: Span -> Span -> Bool
spanContains outerSpan innerSpan = outerSpan.charStartSP <= innerSpan.charStartSP &&
  innerSpan.charEndSP <= outerSpan.charEndSP && outerSpan.tokStartSP <= innerSpan.tokStartSP
    && innerSpan.tokEndSP <= outerSpan.tokEndSP

spanHull :: [Span] -> Maybe Span
spanHull [] = Nothing
spanHull spans0 =
  Just $
    Span {
        charStartSP = minimum (map (.charStartSP) spans0)
      , charEndSP = maximum (map (.charEndSP) spans0)
      , tokStartSP = minimum (map (.tokStartSP) spans0)
      , tokEndSP = maximum (map (.tokEndSP) spans0)
      }

childrenSyn :: SynTree -> [SynTree]
childrenSyn tree0 =
  case tree0 of
    LeafST {} -> []
    GapST {} -> []
    BranchST {} -> tree0.childrenBSN

headTokSyn :: SynTree -> Maybe TokId
headTokSyn tree0 =
  case tree0 of
    LeafST {} -> Just tree0.headTokLSN
    GapST {} -> Nothing
    BranchST {} -> Just tree0.headTokBSN

isLeafSyn :: SynTree -> Bool
isLeafSyn tree0 =
  case tree0 of
    LeafST {} -> True
    GapST {} -> False
    BranchST {} -> False

isGapSyn :: SynTree -> Bool
isGapSyn tree0 =
  case tree0 of
    LeafST {} -> False
    GapST {} -> True
    BranchST {} -> False

isBranchSyn :: SynTree -> Bool
isBranchSyn tree0 =
  case tree0 of
    LeafST {} -> False
    GapST {} -> False
    BranchST {} -> True

uidPacked :: PackedNode -> NodeId
uidPacked packed0 = case packed0 of
  LeafPN {} -> packed0.uidLPN
  BranchPN {} -> packed0.uidBPN

catPacked :: PackedNode -> Cat
catPacked packed0 = case packed0 of
  LeafPN {} -> packed0.catLPN
  BranchPN {} -> packed0.catBPN

featsPacked :: PackedNode -> FeatMap
featsPacked packed0 = case packed0 of
  LeafPN {} -> packed0.featsLPN
  BranchPN {} -> packed0.featsBPN

semPacked :: PackedNode -> Maybe SemExpr
semPacked packed0 = case packed0 of
  LeafPN {} -> packed0.semLPN
  BranchPN {} -> packed0.semBPN

spanPackedMaybe :: PackedNode -> Maybe Span
spanPackedMaybe packed0 =
  case packed0 of
    LeafPN {} -> Just packed0.tokLPN.spanTK
    BranchPN {} -> Just packed0.spanBPN

isLeafPacked :: PackedNode -> Bool
isLeafPacked packed0 =
  case packed0 of
    LeafPN {} -> True
    BranchPN {} -> False

isBranchPacked :: PackedNode -> Bool
isBranchPacked packed0 =
  case packed0 of
    LeafPN {} -> False
    BranchPN {} -> True