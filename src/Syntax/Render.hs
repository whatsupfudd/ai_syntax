module Syntax.Render
  ( RenderStyle(..)
  , RenderCfg(..)
  , defaultRenderCfg
  , ForestRenderCfg(..)
  , defaultForestRenderCfg
  , ErrorRenderCfg(..)
  , defaultErrorRenderCfg
  , renderSentId
  , renderTokId
  , renderNodeId
  , renderAltId
  , renderSpan
  , renderPos
  , renderCat
  , renderFeatKey
  , renderFeatVal
  , renderFeatMap
  , renderToken
  , renderTokens
  , renderSemExpr
  , renderSynTree
  , renderSynTreeCompact
  , renderSynTreePretty
  , renderSynTreeDot
  , renderSynTreeJsonLike
  , renderPackedForest
  , renderPackedForestSummary
  , renderPackedForestPretty
  , renderPackedForestDot
  , renderPackedForestJsonLike
  , renderDepRel
  , renderDepArc
  , renderDeps
  , renderNormalizeErr
  , renderNormalizeErrs
  , renderValidateErr
  , renderValidateErrs
  ) where

import Data.Char (isAlphaNum)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

import Syntax.Normalize (NormalizeErr(..))
import Syntax.Types
import Syntax.Validate (ValidateErr(..))


data RenderStyle =
    CompactRS
  | PrettyRS
  | DotRS
  | JsonLikeRS
  deriving (Eq, Ord, Show)


data RenderCfg = RenderCfg {
    styleRC :: !RenderStyle
  , showNodeIdRC :: !Bool
  , showHeadInfoRC :: !Bool
  , showSpanRC :: !Bool
  , showFeatsRC :: !Bool
  , showSemRC :: !Bool
  , showTokenInfoRC :: !Bool
  , indentUnitRC :: !Text
  }
  deriving (Eq, Show)


defaultRenderCfg :: RenderCfg
defaultRenderCfg = RenderCfg {
    styleRC = PrettyRS
  , showNodeIdRC = True
  , showHeadInfoRC = True
  , showSpanRC = True
  , showFeatsRC = True
  , showSemRC = True
  , showTokenInfoRC = True
  , indentUnitRC = "  "
  }


data ForestRenderCfg = ForestRenderCfg {
    styleFRC :: !RenderStyle
  , showNodeIdFRC :: !Bool
  , showSpanFRC :: !Bool
  , showFeatsFRC :: !Bool
  , showSemFRC :: !Bool
  , showTokenInfoFRC :: !Bool
  , indentUnitFRC :: !Text
  }
  deriving (Eq, Show)


defaultForestRenderCfg :: ForestRenderCfg
defaultForestRenderCfg = ForestRenderCfg {
    styleFRC = PrettyRS
  , showNodeIdFRC = True
  , showSpanFRC = True
  , showFeatsFRC = True
  , showSemFRC = True
  , showTokenInfoFRC = True
  , indentUnitFRC = "  "
  }


data ErrorRenderCfg = ErrorRenderCfg {
    multilineERC :: !Bool
  , bulletsERC :: !Bool
  , includeOrdinalERC :: !Bool
  }
  deriving (Eq, Show)


defaultErrorRenderCfg :: ErrorRenderCfg
defaultErrorRenderCfg = ErrorRenderCfg {
    multilineERC = True
  , bulletsERC = True
  , includeOrdinalERC = False
  }


renderSentId :: SentId -> Text
renderSentId (SentId ix0) = "s" <> tshow ix0


renderTokId :: TokId -> Text
renderTokId (TokId ix0) = "t" <> tshow ix0


renderNodeId :: NodeId -> Text
renderNodeId (NodeId ix0) = "n" <> tshow ix0


renderAltId :: AltId -> Text
renderAltId (AltId ix0) = "a" <> tshow ix0


renderSpan :: Span -> Text
renderSpan span0 =
  "chars[" <> tshow span0.charStartSP <> "," <> tshow span0.charEndSP <> ") "
    <> "toks[" <> tshow span0.tokStartSP <> "," <> tshow span0.tokEndSP <> ")"


renderPos :: Pos -> Text
renderPos pos0 =
  case pos0 of
    NounPos -> "noun"
    VerbPos -> "verb"
    AdjPos -> "adj"
    AdvPos -> "adv"
    DetPos -> "det"
    PrepPos -> "prep"
    PronPos -> "pron"
    ProperPos -> "proper"
    ConjPos -> "conj"
    AuxPos -> "aux"
    CompPos -> "comp"
    PartPos -> "part"
    NumPos -> "num"
    ModalPos -> "modal"
    InterjPos -> "interj"
    SymPos -> "sym"
    PunctPos -> "punct"
    UnknownPos -> "unknown"


renderCat :: Cat -> Text
renderCat cat0 =
  case cat0 of
    RootCat -> "ROOT"
    S -> "S"
    CP -> "CP"
    NP -> "NP"
    NBar -> "NBar"
    VP -> "VP"
    PP -> "PP"
    AdjP -> "AdjP"
    AdvP -> "AdvP"
    Det -> "Det"
    N -> "N"
    V -> "V"
    P -> "P"
    Conj -> "Conj"
    ProperN -> "ProperN"
    RelClause -> "RelClause"
    RelPro -> "RelPro"
    WhNP -> "WhNP"
    C -> "C"
    PunctCat -> "Punct"
    EmptyCat -> "Empty"


renderFeatKey :: FeatKey -> Text
renderFeatKey key0 =
  case key0 of
    NumberFK -> "number"
    PersonFK -> "person"
    GenderFK -> "gender"
    TenseFK -> "tense"
    MoodFK -> "mood"
    FinFK -> "fin"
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


renderFeatVal :: FeatVal -> Text
renderFeatVal feat0 =
  case feat0 of
    AtomF txt0 -> renderAtomLike txt0
    BoolF bool0 -> if bool0 then "true" else "false"
    IntF ix0 -> tshow ix0
    ListF vals0 -> "[" <> T.intercalate ", " (map renderFeatVal vals0) <> "]"
    StructF feats0 -> renderFeatMap feats0


renderFeatMap :: FeatMap -> Text
renderFeatMap feats0
  | M.null feats0 = "{}"
  | otherwise =
      "{"
        <> T.intercalate ", "
             [renderFeatKey key0 <> "=" <> renderFeatVal val0 | (key0, val0) <- M.toAscList feats0]
        <> "}"


renderToken :: Token -> Text
renderToken tok0 =
  "Token("
    <> T.intercalate ", "
         (["uid=" <> renderTokId tok0.uidTK, "sent=" <> renderSentId tok0.sentTK, "form=" <> quoteText tok0.formTK]
            <> ["lemma=" <> quoteText tok0.lemmaTK, "pos=" <> renderPos tok0.posTK, "span=" <> renderSpan tok0.spanTK]
            <> ["feats=" <> renderFeatMap tok0.featsTK | not (M.null tok0.featsTK)])
    <> ")"


renderTokens :: [Token] -> Text
renderTokens toks0 =
  case toks0 of
    [] -> "(no tokens)"
    _ -> T.unlines (map renderToken toks0)


renderSemExpr :: SemExpr -> Text
renderSemExpr = renderSemPrec 0


renderSynTree :: RenderCfg -> SynTree -> Text
renderSynTree cfg tree0 =
  case cfg.styleRC of
    CompactRS -> renderSynTreeCompact cfg tree0
    PrettyRS -> renderSynTreePretty cfg tree0
    DotRS -> renderSynTreeDot cfg tree0
    JsonLikeRS -> renderSynTreeJsonLike cfg tree0


renderSynTreeCompact :: RenderCfg -> SynTree -> Text
renderSynTreeCompact cfg = go
  where
  go tree0 =
    case tree0 of
      LeafST {} ->
        "[" <> renderSynHeaderCompact cfg tree0 <> " " <> quoteText tree0.tokLSN.formTK <> "]"
      GapST {} ->
        "[" <> renderSynHeaderCompact cfg tree0 <> "]"
      BranchST {} ->
        "[" <> renderSynHeaderCompact cfg tree0
          <> (if null tree0.childrenBSN then "" else " " <> T.intercalate " " (map go tree0.childrenBSN))
          <> "]"


renderSynTreePretty :: RenderCfg -> SynTree -> Text
renderSynTreePretty cfg = go 0
  where
  go depth0 tree0 =
    case tree0 of
      LeafST {} -> indentText cfg.indentUnitRC depth0 <> renderSynLinePretty cfg tree0
      GapST {} -> indentText cfg.indentUnitRC depth0 <> renderSynLinePretty cfg tree0
      BranchST {} ->
        T.intercalate "\n" $
          [indentText cfg.indentUnitRC depth0 <> renderSynLinePretty cfg tree0]
            <> map (go (depth0 + 1)) tree0.childrenBSN


renderSynTreeDot :: RenderCfg -> SynTree -> Text
renderSynTreeDot cfg tree0 =
  let
    (nodeStmts0, edgeStmts0) = synTreeDotLines cfg tree0
    rootStmt0 = synTreeName tree0 <> " [peripheries=2];"
  in
  T.unlines $
    ["digraph SynTree {", "  rankdir=TB;", "  node [shape=box];"]
      <> map ("  " <>) (nodeStmts0 <> [rootStmt0] <> edgeStmts0)
      <> ["}"]


renderSynTreeJsonLike :: RenderCfg -> SynTree -> Text
renderSynTreeJsonLike cfg tree0 =
  renderJsonValue cfg.indentUnitRC 0 (jsonSynTree cfg tree0)


renderPackedForest :: ForestRenderCfg -> PackedForest -> Text
renderPackedForest cfg forest0 =
  case cfg.styleFRC of
    CompactRS -> renderPackedForestSummary forest0
    PrettyRS -> renderPackedForestPretty cfg forest0
    DotRS -> renderPackedForestDot cfg forest0
    JsonLikeRS -> renderPackedForestJsonLike cfg forest0


renderPackedForestSummary :: PackedForest -> Text
renderPackedForestSummary forest0 =
  let
    nodes0 = M.elems forest0.nodesPF
    leafCount0 = length [() | LeafPN {} <- nodes0]
    branchCount0 = length [() | BranchPN {} <- nodes0]
    altCount0 = sum [length packed0.altsBPN | packed0@BranchPN {} <- nodes0]
    ambiguousCount0 = length [() | packed0@BranchPN {} <- nodes0, length packed0.altsBPN > 1]
  in
  "PackedForest("
    <> T.intercalate ", "
         [ "root=" <> renderNodeId forest0.rootPF
         , "nodes=" <> tshow (length nodes0)
         , "leaves=" <> tshow leafCount0
         , "branches=" <> tshow branchCount0
         , "alternatives=" <> tshow altCount0
         , "ambiguousBranches=" <> tshow ambiguousCount0
         ]
    <> ")"


renderPackedForestPretty :: ForestRenderCfg -> PackedForest -> Text
renderPackedForestPretty cfg forest0 =
  let
    nodes0 = map snd (M.toAscList forest0.nodesPF)
    nodeLines0 = concatMap (renderPackedNodePrettyLines cfg) nodes0
  in
  T.unlines $
    [renderPackedForestSummary forest0, "root=" <> renderNodeId forest0.rootPF, "nodes:"]
      <> map ((cfg.indentUnitFRC <>) ) nodeLines0


renderPackedForestDot :: ForestRenderCfg -> PackedForest -> Text
renderPackedForestDot cfg forest0 =
  let
    nodeLines0 = concatMap (packedNodeDotLines cfg . snd) (M.toAscList forest0.nodesPF)
    rootStmt0 = packedNodeName forest0.rootPF <> " [peripheries=2];"
  in
  T.unlines $
    ["digraph PackedForest {", "  rankdir=TB;", "  node [shape=box];"]
      <> map ("  " <>) (nodeLines0 <> [rootStmt0])
      <> ["}"]


renderPackedForestJsonLike :: ForestRenderCfg -> PackedForest -> Text
renderPackedForestJsonLike cfg forest0 =
  renderJsonValue cfg.indentUnitFRC 0 (jsonPackedForest cfg forest0)


renderDepRel :: DepRel -> Text
renderDepRel rel0 =
  case rel0 of
    RootRL -> "root"
    NSubjRL -> "nsubj"
    ObjRL -> "obj"
    IObjRL -> "iobj"
    DetRL -> "det"
    AdjModRL -> "amod"
    AdvModRL -> "advmod"
    PCompRL -> "pcomp"
    PrepRL -> "prep"
    RelClauseRL -> "relcl"
    AuxRL -> "aux"
    CompRL -> "comp"
    ConjRL -> "conj"
    PunctRL -> "punct"
    UnknownRL -> "unknown"


renderDepArc :: DepArc -> Text
renderDepArc arc0 =
  renderDepRel arc0.relDA <> "(" <> renderTokId arc0.headTokDA <> ", " <> renderTokId arc0.depTokDA <> ")"


renderDeps :: [DepArc] -> Text
renderDeps arcs0 =
  case arcs0 of
    [] -> "(no dependency arcs)"
    _ -> T.unlines (map renderDepArc arcs0)


renderNormalizeErr :: NormalizeErr -> Text
renderNormalizeErr err0 =
  case err0 of
    MissingPackedNodeNE uidNode0 ->
      "MissingPackedNodeNE: packed node " <> renderNodeId uidNode0 <> " was not found in the forest"
    MissingAltChoiceNE uidNode0 ->
      "MissingAltChoiceNE: no alternative choice is available for packed node " <> renderNodeId uidNode0
    AltIndexOutOfRangeNE uidNode0 ix0 ->
      "AltIndexOutOfRangeNE: alternative index " <> tshow ix0
        <> " is out of range for packed node " <> renderNodeId uidNode0
    EmptyChildrenNE uidNode0 ->
      "EmptyChildrenNE: packed branch " <> renderNodeId uidNode0 <> " has an empty children list in the selected alternative"
    InvalidHeadIxNE uidNode0 headIx0 ->
      "InvalidHeadIxNE: head-child index " <> tshow headIx0 <> " is invalid for node " <> renderNodeId uidNode0
    ChildlessBranchNE uidNode0 ->
      "ChildlessBranchNE: normalized branch " <> renderNodeId uidNode0 <> " has no children"
    CannotPropagateHeadNE uidNode0 ->
      "CannotPropagateHeadNE: unable to propagate a head token for node " <> renderNodeId uidNode0
    EmptySpanHullNE uidNode0 ->
      "EmptySpanHullNE: unable to compute a span hull for node " <> renderNodeId uidNode0
    HeadTokenOutsideSpanNE uidNode0 tokId0 parentSpan0 headSpan0 ->
      "HeadTokenOutsideSpanNE: head token " <> renderTokId tokId0
        <> " lies outside the span of node " <> renderNodeId uidNode0
        <> "; parentSpan=" <> renderSpan parentSpan0
        <> "; headLeafSpan=" <> renderSpan headSpan0


renderNormalizeErrs :: ErrorRenderCfg -> [NormalizeErr] -> Text
renderNormalizeErrs cfg errs0 = renderErrList cfg renderNormalizeErr errs0


renderValidateErr :: ValidateErr -> Text
renderValidateErr err0 =
  case err0 of
    EmptyBranchVE uidNode0 ->
      "EmptyBranchVE: branch node " <> renderNodeId uidNode0 <> " has no children"
    InvalidHeadChildIxVE uidNode0 headIx0 childCount0 ->
      "InvalidHeadChildIxVE: branch node " <> renderNodeId uidNode0
        <> " has invalid head-child index " <> tshow headIx0
        <> " for child count " <> tshow childCount0
    ParentSpanMismatchVE uidNode0 actual0 expected0 ->
      "ParentSpanMismatchVE: node " <> renderNodeId uidNode0
        <> " has span " <> renderSpan actual0
        <> " but the child hull is " <> renderSpan expected0
    ChildSpanOutsideParentVE parentUid0 childUid0 parentSpan0 childSpan0 ->
      "ChildSpanOutsideParentVE: child " <> renderNodeId childUid0
        <> " with span " <> renderSpan childSpan0
        <> " lies outside parent " <> renderNodeId parentUid0
        <> " with span " <> renderSpan parentSpan0
    NonContiguousChildrenVE uidNode0 childSpans0 ->
      "NonContiguousChildrenVE: children of node " <> renderNodeId uidNode0
        <> " are not contiguous: " <> renderNodeSpanPairs childSpans0
    LeafSpanMismatchVE uidNode0 nodeSpan0 tokSpan0 ->
      "LeafSpanMismatchVE: leaf node " <> renderNodeId uidNode0
        <> " has span " <> renderSpan nodeSpan0
        <> " but its token span is " <> renderSpan tokSpan0
    LeafHeadMismatchVE uidNode0 storedHead0 actualHead0 ->
      "LeafHeadMismatchVE: leaf node " <> renderNodeId uidNode0
        <> " stores head token " <> renderTokId storedHead0
        <> " but its token id is " <> renderTokId actualHead0
    HeadChildHasNoHeadVE uidNode0 headIx0 ->
      "HeadChildHasNoHeadVE: head child at index " <> tshow headIx0
        <> " for node " <> renderNodeId uidNode0 <> " has no head token"
    HeadTokenMissingVE uidNode0 tokId0 ->
      "HeadTokenMissingVE: head token " <> renderTokId tokId0
        <> " for node " <> renderNodeId uidNode0 <> " is not present below the node"
    HeadTokenOutsideSpanVE uidNode0 tokId0 parentSpan0 headSpan0 ->
      "HeadTokenOutsideSpanVE: head token " <> renderTokId tokId0
        <> " for node " <> renderNodeId uidNode0
        <> " lies outside the node span; parentSpan=" <> renderSpan parentSpan0
        <> "; headLeafSpan=" <> renderSpan headSpan0
    HeadTokenMismatchFromHeadChildVE uidNode0 storedTok0 expectedTok0 ->
      "HeadTokenMismatchFromHeadChildVE: node " <> renderNodeId uidNode0
        <> " stores head token " <> renderTokId storedTok0
        <> " but its head child yields " <> renderTokId expectedTok0
    GapWidthMismatchVE uidNode0 span0 ->
      "GapWidthMismatchVE: gap node " <> renderNodeId uidNode0
        <> " violates the configured gap-width policy with span " <> renderSpan span0
    LeafCatPosMismatchVE uidNode0 cat0 pos0 ->
      "LeafCatPosMismatchVE: leaf node " <> renderNodeId uidNode0
        <> " has category " <> renderCat cat0
        <> " incompatible with POS " <> renderPos pos0
    FeatureMismatchVE uidNode0 msg0 ->
      "FeatureMismatchVE: node " <> renderNodeId uidNode0 <> ": " <> msg0
    AgreementMismatchVE uidNode0 msg0 ->
      "AgreementMismatchVE: node " <> renderNodeId uidNode0 <> ": " <> msg0
    CategoryShapeMismatchVE uidNode0 cat0 childCats0 ->
      "CategoryShapeMismatchVE: node " <> renderNodeId uidNode0
        <> " with category " <> renderCat cat0
        <> " has disallowed child shape " <> renderCatList childCats0


renderValidateErrs :: ErrorRenderCfg -> [ValidateErr] -> Text
renderValidateErrs cfg errs0 = renderErrList cfg renderValidateErr errs0


data JsonValue =
    JObject [(Text, JsonValue)]
  | JArray [JsonValue]
  | JString Text
  | JNumber Text
  | JBool Bool
  | JNull


renderJsonValue :: Text -> Int -> JsonValue -> Text
renderJsonValue indentUnit0 depth0 value0 =
  case value0 of
    JObject [] -> "{}"
    JObject fields0 ->
      "{\n"
        <> T.intercalate ",\n"
             [ indentText indentUnit0 (depth0 + 1)
                 <> jsonQuote key0 <> ": " <> renderJsonValue indentUnit0 (depth0 + 1) val0
             | (key0, val0) <- fields0
             ]
        <> "\n" <> indentText indentUnit0 depth0 <> "}"
    JArray [] -> "[]"
    JArray vals0 ->
      "[\n"
        <> T.intercalate ",\n"
             [indentText indentUnit0 (depth0 + 1) <> renderJsonValue indentUnit0 (depth0 + 1) val0 | val0 <- vals0]
        <> "\n" <> indentText indentUnit0 depth0 <> "]"
    JString txt0 -> jsonQuote txt0
    JNumber txt0 -> txt0
    JBool bool0 -> if bool0 then "true" else "false"
    JNull -> "null"


jsonFeatVal :: FeatVal -> JsonValue
jsonFeatVal feat0 =
  case feat0 of
    AtomF txt0 -> JString txt0
    BoolF bool0 -> JBool bool0
    IntF ix0 -> JNumber (tshow ix0)
    ListF vals0 -> JArray (map jsonFeatVal vals0)
    StructF feats0 -> JObject [(renderFeatKey key0, jsonFeatVal val0) | (key0, val0) <- M.toAscList feats0]


jsonFeatMap :: FeatMap -> JsonValue
jsonFeatMap feats0 =
  JObject [(renderFeatKey key0, jsonFeatVal val0) | (key0, val0) <- M.toAscList feats0]


jsonSpan :: Span -> JsonValue
jsonSpan span0 =
  JObject
    [ ("charStart", JNumber (tshow span0.charStartSP))
    , ("charEnd", JNumber (tshow span0.charEndSP))
    , ("tokStart", JNumber (tshow span0.tokStartSP))
    , ("tokEnd", JNumber (tshow span0.tokEndSP))
    ]


jsonSentId :: SentId -> JsonValue
jsonSentId (SentId ix0) = JNumber (tshow ix0)


jsonTokId :: TokId -> JsonValue
jsonTokId (TokId ix0) = JNumber (tshow ix0)


jsonNodeId :: NodeId -> JsonValue
jsonNodeId (NodeId ix0) = JNumber (tshow ix0)


jsonAltId :: AltId -> JsonValue
jsonAltId (AltId ix0) = JNumber (tshow ix0)


jsonToken :: Bool -> Token -> JsonValue
jsonToken includeFeats0 tok0 =
  JObject $
    [ ("uid", jsonTokId tok0.uidTK)
    , ("sent", jsonSentId tok0.sentTK)
    , ("form", JString tok0.formTK)
    , ("lemma", JString tok0.lemmaTK)
    , ("pos", JString (renderPos tok0.posTK))
    , ("span", jsonSpan tok0.spanTK)
    ]
      <> [("feats", jsonFeatMap tok0.featsTK) | includeFeats0]


jsonSynTree :: RenderCfg -> SynTree -> JsonValue
jsonSynTree cfg tree0 =
  case tree0 of
    LeafST {} ->
      JObject $
        commonJsonSynFields cfg tree0
          <> [("kind", JString "leaf"), ("headTok", jsonTokId tree0.headTokLSN), ("token", jsonToken cfg.showFeatsRC tree0.tokLSN)]
    GapST {} ->
      JObject $
        commonJsonSynFields cfg tree0
          <> [("kind", JString "gap"), ("gapKind", JString (renderGapKind tree0.gapGSN))]
          <> [("coindex", JNumber (tshow ix0)) | Just ix0 <- [tree0.coindexGSN]]
    BranchST {} ->
      JObject $
        commonJsonSynFields cfg tree0
          <> [ ("kind", JString "branch")
             , ("headChildIx", JNumber (tshow tree0.headChildIxBSN))
             , ("headTok", jsonTokId tree0.headTokBSN)
             , ("children", JArray (map (jsonSynTree cfg) tree0.childrenBSN))
             ]


commonJsonSynFields :: RenderCfg -> SynTree -> [(Text, JsonValue)]
commonJsonSynFields cfg tree0 =
  [("nodeId", jsonNodeId (uidSyn tree0)), ("cat", JString (renderCat (catSyn tree0))), ("span", jsonSpan (spanSyn tree0))]
    <> [("feats", jsonFeatMap (featsSyn tree0)) | cfg.showFeatsRC]
    <> [("sem", JString (renderSemExpr sem0)) | cfg.showSemRC, Just sem0 <- [semSyn tree0]]


jsonPackedForest :: ForestRenderCfg -> PackedForest -> JsonValue
jsonPackedForest cfg forest0 =
  JObject
    [ ("root", jsonNodeId forest0.rootPF)
    , ("nodes", JArray (map (jsonPackedNode cfg . snd) (M.toAscList forest0.nodesPF)))
    ]


jsonPackedNode :: ForestRenderCfg -> PackedNode -> JsonValue
jsonPackedNode cfg packed0 =
  case packed0 of
    LeafPN {} ->
      JObject $
        [ ("kind", JString "leaf")
        , ("nodeId", jsonNodeId packed0.uidLPN)
        , ("cat", JString (renderCat packed0.catLPN))
        , ("token", jsonToken cfg.showFeatsFRC packed0.tokLPN)
        ]
          <> [("feats", jsonFeatMap packed0.featsLPN) | cfg.showFeatsFRC]
          <> [("sem", JString (renderSemExpr sem0)) | cfg.showSemFRC, Just sem0 <- [packed0.semLPN]]
    BranchPN {} ->
      JObject $
        [ ("kind", JString "branch")
        , ("nodeId", jsonNodeId packed0.uidBPN)
        , ("cat", JString (renderCat packed0.catBPN))
        , ("span", jsonSpan packed0.spanBPN)
        , ("alts", JArray (map jsonPackedAlt packed0.altsBPN))
        ]
          <> [("feats", jsonFeatMap packed0.featsBPN) | cfg.showFeatsFRC]
          <> [("sem", JString (renderSemExpr sem0)) | cfg.showSemFRC, Just sem0 <- [packed0.semBPN]]


jsonPackedAlt :: PackedAlt -> JsonValue
jsonPackedAlt alt0 =
  JObject
    [ ("altId", jsonAltId alt0.uidPA)
    , ("headChildIx", JNumber (tshow alt0.headChildIxPA))
    , ("children", JArray (map jsonNodeId alt0.childrenPA))
    ]


renderSemPrec :: Int -> SemExpr -> Text
renderSemPrec prec0 sem0 =
  case sem0 of
    VarSE txt0 -> txt0
    ConstSE txt0 -> txt0
    PredSE name0 [] -> name0
    PredSE name0 args0 -> name0 <> "(" <> T.intercalate ", " (map renderSemExpr args0) <> ")"
    AppSE fn0 arg0 ->
      parensIf (prec0 > 8) $
        renderSemPrec 8 fn0 <> "(" <> renderSemExpr arg0 <> ")"
    LamSE var0 body0 ->
      parensIf (prec0 > 0) $
        "\\" <> var0 <> ". " <> renderSemPrec 0 body0
    AndSE lhs0 rhs0 ->
      parensIf (prec0 > 3) $
        renderSemPrec 3 lhs0 <> " & " <> renderSemPrec 4 rhs0
    OrSE lhs0 rhs0 ->
      parensIf (prec0 > 2) $
        renderSemPrec 2 lhs0 <> " | " <> renderSemPrec 3 rhs0
    NotSE body0 ->
      parensIf (prec0 > 5) $
        "not " <> renderSemPrec 5 body0
    ImplSE lhs0 rhs0 ->
      parensIf (prec0 > 1) $
        renderSemPrec 2 lhs0 <> " -> " <> renderSemPrec 1 rhs0
    ForallSE var0 body0 ->
      parensIf (prec0 > 0) $
        "forall " <> var0 <> ". " <> renderSemPrec 0 body0
    ExistsSE var0 body0 ->
      parensIf (prec0 > 0) $
        "exists " <> var0 <> ". " <> renderSemPrec 0 body0
    DefiniteSE var0 body0 ->
      parensIf (prec0 > 0) $
        "iota " <> var0 <> ". " <> renderSemPrec 0 body0
    QuestionSE var0 body0 ->
      parensIf (prec0 > 0) $
        "question " <> var0 <> ". " <> renderSemPrec 0 body0


renderSynHeaderCompact :: RenderCfg -> SynTree -> Text
renderSynHeaderCompact cfg tree0 =
  let
    attrs0 = synAttrs cfg tree0
  in
  renderCat (catSyn tree0) <> renderAngleAttrs attrs0


renderSynLinePretty :: RenderCfg -> SynTree -> Text
renderSynLinePretty cfg tree0 =
  case tree0 of
    LeafST {} ->
      T.intercalate " " $
        [renderCat tree0.catLSN]
          <> synAttrs cfg tree0
          <> ["form=" <> quoteText tree0.tokLSN.formTK]
    GapST {} ->
      T.intercalate " " $
        [renderCat tree0.catGSN]
          <> synAttrs cfg tree0
    BranchST {} ->
      T.intercalate " " $
        [renderCat tree0.catBSN]
          <> synAttrs cfg tree0


synAttrs :: RenderCfg -> SynTree -> [Text]
synAttrs cfg tree0 =
  baseAttrs0 cfg tree0 <> extraAttrs0
  where
  extraAttrs0 =
    case tree0 of
      LeafST {} ->
        ["head=" <> renderTokId tree0.headTokLSN | cfg.showHeadInfoRC]
          <> ["tok=" <> renderTokId tree0.tokLSN.uidTK | cfg.showTokenInfoRC]
            <> ["lemma=" <> quoteText tree0.tokLSN.lemmaTK | cfg.showTokenInfoRC]
            <> ["pos=" <> renderPos tree0.tokLSN.posTK | cfg.showTokenInfoRC]
      GapST {} ->
        ["gap=" <> renderGapKind tree0.gapGSN]
          <> ["coindex=" <> tshow ix0 | Just ix0 <- [tree0.coindexGSN]]
      BranchST {} ->
        ["head=" <> renderTokId tree0.headTokBSN | cfg.showHeadInfoRC]
          <> ["headChild=" <> tshow tree0.headChildIxBSN | cfg.showHeadInfoRC]


baseAttrs0 :: RenderCfg -> SynTree -> [Text]
baseAttrs0 cfg tree0 =
  ["id=" <> renderNodeId (uidSyn tree0) | cfg.showNodeIdRC]
    <> ["span=" <> renderSpan (spanSyn tree0) | cfg.showSpanRC]
    <> ["feats=" <> renderFeatMap (featsSyn tree0) | cfg.showFeatsRC && not (M.null (featsSyn tree0))]
    <> ["sem=" <> renderSemExpr sem0 | cfg.showSemRC, Just sem0 <- [semSyn tree0]]


synTreeDotLines :: RenderCfg -> SynTree -> ([Text], [Text])
synTreeDotLines cfg tree0 =
  case tree0 of
    LeafST {} ->
      ([dotNodeStmt (synTreeName tree0) (renderSynDotLabel cfg tree0) "box"], [])
    GapST {} ->
      ([dotNodeStmt (synTreeName tree0) (renderSynDotLabel cfg tree0) "ellipse"], [])
    BranchST {} ->
      let
        childParts0 = map (synTreeDotLines cfg) tree0.childrenBSN
        nodeStmts0 = dotNodeStmt (synTreeName tree0) (renderSynDotLabel cfg tree0) "box" : concatMap fst childParts0
        edgeStmts0 =
          concatMap snd childParts0
            <> [ dotEdgeStmt (synTreeName tree0) (synTreeName child0)
                   [("label", if ix0 == tree0.headChildIxBSN then "head" else "")]
               | (ix0, child0) <- zip [0 :: Int ..] tree0.childrenBSN
               ]
      in
      (nodeStmts0, edgeStmts0)


renderSynDotLabel :: RenderCfg -> SynTree -> Text
renderSynDotLabel cfg tree0 =
  T.intercalate "\n" $
    [renderCat (catSyn tree0)]
      <> [renderNodeId (uidSyn tree0) | cfg.showNodeIdRC]
      <> [renderSpan (spanSyn tree0) | cfg.showSpanRC]
      <> [renderFeatMap (featsSyn tree0) | cfg.showFeatsRC && not (M.null (featsSyn tree0))]
      <> [renderSemExpr sem0 | cfg.showSemRC, Just sem0 <- [semSyn tree0]]
      <> leafExtras
  where
  leafExtras =
    case tree0 of
      LeafST {} ->
        [quoteText tree0.tokLSN.formTK]
          <> ["lemma=" <> quoteText tree0.tokLSN.lemmaTK | cfg.showTokenInfoRC]
          <> ["pos=" <> renderPos tree0.tokLSN.posTK | cfg.showTokenInfoRC]
      GapST {} ->
        ["gap=" <> renderGapKind tree0.gapGSN]
          <> ["coindex=" <> tshow ix0 | Just ix0 <- [tree0.coindexGSN]]
      BranchST {} ->
        ["head=" <> renderTokId tree0.headTokBSN | cfg.showHeadInfoRC]
          <> ["headChild=" <> tshow tree0.headChildIxBSN | cfg.showHeadInfoRC]


renderPackedNodePrettyLines :: ForestRenderCfg -> PackedNode -> [Text]
renderPackedNodePrettyLines cfg packed0 =
  case packed0 of
    LeafPN {} ->
      [T.intercalate " " $
        ["LEAF", "cat=" <> renderCat packed0.catLPN]
          <> ["id=" <> renderNodeId packed0.uidLPN | cfg.showNodeIdFRC]
          <> ["tok=" <> renderTokId packed0.tokLPN.uidTK, "form=" <> quoteText packed0.tokLPN.formTK]
          <> ["lemma=" <> quoteText packed0.tokLPN.lemmaTK | cfg.showTokenInfoFRC]
          <> ["pos=" <> renderPos packed0.tokLPN.posTK | cfg.showTokenInfoFRC]
          <> ["span=" <> renderSpan packed0.tokLPN.spanTK | cfg.showSpanFRC]
          <> ["feats=" <> renderFeatMap packed0.featsLPN | cfg.showFeatsFRC && not (M.null packed0.featsLPN)]
          <> ["sem=" <> renderSemExpr sem0 | cfg.showSemFRC, Just sem0 <- [packed0.semLPN]]
      ]
    BranchPN {} ->
      (T.intercalate " " $
        ["BRANCH", "cat=" <> renderCat packed0.catBPN]
          <> ["id=" <> renderNodeId packed0.uidBPN | cfg.showNodeIdFRC]
          <> ["span=" <> renderSpan packed0.spanBPN | cfg.showSpanFRC]
          <> ["alts=" <> tshow (length packed0.altsBPN)]
          <> ["feats=" <> renderFeatMap packed0.featsBPN | cfg.showFeatsFRC && not (M.null packed0.featsBPN)]
          <> ["sem=" <> renderSemExpr sem0 | cfg.showSemFRC, Just sem0 <- [packed0.semBPN]]
      )
        : map ((cfg.indentUnitFRC <>) . renderPackedAltPretty) packed0.altsBPN


renderPackedAltPretty :: PackedAlt -> Text
renderPackedAltPretty alt0 =
  "ALT "
    <> T.intercalate " "
         [ "id=" <> renderAltId alt0.uidPA
         , "headChild=" <> tshow alt0.headChildIxPA
         , "children=" <> renderNodeIdList alt0.childrenPA
         ]


packedNodeDotLines :: ForestRenderCfg -> PackedNode -> [Text]
packedNodeDotLines cfg packed0 =
  case packed0 of
    LeafPN {} ->
      [dotNodeStmt (packedNodeName packed0.uidLPN) (renderPackedNodeDotLabel cfg packed0) "box"]
    BranchPN {} ->
      [dotNodeStmt (packedNodeName packed0.uidBPN) (renderPackedNodeDotLabel cfg packed0) "box"]
        <> concatMap (packedAltDotLines cfg packed0.uidBPN) packed0.altsBPN


packedAltDotLines :: ForestRenderCfg -> NodeId -> PackedAlt -> [Text]
packedAltDotLines _cfg parentUid0 alt0 =
  [dotNodeStmt (packedAltName alt0.uidPA) (renderPackedAltDotLabel alt0) "ellipse"]
    <> [dotEdgeStmt (packedNodeName parentUid0) (packedAltName alt0.uidPA) []]
    <> [ dotEdgeStmt (packedAltName alt0.uidPA) (packedNodeName childUid0)
           [("label", if ix0 == alt0.headChildIxPA then "head" else "")]
       | (ix0, childUid0) <- zip [0 :: Int ..] alt0.childrenPA
       ]


renderPackedNodeDotLabel :: ForestRenderCfg -> PackedNode -> Text
renderPackedNodeDotLabel cfg packed0 =
  case packed0 of
    LeafPN {} ->
      T.intercalate "\n" $
        ["LEAF", renderCat packed0.catLPN]
          <> [renderNodeId packed0.uidLPN | cfg.showNodeIdFRC]
          <> [quoteText packed0.tokLPN.formTK]
          <> ["lemma=" <> quoteText packed0.tokLPN.lemmaTK | cfg.showTokenInfoFRC]
          <> ["pos=" <> renderPos packed0.tokLPN.posTK | cfg.showTokenInfoFRC]
          <> [renderSpan packed0.tokLPN.spanTK | cfg.showSpanFRC]
          <> [renderFeatMap packed0.featsLPN | cfg.showFeatsFRC && not (M.null packed0.featsLPN)]
          <> [renderSemExpr sem0 | cfg.showSemFRC, Just sem0 <- [packed0.semLPN]]
    BranchPN {} ->
      T.intercalate "\n" $
        ["BRANCH", renderCat packed0.catBPN]
          <> [renderNodeId packed0.uidBPN | cfg.showNodeIdFRC]
          <> [renderSpan packed0.spanBPN | cfg.showSpanFRC]
          <> ["alts=" <> tshow (length packed0.altsBPN)]
          <> [renderFeatMap packed0.featsBPN | cfg.showFeatsFRC && not (M.null packed0.featsBPN)]
          <> [renderSemExpr sem0 | cfg.showSemFRC, Just sem0 <- [packed0.semBPN]]


renderPackedAltDotLabel :: PackedAlt -> Text
renderPackedAltDotLabel alt0 =
  T.intercalate "\n"
    [ "ALT"
    , renderAltId alt0.uidPA
    , "headChild=" <> tshow alt0.headChildIxPA
    ]


renderErrList :: ErrorRenderCfg -> (a -> Text) -> [a] -> Text
renderErrList cfg renderOne errs0 =
  case errs0 of
    [] -> "(no errors)"
    _
      | cfg.multilineERC ->
          T.unlines [errPrefix cfg ix0 <> renderOne err0 | (ix0, err0) <- zip [1 :: Int ..] errs0]
      | otherwise ->
          T.intercalate "; " [errPrefix cfg ix0 <> renderOne err0 | (ix0, err0) <- zip [1 :: Int ..] errs0]


errPrefix :: ErrorRenderCfg -> Int -> Text
errPrefix cfg ix0 =
  (if cfg.bulletsERC then "- " else "")
    <> (if cfg.includeOrdinalERC then "[" <> tshow ix0 <> "] " else "")


renderNodeSpanPairs :: [(NodeId, Span)] -> Text
renderNodeSpanPairs pairs0 =
  "["
    <> T.intercalate ", "
         [renderNodeId uidNode0 <> "=" <> renderSpan span0 | (uidNode0, span0) <- pairs0]
    <> "]"


renderCatList :: [Cat] -> Text
renderCatList cats0 =
  "[" <> T.intercalate ", " (map renderCat cats0) <> "]"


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


spanSyn :: SynTree -> Span
spanSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.spanLSN
    GapST {} -> tree0.spanGSN
    BranchST {} -> tree0.spanBSN


featsSyn :: SynTree -> FeatMap
featsSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.featsLSN
    GapST {} -> tree0.featsGSN
    BranchST {} -> tree0.featsBSN


semSyn :: SynTree -> Maybe SemExpr
semSyn tree0 =
  case tree0 of
    LeafST {} -> tree0.semLSN
    GapST {} -> tree0.semGSN
    BranchST {} -> tree0.semBSN


synTreeName :: SynTree -> Text
synTreeName tree0 =
  "st_" <> rawNodeIdText (uidSyn tree0)


packedNodeName :: NodeId -> Text
packedNodeName uidNode0 =
  "pn_" <> rawNodeIdText uidNode0


packedAltName :: AltId -> Text
packedAltName uidAlt0 =
  "pa_" <> rawAltIdText uidAlt0


renderGapKind :: GapKind -> Text
renderGapKind gap0 =
  case gap0 of
    TraceNP -> "trace-np"
    TracePP -> "trace-pp"
    TraceClause -> "trace-clause"
    SilentHead -> "silent-head"


renderNodeIdList :: [NodeId] -> Text
renderNodeIdList uids0 =
  "[" <> T.intercalate ", " (map renderNodeId uids0) <> "]"


renderAngleAttrs :: [Text] -> Text
renderAngleAttrs attrs0 =
  case attrs0 of
    [] -> ""
    _ -> "<" <> T.intercalate ", " attrs0 <> ">"


dotNodeStmt :: Text -> Text -> Text -> Text
dotNodeStmt name0 label0 shape0 =
  name0 <> " [label=" <> dotQuote label0 <> ", shape=" <> shape0 <> "];"


dotEdgeStmt :: Text -> Text -> [(Text, Text)] -> Text
dotEdgeStmt from0 to0 attrs0 =
  from0 <> " -> " <> to0 <> dotAttrs attrs0 <> ";"


dotAttrs :: [(Text, Text)] -> Text
dotAttrs attrs0 =
  case filter (not . T.null . snd) attrs0 of
    [] -> ""
    attrs1 ->
      " ["
        <> T.intercalate ", " [key0 <> "=" <> dotQuote val0 | (key0, val0) <- attrs1]
        <> "]"


indentText :: Text -> Int -> Text
indentText unit0 depth0 = T.replicate depth0 unit0


parensIf :: Bool -> Text -> Text
parensIf cond0 txt0 =
  if cond0 then "(" <> txt0 <> ")" else txt0


renderAtomLike :: Text -> Text
renderAtomLike txt0
  | T.null txt0 = quoteText txt0
  | T.all isAtomChar txt0 = txt0
  | otherwise = quoteText txt0


isAtomChar :: Char -> Bool
isAtomChar ch0 = isAlphaNum ch0 || ch0 `elem` ("_-+.:/" :: String)


quoteText :: Text -> Text
quoteText txt0 = "\"" <> escapeText txt0 <> "\""


jsonQuote :: Text -> Text
jsonQuote txt0 = "\"" <> escapeText txt0 <> "\""


dotQuote :: Text -> Text
dotQuote txt0 = "\"" <> escapeDotText txt0 <> "\""


escapeText :: Text -> Text
escapeText = T.concatMap escapeChar
  where
  escapeChar ch0 =
    case ch0 of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ -> T.singleton ch0


escapeDotText :: Text -> Text
escapeDotText = T.concatMap escapeDotChar
  where
  escapeDotChar ch0 =
    case ch0 of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _ -> T.singleton ch0


rawNodeIdText :: NodeId -> Text
rawNodeIdText (NodeId ix0) = tshow ix0


rawAltIdText :: AltId -> Text
rawAltIdText (AltId ix0) = tshow ix0


tshow :: Show a => a -> Text
tshow = T.pack . show