# Syntax

**A symbolic NLP library for syntactic analysis, semantic enrichment, and
knowledge-oriented processing in the FUDD ecosystem.**

Syntax provides a typed natural-language processing pipeline for turning
text into increasingly structured linguistic representations:

```text
text
  |
  v
sentence segmentation
  |
  v
tokens + lexical/morphological features
  |
  v
lexical hypotheses
  |
  v
feature-based grammar
  |
  v
Earley parsing
  |
  v
packed parse forest
  |
  v
selected + normalized syntax tree
  |
  +------> structural validation
  |
  +------> dependency relations
  |
  +------> compositional semantics
  |
  `------> downstream knowledge extraction
```

The package is intended to support the NLP and knowledge-management parts of
the FUDD ecosystem, particularly the enrichment of structured documents such
as HBDocs.

Its current implementation concentrates on **English-oriented symbolic NLP**:

- sentence segmentation;
- tokenization;
- heuristic part-of-speech and lemma inference;
- extensible lexical analysis;
- feature structures and unification;
- phrase-structure grammar;
- Earley parsing;
- compact representation of syntactic ambiguity;
- syntax-tree normalization;
- structural and linguistic validation;
- constituency-to-dependency conversion;
- compositional logical semantics; and
- human- and machine-oriented rendering.

Syntax is primarily a **Haskell library**.

The repository also contains a small `syntax` executable that currently
provides application-shell functionality such as version/help handling. The
NLP pipeline itself is currently intended to be used through the library API.

The current package version is:

```text
0.1.0.0
```

---

## Contents

- [Role in the FUDD ecosystem](#role-in-the-fudd-ecosystem)
- [What Syntax is](#what-syntax-is)
- [What Syntax is not](#what-syntax-is-not)
- [Architecture](#architecture)
- [Core linguistic model](#core-linguistic-model)
- [Getting started](#getting-started)
- [A complete analysis example](#a-complete-analysis-example)
- [Tokenization](#tokenization)
- [Lexical analysis](#lexical-analysis)
- [Grammar and feature unification](#grammar-and-feature-unification)
- [Earley parsing](#earley-parsing)
- [Packed parse forests](#packed-parse-forests)
- [Normalization](#normalization)
- [Validation](#validation)
- [Dependency extraction](#dependency-extraction)
- [Semantic interpretation](#semantic-interpretation)
- [Rendering and diagnostics](#rendering-and-diagnostics)
- [Using custom grammars and lexicons](#using-custom-grammars-and-lexicons)
- [Relationship with HBDoc](#relationship-with-hbdoc)
- [Knowledge-graph role](#knowledge-graph-role)
- [Module map](#module-map)
- [Current implementation status](#current-implementation-status)
- [Development priorities](#development-priorities)
- [Repository housekeeping](#repository-housekeeping)
- [License](#license)

---

# Role in the FUDD ecosystem

FUDD knowledge-management systems need to reason about more than document
text.

A document can already have useful structural information:

```text
document
  |
  +-- section
  |    |
  |    +-- paragraph
  |    `-- list
  |
  `-- section
       `-- paragraph
```

but many knowledge operations require structure *inside* those text-bearing
blocks:

```text
"The supplier shall deliver the equipment within thirty days."
                         |
                         v
                 syntactic structure
                         |
              +----------+----------+
              |                     |
         dependency              semantics
          relations                 |
              |                     |
              +----------+----------+
                         |
                         v
              knowledge-oriented facts
```

Syntax is intended to provide that linguistic layer.

A useful separation of responsibilities is:

```text
HBDoc
    document structure
    sections
    paragraphs
    lists
    tables
    provenance
         |
         v
Syntax
    sentences
    tokens
    syntax
    dependencies
    logical semantics
         |
         v
Knowledge processing
    entities
    definitions
    obligations
    conditions
    topics
    relationships
    reusable fragments
```

This separation avoids forcing HBDoc itself to become a natural-language
parser while allowing NLP results to retain a route back to their source
document structure.

---

# What Syntax is

Syntax is currently best described as a:

> **feature-based symbolic NLP toolkit with packed Earley parsing and
> compositional semantics.**

Several properties of that description are important.

## Symbolic

The current implementation uses explicit:

- lexical entries;
- grammatical rules;
- syntactic categories;
- feature structures;
- unification;
- head-child declarations;
- semantic expressions; and
- deterministic linguistic transformations.

There is currently no neural language model, embedding model, statistical
tagger, or trained parser inside the package.

## Feature-based

Grammar and lexical entries carry structured linguistic features.

Examples include:

```text
number
person
gender
tense
mood
finiteness
case
WH status
gap information
voice
clause type
definiteness
subcategorization
lemma
quantification
polarity
```

Grammar rules can contain variables over these features and use unification
to enforce compatibility.

## Ambiguity-preserving

A sentence does not have to be collapsed immediately into a single parse.

The Earley parser constructs a `PackedForest` capable of sharing common
structure between multiple analyses.

A later stage can:

- inspect ambiguity;
- count analyses;
- enumerate alternatives; or
- select alternatives before normalization.

## Semantics-aware

Syntax trees can carry semantic expressions and the semantic interpreter can
compose them into larger logical forms.

The semantic language currently includes:

```text
variables
constants
predicates
function application
lambda abstraction
conjunction
disjunction
negation
implication
universal quantification
existential quantification
definite descriptions
questions
```

This provides a useful bridge between parsing and higher-level
knowledge extraction.

---

# What Syntax is not

Understanding the current scope is as important as understanding the
implemented features.

Syntax is **not currently**:

- a statistical or neural NLP system;
- a general multilingual NLP platform;
- a replacement for large pretrained NLP models;
- a Universal Dependencies implementation;
- an HBDoc integration library;
- a knowledge-graph database;
- an ontology;
- a named-entity recognizer;
- a coreference-resolution system;
- a discourse parser; or
- a complete broad-coverage English grammar.

Some of these are natural downstream or future integrations.

The current package provides the typed linguistic machinery on which those
facilities can be built.

---

# Architecture

The implemented NLP pipeline is divided into explicit stages:

```mermaid
flowchart TD
    A[Text] --> B[Syntax.Tokenize]
    B --> C[Tokens]
    C --> D[Syntax.Lexicon]
    D --> E[Lexical hypotheses]

    G[Syntax.Grammar] --> F[Syntax.Parse.Earley]
    E --> F

    F --> H[PackedForest]

    H --> I[Syntax.Parse.Forest]
    H --> J[Syntax.Normalize]

    J --> K[SynTree]

    K --> L[Syntax.Validate]
    K --> M[Syntax.Dependency]
    K --> N[Syntax.Semantics]

    K --> O[Syntax.Render]
    H --> O
    M --> O

    L --> P[Downstream NLP / Knowledge Processing]
    M --> P
    N --> P
```

The major intermediate representations are:

```text
Text
  |
  v
[Token]
  |
  v
PackedForest
  |
  v
SynTree
  |
  +--> [DepArc]
  |
  `--> SemExpr
```

Each stage has its own:

- configuration type;
- error representation;
- public API; and
- diagnostic facilities.

That separation is intentional.

It allows callers to replace or customize individual stages without
rewriting the entire pipeline.

---

# Core linguistic model

Most shared data structures live in:

```haskell
Syntax.Types
```

## Identifiers

The model distinguishes several identities:

```haskell
SentId
TokId
NodeId
AltId
```

These identify:

```text
sentences
tokens
syntactic nodes
packed alternatives
```

respectively.

Explicit typed identifiers reduce accidental mixing of unrelated integer
domains.

---

## Spans

`Span` records both character and token boundaries:

```haskell
data Span = Span
  { charStartSP :: Int32
  , charEndSP   :: Int32
  , tokStartSP  :: Int32
  , tokEndSP    :: Int32
  }
```

Span information is preserved through parsing and normalization so
linguistic structures can be related back to their original text.

Helpers include operations for:

```text
character width
token width
zero-width detection
containment
span hull construction
```

---

## Part-of-speech model

The current `Pos` type includes:

```text
NounPos
VerbPos
AdjPos
AdvPos
DetPos
PrepPos
PronPos
ProperPos
ConjPos
AuxPos
CompPos
PartPos
NumPos
ModalPos
InterjPos
SymPos
PunctPos
UnknownPos
```

This is a deliberately compact internal POS taxonomy.

It should not be assumed to correspond one-to-one with Penn Treebank,
Universal POS, or another external tag set.

---

## Syntactic categories

The constituency model uses `Cat`:

```text
RootCat
S
CP
NP
NBar
VP
PP
AdjP
AdvP
Det
N
V
P
Conj
ProperN
RelClause
RelPro
WhNP
C
PunctCat
EmptyCat
```

The distinction between POS and syntactic category matters.

For example:

```text
Token POS:     NounPos

Syntax leaf:   N

Projection:    NBar

Phrase:        NP
```

These concepts should not be collapsed into a single tag.

---

## Feature structures

Linguistic features use:

```haskell
type FeatMap = Map FeatKey FeatVal
```

`FeatVal` can itself contain nested structure:

```haskell
AtomF Text
BoolF Bool
IntF Int32
ListF [FeatVal]
StructF (Map FeatKey FeatVal)
```

This makes the feature system more expressive than a flat
`Map Text Text`.

Standard feature keys currently include:

```text
NumberFK
PersonFK
GenderFK
TenseFK
MoodFK
FinFK
CaseFK
WhFK
GapFK
VoiceFK
ClauseTypeFK
DefiniteFK
SubcatFK
LemmaFK
QuantFK
IndexFK
PolarityFK
```

and applications can introduce:

```haskell
CustomFK Text
```

---

## Tokens

A `Token` contains:

```text
token ID
sentence ID
surface form
lemma
part of speech
features
source span
```

This representation is shared by lexical, parsing, dependency, and semantic
processing.

---

## Syntax trees

A normalized syntactic analysis is represented by `SynTree`.

There are three node forms.

### Leaf

A lexical node containing a token:

```text
LeafST
  category
  features
  span
  head token
  optional semantics
  token
```

### Gap

A zero-width or abstract syntactic position:

```text
GapST
  category
  features
  span
  optional semantics
  gap kind
  optional coindex
```

Defined gap kinds currently include:

```text
TraceNP
TracePP
TraceClause
SilentHead
```

### Branch

A constituent:

```text
BranchST
  category
  features
  span
  head-child index
  propagated head token
  optional semantics
  children
```

The explicit head-child relationship is central to later normalization and
dependency extraction.

---

# Getting started

## Requirements

The current Stack configuration uses:

```text
Stackage: LTS 22.44
GHC:      9.6.7
```

and enables:

```yaml
system-ghc: true
```

The core package is relatively self-contained and currently depends on
common Haskell libraries including:

```text
aeson
bytestring
containers
mtl
text
vector
yaml
optparse-applicative
gitrev
```

There are currently no external NLP-model downloads.

---

## Clone

```bash
git clone git@github.com:whatsupfudd/ai_syntax.git
cd ai_syntax
```

## Build

```bash
stack build
```

## Interactive use

For NLP development, the most useful current entry point is:

```bash
stack ghci
```

The library modules can then be imported directly.

---

## The `syntax` executable

The repository also builds:

```text
syntax
```

The executable currently contains only the application shell around:

```text
help
version
```

It does **not yet expose the NLP pipeline through CLI commands**.

The application configuration defaults to:

```text
~/.fudd/syntax/config.yaml
```

and only YAML configuration is currently accepted.

A minimal configuration is:

```yaml
{}
```

The version command can then be invoked using the standard FUDD Stack
convention:

```bash
stack exec -- syntax version
```

The executable should not presently be confused with the primary Syntax
library API.

---

# A complete analysis example

The following demonstrates the intended high-level pipeline using the
library API.

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Text.IO as T

import Syntax.Dependency
import Syntax.Grammar
import Syntax.Lexicon
import Syntax.Normalize
import Syntax.Parse.Earley
import Syntax.Render
import Syntax.Semantics
import Syntax.Tokenize
import Syntax.Validate

main :: IO ()
main = do
  let sentences =
        tokenizeDoc
          defaultTokenizeCfg
          "John saw Mary"

  case sentences of
    [] ->
      putStrLn "No sentence found."

    tokens : _ -> do
      T.putStrLn "== Tokens =="
      T.putStrLn (renderTokens tokens)

      case parseSent
             defaultParseCfg
             defaultGrammar
             defaultLexicon
             tokens of
        Left parseErr ->
          print parseErr

        Right forest -> do
          T.putStrLn "\n== Packed forest =="
          T.putStrLn
            (renderPackedForest
              defaultForestRenderCfg
              forest)

          case normalizeForest
                 defaultNormalizeCfg
                 forest of
            Left normalizeErr ->
              T.putStrLn
                (renderNormalizeErr normalizeErr)

            Right tree -> do
              T.putStrLn "\n== Syntax tree =="
              T.putStrLn
                (renderSynTree
                  defaultRenderCfg
                  tree)

              case validateTree
                     defaultValidateCfg
                     tree of
                Left validationErrs ->
                  T.putStrLn
                    (renderValidateErrs
                      defaultErrorRenderCfg
                      validationErrs)

                Right () -> do
                  T.putStrLn "\nTree is valid."

                  case deriveDepsValidated
                         defaultDepCfg
                         defaultValidateCfg
                         tree of
                    Left depErrs ->
                      mapM_ print depErrs

                    Right deps -> do
                      T.putStrLn "\n== Dependencies =="
                      T.putStrLn
                        (renderDeps deps)

                  case interpretTree
                         defaultSemCfg
                         tree of
                    Left semErr ->
                      print semErr

                    Right sem -> do
                      T.putStrLn "\n== Semantics =="
                      T.putStrLn
                        (renderSemExpr sem)
```

The important point is not the example sentence.

It is the sequence of explicit transformations:

```text
tokenize
   ->
parse
   ->
preserve ambiguity
   ->
select/normalize
   ->
validate
   ->
derive dependencies
   ->
interpret semantics
```

Applications can stop at whichever representation they need.

---

# Tokenization

`Syntax.Tokenize` performs:

```text
document segmentation
token boundary detection
contraction splitting
possessive splitting
punctuation handling
part-of-speech guessing
lemma guessing
basic morphological feature construction
```

The main API includes:

```haskell
segmentText
segmentTextWith

tokenizeDoc
tokenizeDocEither

tokenizeSent
tokenizeSentEither
```

---

## Sentence segmentation

Text is first divided into `TextSpan` values.

A `TextSpan` records:

```text
character start
character end
text
```

Segmentation understands configurable concepts including:

```text
sentence-ending punctuation
blank-line boundaries
semicolon boundaries
non-breaking abbreviations
```

The default tokenizer does **not** split at semicolons but does use blank
lines as boundaries.

---

## Default tokenization behaviour

`defaultTokenizeCfg` currently enables:

```text
contraction splitting
possessive splitting
punctuation tokens
curly-quote normalization
lemma guessing
POS guessing
blank-line sentence boundaries
```

It also carries a set of abbreviations that should not normally terminate a
sentence.

---

## POS inference

The built-in tokenizer uses deterministic heuristics rather than a trained
tagger.

It recognizes closed-class vocabulary such as:

```text
determiners
pronouns
conjunctions
prepositions
complementizers
modals
auxiliaries
```

and combines that with word-shape and suffix heuristics.

Examples include:

```text
-ly           -> likely adverb
-ous          -> likely adjective
-ful
-able
-ive
-ing          -> likely verb
-ed
```

Capitalization can contribute to proper-name detection, while numeric
shapes produce `NumPos`.

Context is used for some ambiguous words such as:

```text
that
which
what
whose
```

This tokenizer is intentionally lightweight.

For high-accuracy production NLP, callers may eventually replace its
heuristic token/POS information with output from a stronger external
analyser while retaining Syntax's later grammar/semantic stages.

---

## Lemmatization

The tokenizer includes lightweight English-oriented lemmatization.

It handles:

- several contraction forms;
- an irregular lemma table;
- plural noun suffixes;
- common verb morphology; and
- basic normalization.

For example, lexical processing can associate:

```text
saw -> see
bought -> buy
laughed -> laugh
```

The mechanism is heuristic rather than a comprehensive morphological
analyser.

---

# Lexical analysis

`Syntax.Lexicon` connects tokens to syntactic and semantic hypotheses.

A `LexEntry` contains:

```text
trigger
syntactic category
feature structure
optional semantics
optional weight
source information
```

---

## Lexical triggers

Entries can be triggered by:

```haskell
SurfaceLT Text
LemmaLT Text
SurfaceSeqLT [Text]
LemmaSeqLT [Text]
```

This means a lexicon can contain both:

```text
single-token entries
multiword entries
surface-form entries
lemma-based entries
```

---

## Lexical provenance

`LexSource` records why an entry was produced.

Current source categories include:

```text
CoreLexiconLS
DomainLexiconLS
SurfaceLookupLS
LemmaLookupLS
MultiwordSurfaceLookupLS
MultiwordLemmaLookupLS
PosFallbackLS
ShapeFallbackLS
UnknownFallbackLS
```

This is important in a knowledge-processing system because a caller can
distinguish:

```text
"this analysis came from an explicit domain lexicon"
```

from:

```text
"this category was guessed from token shape"
```

---

## Built-in lexicon

`defaultLexicon` is assembled from `coreLexiconEntries`.

The current built-in vocabulary covers representative entries from:

```text
determiners
proper names
pronouns
common nouns
adjectives
verbs
prepositions
complementizers
WH forms
conjunctions
multiword forms
```

Its purpose is to make the symbolic pipeline executable and provide a
foundation for development.

It is **not intended to be a broad-coverage English dictionary**.

Domain applications should extend it.

---

## Fallback lexicalization

If no explicit entry exists, Syntax can derive lexical hypotheses using:

```text
token POS
token shape
unknown-word fallback
```

Fallback behaviour is configurable through `LexiconCfg`.

The default configuration enables:

```text
surface lookup
lemma lookup
case-folded lookup
token-feature merging
lemma-feature injection
POS fallback
shape fallback
unknown fallback
multiword matches
deduplication
```

---

## Entry weights

Lexical entries can contain:

```haskell
weightLX :: Maybe Double
```

and grammar rules can also carry weights.

These fields provide a basis for later scoring and disambiguation.

At present, however, they should be considered **metadata rather than a
complete probabilistic parsing model**. The Earley parser does not currently
use them to select a globally best analysis.

---

# Grammar and feature unification

`Syntax.Grammar` defines the phrase-structure grammar.

The major types are:

```haskell
Symbol
RuleSym
Rule
Grammar
```

---

## Grammar symbols

A rule RHS can contain:

```haskell
NonTermSG Cat
LexCatSG Cat
GapSG GapKind
EpsilonSG
```

This representation leaves room for:

```text
non-terminals
lexical categories
gaps
empty elements
```

although not all symbol forms are currently supported by the Earley
executor.

---

## Rules

A grammar rule records:

```text
rule ID
human-readable name
LHS category
LHS features
RHS symbols
head-child index
optional semantic hook
optional weight
```

For example, the declarative-sentence rule is conceptually:

```text
S
 |
 +-- NP[nominative]
 `-- VP[finite]
```

with shared number/person feature variables.

The VP is declared as the syntactic head.

---

## Feature variables

Feature values beginning conceptually with `?` can behave as unification
variables.

For example:

```text
NP[number = ?n, person = ?p]
VP[number = ?n, person = ?p]
```

allows a sentence rule to enforce subject/predicate agreement through the
shared variables.

---

## Unification

The grammar exports operations including:

```haskell
unifyFeatVal
unifyFeatMap
unifyFeatMaps
unifyFeatMapsWithEnv
unifyRuleLhs
unifyRuleItem
```

The unifier supports:

```text
atoms
booleans
integers
lists
nested structures
feature variables
occurs checks
```

Failures are represented explicitly by `UnifyErr`.

Examples include:

```text
missing required feature
category mismatch
feature type mismatch
atom mismatch
list-length mismatch
occurs-check failure
```

This makes failed grammatical constraints inspectable rather than reducing
them to a generic parse failure.

---

## Default grammar

`defaultGrammar` contains a compact English grammar covering representative
structures such as:

```text
root clauses
declarative sentences
imperatives
coordination
WH clauses
complementizer clauses
intransitive verb phrases
transitive verb phrases
noun phrases
noun projections
prepositional phrases
adjective/adverb projections
relative-clause structures
```

It also encodes feature information for:

```text
finiteness
tense
number
person
case
subcategorization
WH status
gap status
clause type
```

This grammar is useful for exercising the architecture.

It should not yet be treated as a complete English grammar.

---

# Earley parsing

`Syntax.Parse.Earley` implements the central parser.

Earley parsing is a useful choice for this project because it naturally
supports:

- context-free style grammar rules;
- ambiguity;
- left-recursive grammar structures;
- chart-based reuse of intermediate work; and
- construction of packed analyses.

Syntax extends the basic grammar-processing problem with feature
compatibility and lexical hypotheses.

---

## Parser API

The main functions are:

```haskell
parseSent

parseSentResult

parseSentDebug
```

The simplest form is:

```haskell
parseSent
  :: ParseCfg
  -> Grammar
  -> Lexicon
  -> [Token]
  -> Either ParseErr PackedForest
```

---

## Parser configuration

`ParseCfg` controls:

```text
allowed start categories
whether partial roots are permitted
whether lexical coverage is required
maximum parser steps
trace collection
```

The default start categories are:

```text
S
CP
```

and the default parser imposes a step limit of:

```text
200000
```

This is useful protection against uncontrolled work while the grammar and
parser are evolving.

---

## Parse diagnostics

`ParseResult` contains more than the forest.

It records:

```text
Earley chart
packed forest
number of roots
number of chart columns
number of chart items
optional trace events
```

Trace events can describe operations such as:

```text
seeding
prediction
advancement
completion
constituent creation
```

This is useful when developing new grammar rules or investigating why a
sentence did not parse.

---

## Current parser limitations

The type system already represents:

```text
explicit gap symbols
epsilon symbols
```

but the Earley implementation currently reports errors for these explicit
grammar-symbol forms.

This means the model is ahead of the executable parser in this area.

Gap-related *features* and gap-oriented syntax/semantic types already exist,
but complete explicit empty-category parsing remains future work.

---

# Packed parse forests

A major design feature of Syntax is that parsing ambiguity is not
immediately discarded.

`Syntax.Parse.Forest` provides a packed forest representation.

---

## Why pack parses?

Consider an ambiguous sentence where several analyses share large amounts of
structure.

Representing each complete tree independently duplicates those common
subtrees.

Instead, Syntax stores:

```text
PackedNode
  |
  +-- shared node information
  |
  +-- alternative 0
  |     `-- child node IDs
  |
  +-- alternative 1
  |     `-- child node IDs
  |
  `-- alternative ...
```

This provides a compact representation of parse alternatives.

---

## Forest types

The central structures are:

```haskell
PackedNode
PackedAlt
PackedForest
```

A packed forest contains:

```text
root node ID
map of node IDs to packed nodes
```

Branches can contain multiple `PackedAlt` values.

---

## Forest construction

`ForestBuilder` supports interning:

```text
leaf nodes
branch alternatives
```

so structurally equivalent material can be reused.

Important operations include:

```haskell
internLeaf
internBranchAlt
finalizeForest
validateForest
```

---

## Analysing ambiguity

The forest module exposes useful inspection functions:

```haskell
ambiguousNodes
forestStats
rootChoices
enumerateAltChoices
analysisCount
analysisCountBounded
```

`ForestStats` reports information such as:

```text
node count
leaf count
branch count
alternative count
ambiguous-node count
maximum alternatives at one node
```

`AmbiguityHotspot` identifies highly ambiguous portions of a parse forest.

This is valuable when developing grammar rules because ambiguity can be
measured rather than merely observed after a tree is chosen.

---

## Selecting an analysis

A particular parse is represented by:

```haskell
type AltChoiceMap = Map NodeId Int
```

This maps an ambiguous node to the alternative index selected for it.

`normalizeWithAlts` can then reconstruct that chosen analysis.

The convenience function:

```haskell
normalizeForest
```

currently chooses the **first alternative** at each packed node.

That behaviour is deterministic but should not be interpreted as
linguistically optimal.

A future ranking stage should use grammar/lexicon weights or another scoring
mechanism to produce an explicit `AltChoiceMap`.

---

# Normalization

The packed forest represents parser output efficiently.

Many downstream consumers instead want one ordinary tree with consistent
derived information.

That is the role of:

```haskell
Syntax.Normalize
```

---

## Normalization pipeline

At a high level:

```text
PackedForest
      |
      v
select alternatives
      |
      v
rebuild SynTree
      |
      v
normalize children
      |
      v
optional unary collapse
      |
      v
recompute spans
      |
      v
propagate heads
      |
      v
propagate selected features
      |
      v
optional punctuation removal
      |
      v
consistency checks
```

---

## Configuration

`NormalizeCfg` controls:

```text
unary-node collapse
punctuation-leaf removal
semantic preservation
strict head checking
coordination rewriting
```

The default configuration:

```text
collapses selected unary projections
keeps punctuation
preserves semantics
performs strict head checks
does not rewrite coordination
```

---

## Unary collapse

Normalization can collapse selected redundant projections.

Current projective relationships include examples such as:

```text
NP -> NBar
VP -> V
CP -> S
RelClause -> S
```

Feature and semantic information is preserved/merged during the operation.

---

## Head propagation

Each branch identifies a head child.

Normalization follows that child to determine the branch's head token.

This creates the bridge between constituency structure and dependency
analysis.

---

## Feature propagation

Selected grammatical features can propagate from a head child to its
projection.

Different categories inherit different feature subsets.

For example, sentence and verb-phrase projections care about features such
as:

```text
finiteness
tense
voice
subcategorization
```

while noun phrases can inherit:

```text
number
person
case
definiteness
WH information
```

---

## Coordination rewriting

`NormalizeCfg` already contains:

```haskell
rewriteCoordCfg
```

but the current implementation of the actual rewrite is a no-op.

It is therefore a reserved extension point rather than a completed
normalization feature.

---

# Validation

Natural-language analysis can produce structures that are locally plausible
but globally inconsistent.

`Syntax.Validate` provides an explicit validation layer for normalized
trees.

Use:

```haskell
validateTree
```

for an `Either` result, or:

```haskell
collectValidationErrs
```

when all detected issues are required.

---

## Validation categories

Validation currently checks several independent concerns.

### Span integrity

Examples:

```text
leaf span matches token span
child lies inside parent span
parent span matches its children
optional child contiguity
gap width constraints
```

### Head integrity

Examples:

```text
valid head-child index
branch head exists
head belongs to the subtree
stored head matches head-child head
leaf head matches leaf token
```

### Lexical compatibility

Leaf categories are checked against token POS values.

For example:

```text
N      <-> noun/pronoun-like POS
V      <-> verb/aux/modal POS
P      <-> preposition/particle POS
AdjP   <-> adjective POS
AdvP   <-> adverb POS
```

### Category structure

Branch category/child shapes are checked for consistency.

### Features

The validator performs feature-related checks, including simple agreement
validation where enabled.

---

## Why validation is a separate stage

Parsing and validation answer different questions.

Parsing asks:

```text
"Can this analysis be constructed from the grammar?"
```

Validation asks:

```text
"Does the resulting normalized structure satisfy the invariants expected by
downstream processing?"
```

Keeping those concerns separate makes diagnostics clearer and allows
validation to be applied to trees produced by sources other than the built-in
Earley parser.

---

# Dependency extraction

`Syntax.Dependency` converts the headed constituency tree into token-level
dependency relations.

The core relation type is:

```haskell
data DepArc = DepArc
  { headTokDA :: TokId
  , depTokDA  :: TokId
  , relDA     :: DepRel
  }
```

---

## Dependency relations

Current relations include:

```text
RootRL
NSubjRL
ObjRL
IObjRL
DetRL
AdjModRL
AdvModRL
PCompRL
PrepRL
RelClauseRL
AuxRL
CompRL
ConjRL
PunctRL
UnknownRL
```

These form Syntax's own internal dependency taxonomy.

They should not yet be assumed to provide strict Universal Dependencies
compatibility.

---

## Constituency-to-dependency conversion

Dependency derivation uses:

```text
constituent category
declared head child
head-token propagation
non-head children
child categories
```

to infer relations.

Examples include:

```text
S
+-- NP       -> nsubj of sentence head
`-- VP       -> head

NP
+-- Det      -> determiner relation
`-- NBar     -> head

VP
+-- V        -> head
`-- NP       -> object relation

PP
+-- P        -> head
`-- NP       -> complement relation
```

Additional logic handles such cases as:

```text
adjectival modification
adverbial modification
coordination
auxiliaries
complementizers
relative clauses
prepositional attachment
punctuation
```

---

## Dependency validation

`deriveDepsValidated` first validates the `SynTree` and then derives
dependencies.

The resulting graph can itself be checked for issues including:

```text
duplicate arcs
self loops
incorrect root count
malformed root arcs
multiple heads for one dependent
```

The default configuration includes a synthetic root token:

```haskell
TokId (-1)
```

and normally emits one `RootRL` arc.

---

# Semantic interpretation

`Syntax.Semantics` performs compositional interpretation of a selected
syntax tree.

The result is:

```haskell
SemExpr
```

---

## Semantic expression language

`SemExpr` supports:

```haskell
VarSE
ConstSE
PredSE
AppSE
LamSE
AndSE
OrSE
NotSE
ImplSE
ForallSE
ExistsSE
DefiniteSE
QuestionSE
```

This is sufficiently expressive to represent a useful first-order /
lambda-calculus-oriented intermediate semantics.

---

## Lexical semantics

Lexical entries may already contain semantic expressions.

A proper name can map to a constant:

```text
John
   ->
john
```

An intransitive verb can behave conceptually like:

```text
laugh
   ->
λx. laugh(x)
```

A transitive verb can behave like:

```text
see
   ->
λy. λx. see(x, y)
```

Determiners can introduce quantificational structure.

For example, the built-in lexicon contains semantic machinery for concepts
corresponding to:

```text
the
a / an
every
```

---

## Compositional semantics

The interpreter combines child semantics according to syntactic structure.

Implemented combinations include representative cases such as:

```text
S  -> NP VP

VP -> V
VP -> V NP

PP -> P NP

NP -> Det NBar

relative clauses
WH clauses
coordination
modifier attachment
```

For a simple sentence such as:

```text
John saw Mary
```

the desired composed meaning is structurally equivalent to:

```text
see(john, mary)
```

rather than just a bag of word meanings.

---

## Quantifiers

The semantic model supports:

```text
existential quantification
universal quantification
definite descriptions
```

allowing noun phrases to contribute genuine compositional structure.

For example, a sentence involving:

```text
every ...
```

can produce a universally quantified expression rather than merely an
entity constant.

---

## Questions and gaps

The semantic subsystem already contains support for:

```text
questions
WH variables
coindexed gap variables
relative-clause interpretation
```

This is architecturally ahead of some parts of the parser.

Explicit gap-symbol parsing is not yet complete, so callers should regard
the full long-distance dependency pipeline as work in progress.

---

## Reduction and simplification

The semantic module provides:

```haskell
betaReduceSem
simplifySemExpr
```

and the default semantic configuration enables beta reduction.

This converts lambda-application structures into more useful normalized
logical forms.

---

# Rendering and diagnostics

`Syntax.Render` turns the internal NLP representations into readable text.

This is especially important for grammar and parser development.

---

## Render styles

Trees and forests support:

```haskell
CompactRS
PrettyRS
DotRS
JsonLikeRS
```

---

## Pretty trees

```haskell
renderSynTreePretty
```

produces an indented tree representation suitable for console diagnostics.

Configuration controls whether output includes:

```text
node IDs
head information
spans
features
semantics
token information
```

---

## Graphviz DOT

```haskell
renderSynTreeDot
```

and:

```haskell
renderPackedForestDot
```

produce Graphviz-oriented output.

For example, a tree can be written to a file and rendered with Graphviz:

```haskell
T.writeFile "tree.dot"
  (renderSynTreeDot defaultRenderCfg tree)
```

followed by:

```bash
dot -Tsvg tree.dot -o tree.svg
```

Graphviz itself is external to the Syntax package.

---

## JSON-like diagnostics

The renderer can also produce JSON-like structural output for trees and
forests.

This is intended as a diagnostic representation.

It should not yet be treated as a versioned serialization contract.

---

## Dependencies

Dependency arcs can be rendered using:

```haskell
renderDeps
```

in a compact form such as:

```text
root(...)
nsubj(...)
obj(...)
```

---

## Errors

Human-readable renderers are supplied for:

```text
normalization errors
validation errors
```

This keeps CLI/development tooling from having to duplicate formatting logic
for those stages.

---

# Using custom grammars and lexicons

The built-in grammar and lexicon are examples and defaults, not architectural
constraints.

A domain application should normally extend one or both.

---

## Custom lexicon

A `Lexicon` can be built with:

```haskell
mkLexicon
```

and extended using:

```haskell
insertLexEntry
insertLexEntries
```

A domain lexicon can introduce terms such as:

```text
legal concepts
financial instruments
engineering terminology
medical terminology
project-specific names
defined terms
multiword expressions
```

while recording:

```haskell
DomainLexiconLS "domain-name"
```

as provenance.

This is particularly relevant to FUDD systems, where many source documents
contain highly specialized terminology.

---

## Custom grammar

Use:

```haskell
mkGrammar
```

to construct a grammar from rules.

Construction validates such properties as:

```text
duplicate rule IDs
empty RHS
invalid head-child indexes
```

Applications can then call the same Earley parser with the custom grammar.

---

## Domain adaptation strategy

For many FUDD applications, a practical extension strategy is:

```text
core tokenizer
      |
      v
general lexicon
      +
domain lexicon
      |
      v
general grammar
      +
small domain grammar extensions
      |
      v
packed parsing
```

This preserves a reusable linguistic core without forcing specialized
concepts into the global grammar.

---

# Relationship with HBDoc

The repository describes Syntax as an NLP component for syntactic/semantic
enrichment and knowledge-graph extension of HBDocs.

That is the intended architectural role.

However, the **current implementation does not yet directly depend on the
HBDoc package**.

There is currently no function such as:

```haskell
analyseHBDoc
```

or:

```haskell
enrichBlock
```

in this repository.

The implemented boundary is currently closer to:

```text
Text
 |
 v
Syntax NLP structures
```

rather than:

```text
HBDoc
 |
 v
enriched HBDoc
```

---

## Intended integration model

A natural future integration is:

```text
HBDoc
 |
 +-- locate text-bearing blocks
 |
 +-- preserve block path / block identity
 |
 v
Syntax.tokenize
 |
 v
sentence analyses
 |
 +-- source character spans
 +-- token spans
 +-- syntax tree
 +-- dependency graph
 `-- semantic expression
 |
 v
HBDoc enrichment / external knowledge layer
```

The important property is traceability.

A derived semantic relation should eventually be able to identify:

```text
document
block
sentence
token/span
syntactic analysis
derivation/provenance
```

from which it originated.

That would connect HBDoc's structural provenance with Syntax's linguistic
provenance.

---

# Knowledge-graph role

The existing project description refers to knowledge-graph extensions such
as:

```text
definitions
obligations
conditions
topics
document relationships
reusable fragments
```

The current Syntax implementation provides important **inputs** to such
graphs:

```text
headed syntax trees
dependency arcs
logical semantic expressions
lexical provenance
source spans
feature structures
```

but it does **not yet define a first-class knowledge-graph fact type or
persistence layer**.

A useful future boundary would therefore be:

```text
Syntax
  |
  +-- SynTree
  +-- DepArc
  `-- SemExpr
         |
         v
semantic/domain extraction
         |
         v
GraphFact
         |
         v
knowledge graph
```

This keeps general linguistic interpretation separate from
domain-specific knowledge extraction.

For example:

```text
"The Supplier shall deliver the Equipment."
```

Syntax should determine linguistic relationships such as:

```text
subject      -> Supplier
predicate    -> deliver
object       -> Equipment
modality     -> shall
```

A legal/domain layer can then decide that these imply something like:

```text
obligor      = Supplier
obligation   = deliver
object       = Equipment
```

The second transformation is domain semantics, not generic English syntax.

Keeping those layers distinct should make both systems easier to test and
reuse.

---

# Module map

## Core NLP

| Module | Responsibility |
| --- | --- |
| `Syntax.Types` | Shared linguistic types: tokens, spans, syntax trees, forests, semantics, dependencies |
| `Syntax.Tokenize` | Sentence segmentation, tokenization, POS/lemma heuristics |
| `Syntax.Lexicon` | Lexical entries, lookup, fallback hypotheses, multiword matching |
| `Syntax.Grammar` | Grammar rules, feature structures, unification, default grammar |
| `Syntax.Parse.Earley` | Feature-aware Earley parser |
| `Syntax.Parse.Forest` | Packed parse-forest construction and ambiguity analysis |
| `Syntax.Normalize` | Forest selection and canonical syntax-tree normalization |
| `Syntax.Validate` | Structural and linguistic tree validation |
| `Syntax.Dependency` | Constituency-to-dependency derivation and validation |
| `Syntax.Semantics` | Compositional logical semantics |
| `Syntax.Render` | Trees, forests, dependencies, semantics, and diagnostics |

---

## Application shell

| Module | Responsibility |
| --- | --- |
| `MainLogic` | Top-level command dispatch |
| `Commands` | Command aggregation |
| `Commands.Help` | Current help placeholder |
| `Commands.Version` | Package/Git version reporting |
| `Options` | Runtime option merging |
| `Options.Cli` | CLI parser |
| `Options.ConfFile` | YAML configuration |
| `Options.Runtime` | Effective runtime configuration |

---

## Reserved infrastructure

| Module | Current status |
| --- | --- |
| `DB.Connect` | Placeholder |
| `DB.Opers` | Placeholder |
| `HttpSup.CorsPolicy` | Placeholder |

These modules originate from the generic FUDD application structure and do
not currently implement Syntax NLP persistence or HTTP services.

---

# Current implementation status

Syntax already contains a coherent end-to-end symbolic NLP core, but it is an
early-stage package.

The distinction between implemented architecture and future scope should
remain visible.

---

## Implemented

The current source contains substantial implementations for:

```text
sentence segmentation
tokenization
English-oriented POS heuristics
English-oriented lemmatization
lexical lookup
fallback lexicalization
multiword lexical matching
feature structures
feature unification
default grammar
Earley chart parsing
packed forests
ambiguity statistics
alternative enumeration
tree normalization
span/head propagation
tree validation
dependency derivation
dependency validation
logical semantics
beta reduction
tree/forest/dependency rendering
Graphviz output
```

---

## Limited / developmental

### Vocabulary coverage

The built-in lexicon is intentionally small.

Fallback lexicalization permits more words to enter the system, but that is
not equivalent to a comprehensive lexicon.

### Grammar coverage

The default grammar demonstrates important structures but is not yet
broad-coverage English.

Real-world text will frequently contain constructions outside its present
coverage.

### POS tagging

POS assignment is heuristic.

It does not have the contextual accuracy of a trained tagging model.

### Morphology

Lemmatization is rule/table-based and intentionally lightweight.

### Parse ranking

Grammar and lexical weights exist, but there is currently no integrated
global parse-ranking algorithm.

The convenience normalizer selects the first alternative.

### Gap execution

Gap-related data types and semantic machinery exist, but explicit `GapSG`
and `EpsilonSG` grammar symbols are currently rejected by the Earley parser.

### Coordination normalization

The configuration exposes coordination rewriting, but its implementation is
currently a no-op.

### Semantic coverage

The semantic interpreter supports a useful collection of common constituent
shapes but can report:

```text
UnsupportedBranchShapeSE
UnsupportedCombinationSE
```

for analyses outside that coverage.

This is preferable to silently inventing a meaning.

### HBDoc integration

Not yet implemented in this package.

### Knowledge-graph extraction

Not yet implemented as a dedicated `GraphFact` or graph-persistence layer.

### Database layer

The exported database modules are currently placeholders.

### CLI NLP interface

The executable does not yet provide commands for tokenizing, parsing,
rendering, or analysing text.

---

# Testing

The package definition declares:

```text
syntax-test
```

but the current:

```text
test/Spec.hs
```

is only a placeholder that reports that the test suite is not yet
implemented.

A separate:

```text
test/SmokeTest.hs
```

contains a useful manually constructed example for:

```text
John saw Mary
```

and demonstrates:

```text
parse
 ->
normalize
 ->
validate
```

but it is not currently invoked by `Spec.hs`.

A proper automated test suite should therefore be treated as a high-priority
next step.

---

# Development priorities

Given the current implementation, a useful development sequence is:

1. establish a real automated regression suite;
2. convert the current smoke pipeline into tests;
3. add tokenizer golden tests;
4. add grammar/unification property tests;
5. build a corpus of accepted/rejected sentence fixtures;
6. add parse-forest ambiguity tests;
7. add deterministic parse-ranking/scoring;
8. expand the core English lexicon and grammar;
9. complete explicit gap/empty-category parsing;
10. complete coordination normalization;
11. strengthen semantic-composition coverage;
12. define a stable NLP result type;
13. create an HBDoc adapter;
14. define provenance-aware extracted graph facts; and
15. connect graph facts to the 0to1,Done knowledge system.

---

## Testing priorities

Particularly useful test groups include:

```text
Tokenize
  sentence segmentation
  offsets
  contractions
  possessives
  punctuation
  irregular lemmas
  POS ambiguity

Lexicon
  surface lookup
  lemma lookup
  fallback ordering
  multiword matching
  domain lexicons

Grammar
  grammar validation
  feature variables
  unification
  occurs check
  agreement

Earley
  intransitive clauses
  transitive clauses
  noun phrases
  PP attachment
  coordination
  ambiguity
  failure diagnostics
  step limits

Forest
  interning
  reachability
  alternative counts
  bounded analysis counting

Normalize
  head propagation
  span recomputation
  unary collapse
  alternative selection

Validate
  invalid spans
  invalid heads
  POS/category mismatches
  agreement

Dependency
  subjects
  objects
  determiners
  modifiers
  PP complements
  root validation

Semantics
  proper names
  transitive predicates
  quantifiers
  modification
  conjunction
  WH constructions
  beta reduction
```

Property testing is especially appropriate for span containment, tree
normalization invariants, feature unification, and forest reconstruction.

---

# Design characteristics

Several design choices are especially useful in the context of FUDD's focus
on security, productivity, performance, and maintainability.

## Explicit intermediate representations

Syntax does not hide the entire NLP process behind:

```haskell
Text -> MagicResult
```

Instead, applications can inspect:

```text
tokens
lexical alternatives
parse forest
selected syntax tree
dependency graph
semantic expression
```

This makes errors easier to diagnose and provides useful boundaries for
caching and testing.

---

## Typed linguistic data

Core concepts such as:

```text
POS
category
feature key
feature value
dependency relation
gap kind
semantic expression
```

are algebraic data types rather than ad-hoc strings.

Custom extension points exist where needed without making the entire model
stringly typed.

---

## Ambiguity is preserved

Ambiguity is a property of natural language.

The packed forest allows Syntax to represent it explicitly instead of
pretending that the first local choice is always correct.

This is particularly important if later stages use:

```text
domain information
document context
LLM judgement
statistical scoring
knowledge-graph consistency
```

to disambiguate.

---

## Validation is first-class

Downstream knowledge extraction should not need to assume that every syntax
tree is internally consistent.

The dedicated validation stage creates an explicit trust boundary.

---

## Rule-based semantics remain inspectable

A semantic result produced by the current interpreter can be traced back
through:

```text
composition rule
syntax structure
lexical semantics
token
source span
```

This is useful for evidence-driven knowledge-management systems where
explainability and provenance matter.

---

## Hybrid NLP is possible

Nothing in the architecture requires every pipeline stage to remain
rule-based forever.

For example:

```text
external POS tagger
       |
       v
Syntax.Token
       |
       v
symbolic parser
       |
       v
packed ambiguity
       |
       +----> statistical/LLM ranker
       |
       v
validated tree
       |
       v
symbolic semantics
```

is a natural future architecture.

The typed intermediate representations make those hybrid approaches easier
than they would be in a monolithic parser.

---

# Repository housekeeping

Several repository metadata items should be updated as Syntax becomes a
first-class FUDD package.

## Repository metadata

`package.yaml` and the generated Cabal file currently refer to the older:

```text
hugdro/syntax
```

repository.

These should be changed to:

```text
whatsupfudd/ai_syntax
```

for:

```text
github
homepage
bug reports
source repository
README reference
```

---

## Package description

The current README accurately identifies the intended direction but is too
short to distinguish:

```text
implemented NLP functionality
```

from:

```text
future HBDoc / graph integration
```

The distinction should remain explicit until those integration modules
exist.

---

## Package/module boundary

The current library exports generic application-shell modules such as:

```text
Commands.*
Options.*
DB.*
HttpSup.*
MainLogic
```

alongside the actual NLP modules.

As the library matures, it may be preferable to make the public package
boundary clearer.

For example, the reusable NLP library could expose only:

```text
Syntax.*
```

while executable/bootstrap modules remain internal.

This would reduce accidental API surface.

---

## Warning policy

The project currently enables several useful GHC warnings but leaves
`-Wall` commented out.

Once the first development phase stabilizes, increasing warning coverage
would be worthwhile.

---

## Versioning

The package is currently:

```text
0.1.0.0
```

which appropriately communicates an unstable early API.

Before moving toward a stable release, the project should define stability
expectations for:

```text
token representation
feature keys
grammar representation
forest representation
normalized tree
dependency taxonomy
semantic expression language
HBDoc integration
graph facts
```

---

# Suggested architectural direction

The current implementation already provides most of the layers required for
a strong FUDD NLP subsystem.

A useful long-term architecture is:

```text
                         HBDoc
                           |
                           v
                  block/sentence adapter
                           |
                           v
+------------------------------------------------------+
|                     Syntax                           |
|                                                      |
| tokenizer -> lexicon -> grammar -> packed parser    |
|                              |                       |
|                              v                       |
|                       disambiguation                 |
|                              |                       |
|                              v                       |
|                  normalized/validated tree           |
|                       /             \                |
|                      v               v               |
|                dependencies      semantics           |
+----------------------+---------------+---------------+
                       |               |
                       +-------+-------+
                               |
                               v
                     domain interpretation
                               |
                               v
                           GraphFact
                               |
                               v
                    hierarchical knowledge graph
```

The critical boundary is between:

```text
general linguistic facts
```

and:

```text
domain interpretation
```

Syntax should remain responsible for the former.

Legal, financial, technical, medical, project-management, and other vertical
packages can then specialize the latter without each rebuilding a parser.

That separation should allow Syntax to become a reusable NLP substrate
across the FUDD ecosystem.

---

# License

The package metadata declares Syntax under the **BSD-3-Clause** license.

See the repository's `LICENSE` file for the authoritative licensing terms.