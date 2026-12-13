module Main where

import qualified Data.Map.Strict as M
import qualified Data.Text as T

import Syntax.Types
import Syntax.Grammar
import Syntax.Lexicon
import Syntax.Normalize
import Syntax.Parse.Earley
import Syntax.Validate

main :: IO ()
main = do
  let toks0 = johnSawMaryTokens

  putStrLn "== Tokens =="
  print toks0

  putStrLn "\n== Parse =="
  case parseSentResult defaultParseCfg defaultGrammar defaultLexicon toks0 of
    Left err0 -> do
      putStrLn "Parse failed:"
      print err0

    Right parseRes0 -> do
      putStrLn "Parse succeeded."
      putStrLn ("rootCountPR   = " <> show (rootCountPR parseRes0))
      putStrLn ("chartColCount = " <> show (chartColCountPR parseRes0))
      putStrLn ("itemCountPR   = " <> show (itemCountPR parseRes0))

      putStrLn "\n== PackedForest =="
      print (forestPR parseRes0)

      putStrLn "\n== Normalize =="
      case normalizeForest defaultNormalizeCfg (forestPR parseRes0) of
        Left err1 -> do
          putStrLn "Normalization failed:"
          print err1

        Right tree0 -> do
          putStrLn "Normalization succeeded."
          print tree0

          putStrLn "\n== Validate =="
          case validateTree defaultValidateCfg tree0 of
            Left errs0 -> do
              putStrLn "Validation failed:"
              mapM_ print errs0

            Right () -> do
              putStrLn "Validation succeeded."

johnSawMaryTokens :: [Token]
johnSawMaryTokens =
  [ Token
      { uidTK = TokId 0
      , sentTK = SentId 0
      , formTK = T.pack "John"
      , lemmaTK = T.pack "John"
      , posTK = ProperPos
      , featsTK = M.empty
      , spanTK =
          Span
            { charStartSP = 0
            , charEndSP = 4
            , tokStartSP = 0
            , tokEndSP = 1
            }
      }
  , Token
      { uidTK = TokId 1
      , sentTK = SentId 0
      , formTK = T.pack "saw"
      , lemmaTK = T.pack "see"
      , posTK = VerbPos
      , featsTK = M.empty
      , spanTK =
          Span
            { charStartSP = 5
            , charEndSP = 8
            , tokStartSP = 1
            , tokEndSP = 2
            }
      }
  , Token
      { uidTK = TokId 2
      , sentTK = SentId 0
      , formTK = T.pack "Mary"
      , lemmaTK = T.pack "Mary"
      , posTK = ProperPos
      , featsTK = M.empty
      , spanTK =
          Span
            { charStartSP = 9
            , charEndSP = 13
            , tokStartSP = 2
            , tokEndSP = 3
            }
      }
  ]
