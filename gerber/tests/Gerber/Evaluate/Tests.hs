{-# LANGUAGE OverloadedStrings #-}

module Gerber.Evaluate.Tests (tests) where

-- base
import Data.Monoid (Sum (Sum))

-- gerber
import Gerber.Evaluate (Evaluator (..), describeEvaluationError, evaluate)
import Gerber.Grammar (foldGerber)

-- hedgehog
import Hedgehog (property, withTests, (===))

-- megaparsec
import Text.Megaparsec (errorBundlePretty)

-- tasty
import Test.Tasty (TestTree, testGroup)

-- tasty-hedgehog
import Test.Tasty.Hedgehog (testProperty)

-- text
import Data.Text (Text)
import qualified Data.Text as Text


tests :: TestTree
tests =
  testGroup
    "Gerber.Evaluate.Tests"
    [ example "draws and flashes" (Right 2) $
        header <> ["%ADD10C,0.1*%", "D10*", "X0Y0D02*", "X1000Y0D01*", "X0Y0D03*"]
    , example "a draw before an aperture is selected" (Left "Command 5 draws or flashes before any aperture is selected.") $
        header <> ["%ADD10C,0.1*%", "X0Y0D02*", "X1000Y0D01*"]
    , example "an aperture that is not defined" (Left "Command 5 uses aperture D11, which is not defined.") $
        header <> ["%ADD10C,0.1*%", "D11*", "X0Y0D03*"]
    , example "an aperture before the units" (Left "Command 2 uses a size or coordinate before the units are set.") $
        ["%FSLAX26Y26*%", "%ADD10C,0.1*%", "%MOMM*%"]
    , -- the specification makes an undefined variable 0
      example "a macro variable that is not defined" (Right 1) $
        header <> ["%AMDONUT*", "1,1,$1,0,0*", "1,0,$2,0,0*%", "%ADD10DONUT,0.5*%", "D10*", "X0Y0D03*"]
    , example "a failure inside a block aperture" (Left "Command 8 flashes block aperture D20, whose command 2 uses aperture D11, which is not defined.") $
        header <> ["%ABD20*%", "D11*", "X0Y0D03*", "%AB*%", "D20*", "X0Y0D03*"]
    , example "a block aperture that flashes itself" (Left "Command 8 flashes block aperture D20, whose command 2 flashes block aperture D20 from inside itself.") $
        header <> ["%ABD20*%", "D20*", "X0Y0D03*", "%AB*%", "D20*", "X0Y0D03*"]
    , example "a zero scale" (Left "Command 3 scales by 0.0, but a scale must be above 0.") $
        header <> ["%LS0*%"]
    , -- an omitted axis is a zero offset
      example "an offset of zero" (Right 0) $
        header <> ["%OFA0*%"]
    ]
  where
    header = ["%FSLAX26Y26*%", "%MOMM*%"]


-- | The number of draws and flashes in a gerber, or why it could not be evaluated.
example :: String -> Either Text Int -> [Text] -> TestTree
example name expected commands =
  testProperty name . withTests 1 . property $
    case foldGerber (evaluate counter) (Text.unlines (commands <> ["M02*"])) of
      Left parseError -> fail (errorBundlePretty parseError)
      Right outcome -> either (Left . describeEvaluationError) (\(Sum n) -> Right n) outcome === expected


counter :: Evaluator (Sum Int)
counter =
  Evaluator
    { line = \_ _ _ _ -> Sum 1
    , flash = \_ _ -> Sum 1
    , -- showing the primitives evaluates their modifiers
      flashMacro = \_ primitives -> length (show primitives) `seq` Sum 1
    , fillRegion = \_ _ _ -> Sum 1
    , arc = \_ _ _ _ _ -> Sum 1
    , translate = \_ _ -> id
    , mirror = const id
    , rotate = const id
    , scale = const id
    }
