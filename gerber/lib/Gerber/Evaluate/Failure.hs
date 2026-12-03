{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Gerber.Evaluate.Failure (
  EvaluationError (..),
  EvaluationFailure (..),
  describeEvaluationError,
) where

-- gerber
import qualified Gerber.Command as Command
import qualified Gerber.DCodeNumber as DCodeNumber

-- text
import Data.Text (Text)
import qualified Data.Text as Text


-- | A command that could not be evaluated.
data EvaluationError = EvaluationError
  { commandNumber :: !Int
  {- ^ The command's position among the parsed commands, counting from 1, or among a block
  aperture's commands inside 'InBlockAperture'. A word such as @G01X0Y0D01*@ is two commands.
  -}
  , command :: !Command.Command
  , failure :: !EvaluationFailure
  }
  deriving (Eq, Show)


-- | Why a command could not be evaluated.
data EvaluationFailure
  = -- | A draw or flash before any aperture is selected
    NoApertureSelected
  | ApertureNotDefined !DCodeNumber.DCodeNumber
  | MacroNotDefined !Text
  | -- | A size or coordinate before the MO command
    UnitsNotSet
  | -- | A coordinate before the FS command
    CoordinateFormatNotSet
  | BlockApertureEndWithoutStart
  | -- | A non-zero offset; OF is deprecated, and we do not apply it
    OffsetUnsupported
  | -- | An LS scale of zero or less, which the specification does not allow
    ScaleNotPositive !Double
  | -- | A block aperture flashed, directly or through another, from inside itself
    BlockApertureFlashesItself !DCodeNumber.DCodeNumber
  | -- | A flash of a block aperture whose own commands could not be evaluated
    InBlockAperture !DCodeNumber.DCodeNumber !EvaluationError
  deriving (Eq, Show)


-- | A sentence for a person, naming the command by its position.
describeEvaluationError :: EvaluationError -> Text
describeEvaluationError = describe "Command"
  where
    describe noun EvaluationError{commandNumber, failure} = noun <> " " <> tshow commandNumber <> " " <> describeFailure failure
    describeFailure = \case
      NoApertureSelected -> "draws or flashes before any aperture is selected."
      ApertureNotDefined code -> "uses aperture " <> dcode code <> ", which is not defined."
      MacroNotDefined name -> "uses aperture macro " <> name <> ", which is not defined."
      UnitsNotSet -> "uses a size or coordinate before the units are set."
      CoordinateFormatNotSet -> "uses a coordinate before the coordinate format is set."
      BlockApertureEndWithoutStart -> "ends a block aperture that was not started."
      OffsetUnsupported -> "offsets the image with the deprecated OF command, which is not supported."
      ScaleNotPositive factor -> "scales by " <> tshow factor <> ", but a scale must be above 0."
      BlockApertureFlashesItself code -> "flashes block aperture " <> dcode code <> " from inside itself."
      InBlockAperture code inner -> "flashes block aperture " <> dcode code <> ", whose " <> describe "command" inner
    dcode (DCodeNumber.DCodeNumber n) = "D" <> tshow n
    tshow :: Show a => a -> Text
    tshow = Text.pack . show
