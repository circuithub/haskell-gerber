{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Gerber.Evaluate (
  Evaluator (..),
  evaluate,
  EvaluationError (..),
  EvaluationFailure (..),
  describeEvaluationError,
) where

-- base
import Control.Monad ((<=<))
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Monoid (Dual (..), First (..), getLast)

-- containers
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map

-- foldl
import qualified Control.Foldl as Fold

-- gerber
import qualified Gerber.ApertureDefinition as ApertureDefinition
import qualified Gerber.Command as Command
import qualified Gerber.DCodeNumber as DCodeNumber
import qualified Gerber.EncodedDecimal as EncodedDecimal
import qualified Gerber.Evaluate.Edge as Edge
import Gerber.Evaluate.Failure (EvaluationError (..), EvaluationFailure (..), describeEvaluationError)
import qualified Gerber.Evaluate.GraphicsState as GraphicsState
import qualified Gerber.Evaluate.GraphicsState.ApertureEntry as ApertureEntry
import qualified Gerber.Evaluate.GraphicsState.InterpolationMode as InterpolationMode
import qualified Gerber.Evaluate.GraphicsState.StackStream as StackStream
import qualified Gerber.Format as Format
import qualified Gerber.MacroDefinition as MacroDefinition
import qualified Gerber.Mirroring as Mirroring
import qualified Gerber.Movement as Movement
import qualified Gerber.Polarity as Polarity
import qualified Gerber.StepRepeat as StepRepeat
import qualified Gerber.Unit as Unit

-- monoid-extras
import Data.Monoid.Deletable (deleteR, toDeletable, unDelete)

-- mtl
import Control.Monad.State hiding (state)

-- text
import Data.Text (Text)


data Evaluator m = Evaluator
  { line ::
      Polarity.Polarity ->
      ApertureDefinition.ApertureDefinition ->
      (Double, Double) ->
      (Double, Double) ->
      m
  , flash ::
      Polarity.Polarity ->
      ApertureDefinition.ApertureDefinition ->
      m
  , flashMacro ::
      Polarity.Polarity ->
      [MacroDefinition.Primitive MacroDefinition.Exposure Double] ->
      m
  , fillRegion ::
      Polarity.Polarity ->
      (Double, Double) ->
      [Edge.Edge] ->
      m
  , arc ::
      Polarity.Polarity ->
      ApertureDefinition.ApertureDefinition ->
      (Double, Double) ->
      (Double, Double) ->
      (Double, Double) ->
      m
  , translate ::
      Double ->
      Double ->
      m ->
      m
  , mirror :: Mirroring.Mirroring -> m -> m
  , rotate :: Double -> m -> m
  , scale :: Double -> m -> m
  -- ^ The factor is always above 0
  }


{- | The drawing of a gerber's commands, or the first command that could not be evaluated. The
commands after it are not evaluated.
-}
evaluate :: Monoid m => Evaluator m -> Fold.Fold Command.Command (Either EvaluationError m)
evaluate = evaluate' IntSet.empty GraphicsState.initialGraphicsState


-- Strict, so a long gerber builds no chains of thunks.
data Progress m
  = Evaluating !Int !m !(GraphicsState.GraphicsState m)
  | Failed !EvaluationError


-- | Folds with the codes of the block apertures being flashed, which a command inside them may not flash again.
evaluate' :: Monoid m => IntSet.IntSet -> GraphicsState.GraphicsState m -> Evaluator m -> Fold.Fold Command.Command (Either EvaluationError m)
evaluate' flashing initialState evaluator =
  Fold.Fold
    ( \progress command -> case progress of
        Failed _ ->
          progress
        Evaluating number drawing state ->
          case step flashing evaluator state command of
            Left failure ->
              Failed EvaluationError{commandNumber = number, command, failure}
            Right (d, s) ->
              Evaluating (number + 1) (d <> drawing) (state <> s)
    )
    (Evaluating 1 mempty initialState)
    ( \case
        Failed failure -> Left failure
        Evaluating _ drawing _ -> Right drawing
    )


strictPoint :: (Double, Double) -> (Double, Double)
strictPoint (x, y) = x `seq` y `seq` (x, y)


{- Note [Interpolation mode reset after arc commands inside a region]

After G02/G03 arc commands inside a region, the interpolation mode
persisted as CircularCW/CCW. Subsequent D01 commands without I/J offsets
were then incorrectly processed as circular arcs with degenerate
parameters (center at current point, zero-length end vector), producing
undefined direction vectors and garbage arc shapes in the output.

If the interpolation mode is circular but no I/J offsets were
provided, fall back to linear interpolation. D01 without I/J in
circular mode is invalid per the Gerber spec, but occurs in
practice when the mode is not reset after an arc section.
-}

-- Note [Interpolation mode reset after arc commands inside a region]
hasOffset :: Movement.Movement -> Bool
hasOffset to =
  case (Movement.i to, Movement.j to) of
    (Nothing, Nothing) -> False
    _ -> True


step ::
  forall m.
  Monoid m =>
  IntSet.IntSet ->
  Evaluator m ->
  GraphicsState.GraphicsState m ->
  Command.Command ->
  Either EvaluationFailure (m, GraphicsState.GraphicsState m)
step flashing evaluator state
  | not (StackStream.null (GraphicsState.blockApertureStack state)) = \command ->
      case command of
        Command.AB a ->
          pure (abStart a)
        Command.AB_End ->
          abEnd
        _ ->
          pure
            ( mempty
            , mempty{GraphicsState.blockApertureStack = StackStream.add command}
            )
  | otherwise = \case
      Command.FS padding xfmt yfmt ->
        pure
          ( mempty
          , mempty{GraphicsState.coordinateSystem = pure (padding, xfmt, yfmt)}
          )
      Command.AD (DCodeNumber.DCodeNumber n) def -> do
        unit <- units state
        let
          inMM =
            inMillimetres unit

          scaleRectParams params =
            params
              { ApertureDefinition.width =
                  inMM (ApertureDefinition.width params)
              , ApertureDefinition.height =
                  inMM (ApertureDefinition.height params)
              }

          defInMM =
            case def of
              ApertureDefinition.Circle params ->
                ApertureDefinition.Circle
                  params
                    { ApertureDefinition.diameter =
                        inMM (ApertureDefinition.diameter params)
                    }
              ApertureDefinition.Rectangle params ->
                ApertureDefinition.Rectangle (scaleRectParams params)
              ApertureDefinition.Obround params ->
                ApertureDefinition.Obround (scaleRectParams params)
              ApertureDefinition.Polygon params ->
                ApertureDefinition.Polygon
                  params
                    { ApertureDefinition.outerDiameter =
                        inMM (ApertureDefinition.outerDiameter params)
                    , ApertureDefinition.rotation =
                        inMM <$> ApertureDefinition.rotation params
                    , ApertureDefinition.polygonHoleDiameter =
                        inMM <$> ApertureDefinition.polygonHoleDiameter params
                    }
        pure
          ( mempty
          , mempty
              { GraphicsState.apertureDictionary = IntMap.singleton n (ApertureEntry.BasicAperture defInMM)
              }
          )
      Command.MacroAD (DCodeNumber.DCodeNumber n) name arguments -> do
        prim <- lookupEvalMacroInMM state name arguments
        pure
          ( mempty
          , mempty
              { GraphicsState.apertureDictionary = IntMap.singleton n (ApertureEntry.MacroAperture prim)
              }
          )
      Command.D n ->
        pure
          ( mempty
          , mempty{GraphicsState.currentAperture = pure n}
          )
      Command.G04 _ ->
        pure mempty
      Command.MO unit ->
        pure
          ( mempty
          , mempty{GraphicsState.unit = pure unit}
          )
      Command.LP polarity ->
        pure (mempty, mempty{GraphicsState.polarity = pure polarity})
      Command.D01 to
        | inRegion state -> do
            (newPoint, offset) <- moveTo state to
            let
              -- See Note [Interpolation mode reset after arc commands inside a region]
              interp
                | hasOffset to = currentInterpolationMode state
                | otherwise = InterpolationMode.Linear
            pure
              ( mempty
              , mempty
                  { GraphicsState.currentContour =
                      toDeletable
                        ( mempty
                        , let
                            center =
                              let
                                (dx, dy) =
                                  offset
                               in
                                strictPoint (fst currentPoint + dx, snd currentPoint + dy)

                            currentPoint =
                              getCurrentPoint state

                            -- Decoded as added: a region's edges would otherwise each hold the state before them.
                            !edge = case interp of
                              InterpolationMode.Linear ->
                                Edge.Line (strictPoint newPoint)
                              InterpolationMode.CircularCW ->
                                Edge.ArcCW
                                  center
                                  (strictPoint newPoint)
                              InterpolationMode.CircularCCW ->
                                Edge.ArcCCW
                                  center
                                  (strictPoint newPoint)
                           in
                            pure edge
                        )
                  , GraphicsState.currentPoint =
                      pure newPoint
                  }
              )
      Command.D01 to | otherwise -> do
        (_, aperture) <- currentAperture state
        (newPoint, offset) <- moveTo state to
        pure . drawToImageOrStepRepeat $
          case aperture of
            ApertureEntry.MacroAperture _ ->
              mempty
            ApertureEntry.BlockAperture _ ->
              mempty
            ApertureEntry.BasicAperture apertureDefinition ->
              let
                -- See Note [Interpolation mode reset after arc commands inside a region]
                interp
                  | hasOffset to = currentInterpolationMode state
                  | otherwise = InterpolationMode.Linear

                polarity =
                  currentPolarity state

                currentPoint =
                  getCurrentPoint state

                center =
                  let
                    (dx, dy) =
                      offset
                   in
                    (fst currentPoint + dx, snd currentPoint + dy)
               in
                ( case interp of
                    InterpolationMode.Linear ->
                      line
                        evaluator
                        polarity
                        apertureDefinition
                        currentPoint
                        newPoint
                    InterpolationMode.CircularCW ->
                      arc evaluator polarity apertureDefinition newPoint center currentPoint
                    InterpolationMode.CircularCCW ->
                      arc evaluator polarity apertureDefinition currentPoint center newPoint
                , mempty{GraphicsState.currentPoint = pure newPoint}
                )
      Command.D02 to
        | inRegion state -> do
            (newPoint, _) <- moveTo state to
            let
              polarity =
                currentPolarity state
            pure
              ( case unDelete (GraphicsState.currentContour state) of
                  (First (Just start), edges) ->
                    fillRegion evaluator polarity start (toList edges)
                  _ ->
                    mempty
              , mempty
                  { GraphicsState.currentContour =
                      deleteR <> toDeletable (pure newPoint, mempty)
                  , GraphicsState.currentPoint =
                      pure newPoint
                  }
              )
      Command.D02 to -> do
        (newPoint, _) <- moveTo state to
        pure . drawToImageOrStepRepeat $
          ( mempty
          , mempty{GraphicsState.currentPoint = pure newPoint}
          )
      Command.D03 to -> do
        (newPoint, _) <- moveTo state to
        (code@(DCodeNumber.DCodeNumber codeNumber), aperture) <- currentAperture state
        let
          polarity =
            currentPolarity state

          transform = applyTranslation . applyRotation . applyMirror . applyScale
            where
              applyScale = maybe id (scale evaluator) (getLast (GraphicsState.scale state))

              applyMirror = maybe id (mirror evaluator) (getLast (GraphicsState.mirror state))

              applyRotation = maybe id (rotate evaluator) (getLast (GraphicsState.rotate state))

              applyTranslation = uncurry (translate evaluator) newPoint
        drawing <-
          case aperture of
            ApertureEntry.BasicAperture a ->
              pure (flash evaluator polarity a)
            ApertureEntry.MacroAperture a ->
              pure (flashMacro evaluator polarity a)
            ApertureEntry.BlockAperture _
              | IntSet.member codeNumber flashing ->
                  Left (BlockApertureFlashesItself code)
            ApertureEntry.BlockAperture commands ->
              -- From the specification section 4.6.1
              --
              -- If the polarity is dark (LPD) when the block is flashed then the block aperture is inserted as is. If
              -- the polarity is clear (LPC) then the polarity of all objects in the block is toggled (clear becomes
              -- dark, and dark becomes clear). This toggle propagates through all nesting levels.
              let commands'
                    | currentPolarity_ == Just Polarity.Clear = map flipPolarity commands
                    | otherwise = commands

                  currentPolarity_ = getLast (GraphicsState.polarity state)

                  flipPolarity = \case
                    Command.LP Polarity.Dark ->
                      Command.LP Polarity.Clear
                    Command.LP Polarity.Clear ->
                      Command.LP Polarity.Dark
                    a -> a
               in first (InBlockAperture code) (Fold.fold (evaluate' (IntSet.insert codeNumber flashing) state evaluator) commands')
        pure . drawToImageOrStepRepeat $
          ( transform drawing
          , mempty{GraphicsState.currentPoint = pure newPoint}
          )
      Command.G36 ->
        pure
          ( mempty
          , mempty
              { GraphicsState.inRegion =
                  pure True
              , GraphicsState.currentContour =
                  deleteR <> toDeletable (pure (getCurrentPoint state), mempty)
              }
          )
      Command.G37{} ->
        pure . drawToImageOrStepRepeat $
          let
            polarity =
              currentPolarity state
           in
            ( case unDelete (GraphicsState.currentContour state) of
                (First (Just start), edges) ->
                  fillRegion evaluator polarity start (toList edges)
                _ ->
                  mempty
            , mempty
                { GraphicsState.inRegion = pure False
                }
            )
      Command.G74{} ->
        pure mempty
      Command.G75{} ->
        pure mempty
      Command.G01 ->
        pure
          ( mempty
          , mempty
              { GraphicsState.interpolationMode = pure InterpolationMode.Linear
              }
          )
      Command.G02 ->
        pure
          ( mempty
          , mempty
              { GraphicsState.interpolationMode = pure InterpolationMode.CircularCW
              }
          )
      Command.G03 ->
        pure
          ( mempty
          , mempty
              { GraphicsState.interpolationMode = pure InterpolationMode.CircularCCW
              }
          )
      Command.G70 ->
        pure (mempty, mempty{GraphicsState.unit = pure Unit.IN})
      Command.G71 ->
        pure (mempty, mempty{GraphicsState.unit = pure Unit.MM})
      Command.OF a b
        | fromMaybe 0 a == 0 && fromMaybe 0 b == 0 ->
            pure mempty
      Command.AM name definition ->
        pure
          ( mempty
          , (mempty @(GraphicsState.GraphicsState m))
              { GraphicsState.macroDictionary = Map.singleton name definition
              }
          )
      Command.SR movement ->
        flushSR
          ( mempty
          , (mempty @(GraphicsState.GraphicsState m))
              { GraphicsState.stepRepeat = deleteR <> toDeletable (pure movement, mempty)
              }
          )
      Command.SR_End ->
        flushSR
          ( mempty
          , (mempty @(GraphicsState.GraphicsState m))
              { GraphicsState.stepRepeat = deleteR <> toDeletable (mempty, mempty)
              }
          )
      Command.M02 ->
        flushSR mempty
      Command.SF ->
        pure mempty
      Command.MI ->
        pure mempty
      Command.AB a ->
        pure (abStart a)
      Command.AB_End ->
        abEnd
      Command.LM a ->
        pure
          ( mempty
          , mempty{GraphicsState.mirror = pure a}
          )
      Command.LS a
        | a <= 0 ->
            -- the specification requires a scale above 0, and a zero scale cannot be inverted
            Left (ScaleNotPositive a)
      Command.LS a ->
        pure
          ( mempty
          , mempty{GraphicsState.scale = pure a}
          )
      Command.LR a ->
        pure
          ( mempty
          , mempty{GraphicsState.rotate = pure a}
          )
      Command.TF _ ->
        -- Non graphics affecting meta information
        pure mempty
      Command.TA _ ->
        -- Non graphics affecting meta information
        pure mempty
      Command.TO _ _ ->
        -- Non graphics affecting meta information
        pure mempty
      Command.TD _ ->
        -- TODO: This command clears out data from the aperture and object dictionaries
        -- Non graphics affecting meta information
        pure mempty
      Command.LN _ ->
        -- Non graphics affecting meta information
        pure mempty
      Command.OF _ _ ->
        -- From the specification section 7.1.8
        Left OffsetUnsupported
      Command.Deprecated (Command.IN _) ->
        pure mempty
      Command.Deprecated (Command.IP{}) ->
        pure mempty
  where
    abStart a =
      ( mempty
      , mempty{GraphicsState.blockApertureStack = StackStream.push a}
      )

    abEnd =
      case StackStream.top (GraphicsState.blockApertureStack state) of
        Nothing ->
          Left BlockApertureEndWithoutStart
        Just (DCodeNumber.DCodeNumber apertureId, commands) ->
          pure
            ( mempty
            , mempty
                { GraphicsState.apertureDictionary = IntMap.singleton apertureId (ApertureEntry.BlockAperture commands)
                , GraphicsState.blockApertureStack = StackStream.pop
                }
            )

    flushSR next =
      case unDelete (GraphicsState.stepRepeat state) of
        (First (Just movement), Dual drawing) -> do
          unit <- units state
          let
            StepRepeat.StepRepeat{xRepeats, yRepeats, xStep, yStep} =
              movement
          pure
            ( mconcat
                ( do
                    xi <-
                      [1 .. xRepeats]

                    yi <-
                      [1 .. yRepeats]

                    return
                      ( translate
                          evaluator
                          (fromIntegral (xi - 1) * inMillimetres unit xStep)
                          (fromIntegral (yi - 1) * inMillimetres unit yStep)
                          drawing
                      )
                )
                <> fst next
            , snd next
            )
        _ ->
          pure next

    drawToImageOrStepRepeat (drawing, stateChange) =
      case unDelete (GraphicsState.stepRepeat state) of
        (First Nothing, _) ->
          (drawing, stateChange)
        (_, _) ->
          ( mempty
          , stateChange <> (mempty @(GraphicsState.GraphicsState m)){GraphicsState.stepRepeat = toDeletable (mempty, Dual drawing)}
          )


moveTo ::
  GraphicsState.GraphicsState m ->
  Movement.Movement ->
  Either EvaluationFailure ((Double, Double), (Double, Double))
moveTo state to = do
  (padding, xCoordinateSystem, yCoordinateSystem) <-
    maybe (Left CoordinateFormatNotSet) pure (getFirst (GraphicsState.coordinateSystem state))
  unit <- units state
  let
    currentPoint =
      getCurrentPoint state

    decodeCoordElement :: Format.Format -> EncodedDecimal.EncodedDecimal -> Double
    decodeCoordElement fmt =
      inMillimetres unit . EncodedDecimal.decodeEncodedDecimal padding fmt
  pure
    (
      ( maybe
          (fst currentPoint)
          (decodeCoordElement xCoordinateSystem)
          (Movement.x to)
      , maybe
          (snd currentPoint)
          (decodeCoordElement yCoordinateSystem)
          (Movement.y to)
      )
    ,
      ( maybe
          0
          (decodeCoordElement xCoordinateSystem)
          (Movement.i to)
      , maybe
          0
          (decodeCoordElement yCoordinateSystem)
          (Movement.j to)
      )
    )


-- The initial graphics state sets the current point and the polarity, and no command unsets them.
getCurrentPoint :: GraphicsState.GraphicsState m -> (Double, Double)
getCurrentPoint state =
  fromMaybe (0, 0) (getLast (GraphicsState.currentPoint state))


units :: GraphicsState.GraphicsState m -> Either EvaluationFailure Unit.Unit
units state =
  maybe (Left UnitsNotSet) pure (getFirst (GraphicsState.unit state))


inMillimetres :: Fractional a => Unit.Unit -> a -> a
inMillimetres unit x =
  case unit of
    Unit.MM ->
      x
    Unit.IN ->
      x * 25.4


lookupEvalMacroInMM ::
  GraphicsState.GraphicsState m ->
  Text ->
  [Double] ->
  Either EvaluationFailure [MacroDefinition.Primitive MacroDefinition.Exposure Double]
lookupEvalMacroInMM state name arguments = do
  content <- maybe (Left (MacroNotDefined name)) pure (Map.lookup name (GraphicsState.macroDictionary state))
  unit <- units state
  pure (evalMacroInMM unit content arguments)


evalMacroInMM ::
  Unit.Unit ->
  [MacroDefinition.Definition MacroDefinition.Modifier MacroDefinition.Modifier] ->
  [Double] ->
  [MacroDefinition.Primitive MacroDefinition.Exposure Double]
evalMacroInMM unit content arguments = catMaybes $ evalState (traverse go content) initialState
  where
    initialState :: IntMap.IntMap Double
    initialState = IntMap.fromList $ zip [1 ..] arguments

    go ::
      MacroDefinition.Definition MacroDefinition.Modifier MacroDefinition.Modifier ->
      State (IntMap.IntMap Double) (Maybe (MacroDefinition.Primitive MacroDefinition.Exposure Double))
    go = \case
      MacroDefinition.Variable variableName expression -> do
        v <- evalExpresion expression
        modify (IntMap.insert variableName v)
        pure Nothing
      MacroDefinition.Comment _ ->
        pure Nothing
      MacroDefinition.Primitive a ->
        Just <$> (traverse evalExpresion a >>= determineExposure . coordinatesToMM)
      MacroDefinition.InvalidDefinition _ _ ->
        pure Nothing
      where
        determineExposure ::
          MacroDefinition.Primitive MacroDefinition.Modifier Double ->
          State (IntMap.IntMap Double) (MacroDefinition.Primitive MacroDefinition.Exposure Double)
        determineExposure = \case
          MacroDefinition.Circle a ->
            (\exposure -> MacroDefinition.Circle a{MacroDefinition.circleExposure = exposure})
              <$> evalExposure (MacroDefinition.circleExposure a)
          MacroDefinition.VectorLine a ->
            (\exposure -> MacroDefinition.VectorLine a{MacroDefinition.vectorLineExposure = exposure})
              <$> evalExposure (MacroDefinition.vectorLineExposure a)
          MacroDefinition.CenterLine a ->
            (\exposure -> MacroDefinition.CenterLine a{MacroDefinition.centerLineExposure = exposure})
              <$> evalExposure (MacroDefinition.centerLineExposure a)
          MacroDefinition.Outline a ->
            (\exposure -> MacroDefinition.Outline a{MacroDefinition.outlineExposure = exposure})
              <$> evalExposure (MacroDefinition.outlineExposure a)
          MacroDefinition.Polygon a ->
            (\exposure -> MacroDefinition.Polygon a{MacroDefinition.polygonExposure = exposure})
              <$> evalExposure (MacroDefinition.polygonExposure a)
          MacroDefinition.Moire a ->
            pure (MacroDefinition.Moire a)
          MacroDefinition.Thermal a ->
            pure (MacroDefinition.Thermal a)
          where
            evalExposure = pure . toExposure <=< evalExpresion
              where
                toExposure x = if x >= 1 then MacroDefinition.ExposureOn else MacroDefinition.ExposureOff

        coordinatesToMM :: MacroDefinition.Primitive a Double -> MacroDefinition.Primitive a Double
        coordinatesToMM = \case
          MacroDefinition.Circle a ->
            MacroDefinition.Circle (inMM <$> a){MacroDefinition.circleRotation = MacroDefinition.circleRotation a}
          MacroDefinition.VectorLine a ->
            MacroDefinition.VectorLine (inMM <$> a){MacroDefinition.vectorLineRotation = MacroDefinition.vectorLineRotation a}
          MacroDefinition.CenterLine a ->
            MacroDefinition.CenterLine (inMM <$> a){MacroDefinition.centerLineRotation = MacroDefinition.centerLineRotation a}
          MacroDefinition.Outline a ->
            MacroDefinition.Outline (inMM <$> a){MacroDefinition.outlineRotation = MacroDefinition.outlineRotation a}
          MacroDefinition.Polygon a ->
            MacroDefinition.Polygon (inMM <$> a){MacroDefinition.polygonRotation = MacroDefinition.polygonRotation a}
          MacroDefinition.Moire a ->
            MacroDefinition.Moire (inMM <$> a){MacroDefinition.moireRotation = MacroDefinition.moireRotation a}
          MacroDefinition.Thermal a ->
            MacroDefinition.Thermal (inMM <$> a){MacroDefinition.thermalRotation = MacroDefinition.thermalRotation a}
          where
            inMM = inMillimetres unit

        evalExpresion :: MacroDefinition.Modifier -> State (IntMap.IntMap Double) Double
        evalExpresion = \case
          MacroDefinition.Decimal a ->
            pure a
          MacroDefinition.VariableReference i ->
            -- the specification makes an undefined variable 0, section 4.5.4.3
            gets (fromMaybe 0 . IntMap.lookup i)
          MacroDefinition.Parentheses a ->
            evalExpresion a
          MacroDefinition.UnaryPlus a ->
            evalExpresion a
          MacroDefinition.UnaryMinus a ->
            negate <$> evalExpresion a
          MacroDefinition.Plus a b ->
            (+) <$> evalExpresion a <*> evalExpresion b
          MacroDefinition.Minus a b ->
            (-) <$> evalExpresion a <*> evalExpresion b
          MacroDefinition.Multiply a b ->
            (*) <$> evalExpresion a <*> evalExpresion b
          MacroDefinition.Divide a b ->
            (/) <$> evalExpresion a <*> evalExpresion b


currentAperture ::
  GraphicsState.GraphicsState m ->
  Either EvaluationFailure (DCodeNumber.DCodeNumber, ApertureEntry.ApertureEntry)
currentAperture state = do
  code@(DCodeNumber.DCodeNumber aperture) <-
    maybe (Left NoApertureSelected) pure (getLast (GraphicsState.currentAperture state))
  entry <- maybe (Left (ApertureNotDefined code)) pure (IntMap.lookup aperture (GraphicsState.apertureDictionary state))
  pure (code, entry)


currentPolarity :: GraphicsState.GraphicsState m -> Polarity.Polarity
currentPolarity state =
  fromMaybe Polarity.Dark (getLast (GraphicsState.polarity state))


currentInterpolationMode ::
  GraphicsState.GraphicsState m -> InterpolationMode.InterpolationMode
currentInterpolationMode state =
  fromMaybe
    InterpolationMode.Linear
    (getLast (GraphicsState.interpolationMode state))


inRegion :: GraphicsState.GraphicsState m -> Bool
inRegion =
  fromMaybe False . getLast . GraphicsState.inRegion
