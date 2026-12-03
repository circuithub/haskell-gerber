{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

-- diagrams-cairo
import qualified Diagrams.Backend.Cairo

-- diagrams-lib
import qualified Diagrams.Prelude as Diagrams

-- foldl
import qualified Control.Foldl as L

-- gerber
import qualified Gerber.Evaluate as Gerber
import qualified Gerber.Grammar as Gerber

-- gerber-diagrams
import Gerber.Diagrams (gerberToDiagram)

-- optparse-applicative
import qualified Options.Applicative as OptParse

-- rio
import RIO

-- text
import qualified Data.Text as Text
import qualified Data.Text.IO as StrictText


data CLIOptions = CLIOptions
  { gerberFilePaths :: ![FilePath]
  , scale :: !Double
  , outputPath :: !FilePath
  }


cliOptionsParser :: OptParse.Parser CLIOptions
cliOptionsParser = do
  scale <-
    OptParse.option
      OptParse.auto
      ( mconcat
          [ OptParse.long "scale"
          , OptParse.help "The scale of pixels-per-mm"
          , OptParse.value 10
          , OptParse.showDefault
          ]
      )

  outputPath <-
    OptParse.strArgument
      ( mconcat
          [ OptParse.metavar "OUTPUT"
          , OptParse.help "The path to the rendered PNG"
          ]
      )

  gerberFilePaths <-
    some
      ( OptParse.strArgument
          ( mconcat
              [ OptParse.metavar "GERBER"
              , OptParse.help "The path to a Gerber file"
              ]
          )
      )

  return CLIOptions{..}


mainWith :: CLIOptions -> IO ()
mainWith CLIOptions{..} = do
  diagrams <-
    fmap
      catMaybes
      ( traverse
          ( \path -> do
              res <-
                tryAny (StrictText.readFile path)

              case res of
                Left e -> do
                  putStrLn
                    ("Could not parse '" <> path <> "': " <> displayException e)
                  return Nothing
                Right source ->
                  case Gerber.parseGerber source of
                    Left e -> do
                      putStrLn ("Could not parse '" <> path <> "':")
                      putStrLn (displayException e)
                      return Nothing
                    Right commands ->
                      case L.fold (Gerber.evaluate gerberToDiagram) commands of
                        Left e -> do
                          putStrLn ("Could not evaluate '" <> path <> "': " <> Text.unpack (Gerber.describeEvaluationError e))
                          return Nothing
                        Right diagram ->
                          return (Just diagram)
          )
          gerberFilePaths
      )

  let
    d =
      mconcat
        ( zipWith
            (\col -> Diagrams.lc col . Diagrams.fc col)
            (cycle [Diagrams.red, Diagrams.green, Diagrams.blue])
            diagrams
        )

  Diagrams.Backend.Cairo.renderCairo
    outputPath
    (Diagrams.mkWidth (scale * Diagrams.width d))
    (Diagrams.bg Diagrams.white (Diagrams.frame 1.1 d))


main :: IO ()
main = do
  cliOptions <-
    OptParse.execParser (OptParse.info cliOptionsParser mempty)

  mainWith cliOptions
