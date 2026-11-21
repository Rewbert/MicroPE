-- | This module defines the argument parser used by the entire PE, as
-- well as default values for the configurations.
module MicroPE.Options (Options(..), parseOptions) where

import Options.Applicative

-- | Configuration object that carries the entire config
data Options = Options
    { optHashCons  :: Bool -- ^ Should hash consing be enabled?
    , optCountReds :: Bool -- ^ Should the PE count how many reductions it performs?

    , optITLow    :: Int -- ^ Low bound for the int table
    , optITHigh   :: Int -- ^ High bound for the int table

    , optInput    :: FilePath -- ^ Path to the input file to partially evaluate
    } deriving Show

optionsP :: Parser Options
optionsP = Options
    <$> switch
          (  long "hash-consing"
          <> help "Enable hash-consing" )
    <*> flag True False
          (  long "count-reductions"
          <> showDefault
          <> help "Should the partial evaluator count how many reductions it performs?")
    <*> option auto
          (  long "int-table-low"
          <> showDefault
          <> value (-10)
          <> help "Low bound for the int table of constant int nodes")
    <*> option auto
          (  long "int-table-high"
          <> showDefault
          <> value 255
          <> help "High bound for the int table of constant int nodes")
    <*> strArgument
          (  metavar "FILE"
          <> help "Program to partially evaluate" )

-- TODO there should be some checks here, e.g. verifying the bounds of the int table
parseOptions :: IO Options
parseOptions = execParser $ info (optionsP <**> helper)
    (  fullDesc
    <> progDesc "Run the MicroPE evaluator on FILE"
    <> header "micrope - ..." )