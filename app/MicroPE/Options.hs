-- | This module defines the argument parser used by the entire PE, as
-- well as default values for the configurations.
module MicroPE.Options (Options(..), parseOptions) where

import Options.Applicative

-- | Configuration object that carries the entire config
data Options = Options
    { optHashCons  :: Bool -- ^ Should hash consing be enabled?
    , optCollStats :: Bool -- ^ Should the PE collect statistics as it runs?
    , optLeaveFromUTF8 :: Bool -- ^ Leave fromUTF8 applications during specialisation
    , optVirtualizeArrays :: Bool -- ^ Execute known array operations during specialisation

    , optITLow    :: Int -- ^ Low bound for the int table
    , optITHigh   :: Int -- ^ High bound for the int table

    , optInput    :: FilePath -- ^ Path to the input file to partially evaluate
    , optNameFile :: FilePath -- ^ Path to the .names file that associates the combinator
                              -- labels in the input files to their readable names
    , optBatch    :: Bool -- ^ Read commands from standard input without a prompt
    } deriving Show

optionsP :: Parser Options
optionsP = Options
    <$> switch
          (  long "hash-consing"
          <> help "Enable hash-consing" )
    <*> flag True False
          (  long "dont-collect-statistics"
          <> showDefault
          <> help "Should the partial evaluator collect statistics, such as reduction count and GC count?")
    <*> switch
          (  long "leave-from-utf8"
          <> help "Leave fromUTF8 applications during specialisation" )
    <*> flag True False
          (  long "dont-virtualize-arrays"
          <> help "Leave all array operations in the residual program" )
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
    <*> strOption
          (  long "program"
          <> metavar "FILE"
          <> help "Program to partially evaluate" )
    <*> strOption
          (  long "names"
          <> metavar "FILE"
          <> help "Program to partially evaluate" )
    <*> switch
          (  long "batch"
          <> help "Read REPL commands from standard input" )

-- TODO there should be some checks here, e.g. verifying the bounds of the int table
parseOptions :: IO Options
parseOptions = execParser $ info (optionsP <**> helper)
    (  fullDesc
    <> progDesc "Run the MicroPE evaluator on FILE"
    <> header "micrope - ..." )
