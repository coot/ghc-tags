{-# LANGUAGE ApplicativeDo #-}
module GhcTags.Config.Args where

import Data.Version
import Options.Applicative

import GhcTags.Config.Project
import GhcTags.Ghc (DerivedInstances (..), Filter (..), PatternMatches (..))
import GhcTags.Tag
import Paths_ghc_tags_cli (version)

defaultOutputFile :: TAG_KIND -> FilePath
defaultOutputFile CTAG = "tags"
defaultOutputFile ETAG = "TAGS"

-- | Get source paths from the configuration file or command line arguments.
data SourcePaths
  = SourceArgs [FilePath]
  | ConfigFile (Maybe FilePath)
    -- ^ 'Nothing' without the @--config@ option.
  deriving Show

data Args = Args
  { aTagType          :: TAG_KIND
  , aTagFile          :: FilePath
  , aThreads          :: Int
  , aSourcePaths      :: SourcePaths
  , aExModeSearch     :: Bool
  , aPatternMatches   :: PatternMatches
  , aDerivedInstances :: DerivedInstances
  , aExportedOnly     :: Bool
  , aNoLocals         :: Bool
  , aFilter           :: Filter
  , aQualified        :: Bool
  } deriving Show

argsParser :: Int -> Parser Args
argsParser defaultThreads = do
  aTagType          <- ctags <|> etags
  aTagFile0         <- tagFile
  aThreads          <- threads
  aSourcePaths      <- (SourceArgs <$> sourcePaths) <|> (ConfigFile <$> configFile)
  aExModeSearch     <- exModeSearch
  aPatternMatches   <- patternMatches
  aDerivedInstances <- derivedInstances
  aExportedOnly     <- exportedOnly
  aNoLocals         <- noLocals
  aFilter           <- noFilter
  aQualified        <- qualified
  pure $ Args { aTagFile = if null aTagFile0
                           then defaultOutputFile aTagType
                           else aTagFile0
              , ..
              }
  where
    ctags :: Parser TAG_KIND
    ctags = flag' CTAG $ long "ctags"
                      <> short 'c'
                      <> help "Generate ctags"

    etags :: Parser TAG_KIND
    etags = flag' ETAG $ long "etags"
                      <> short 'e'
                      <> help "Generate etags"

    tagFile :: Parser FilePath
    tagFile = strOption $ short 'f'
                       <> short 'o'
                       <> metavar "FILE"
                       <> help "Output file"
                       <> value ""
                       <> showDefaultWith (const "TAGS (etags) or tags (ctags)")

    configFile :: Parser (Maybe FilePath)
    configFile = option (Just <$> str) $ long "config"
                                      <> metavar "FILE"
                                      <> value Nothing
                                      <> showDefaultWith (const defaultConfigFile)
                                      <> help "Configuration file"

    threads :: Parser Int
    threads = option auto $ long "threads"
                         <> short 'j'
                         <> metavar "NUMBER"
                         <> value defaultThreads
                         <> showDefault
                         <> help "Number of threads to use"

    sourcePaths :: Parser [FilePath]
    sourcePaths = some . argument str $ metavar "<source paths...>"

    exModeSearch :: Parser Bool
    exModeSearch = switch $ long "ex-mode-search"
                         <> help "Use Ex mode commands instead of line numbers (ctags)"

    patternMatches :: Parser PatternMatches
    patternMatches = flag ExcludePatternMatches IncludePatternMatches
       $ long "pattern-matches"
      <> short 'p'
      <> help "Also tag constructors and pattern synonyms matched by patterns"

    derivedInstances :: Parser DerivedInstances
    derivedInstances = flag ExcludeDerivedInstances IncludeDerivedInstances
       $ long "derived-instances"
      <> short 'D'
      <> help "Also tag instances from deriving clauses and standalone deriving declarations"

    exportedOnly :: Parser Bool
    exportedOnly = switch $ long "exported-only"
                         <> short 'x'
                         <> help "Only generate tags for exported declarations"

    noLocals :: Parser Bool
    noLocals = switch $ long "no-locals"
                     <> short 'L'
                     <> help "Exclude bindings nested inside declarations"

    noFilter :: Parser Filter
    noFilter = flag RemoveTerms RetainAll
       $ long "no-filter"
      <> short 'F'
      <> help "Retain both signatures and definitions instead of filtering redundant tags"

    qualified :: Parser Bool
    qualified = switch $ long "qualified"
                      <> short 'q'
                      <> help "Also generate names qualified by the defining module"

parseArgs :: Int -> [String] -> IO Args
parseArgs defaultThreads = handleParseResult . execParserPure defaultPrefs opts
  where
    opts = info
      (argsParser defaultThreads <**> defaultConfigFlag <**> versionFlag <**> helper)
      fullDesc

    defaultConfigFlag = infoOption (ppProjectConfig defaultProjectConfig)
       $ long "default"
      <> help "Show a default configuration file"

    versionFlag = infoOption (showVersion version)
       $ long "version"
      <> help "Show version"
