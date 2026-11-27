-- | Handles running the compiler on a single document and packaging up everything the language server wants to know about it
module Elara.LSP.Check (
    FileSnapshot (..),
    checkDocument,
    ownReports,
) where

import Colog.Core (LogAction (..))
import Effectful (Eff, runEff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, tryError)
import Effectful.Writer.Static.Local (runWriter)
import Relude.Extra (firstF)

import Effectful.Colog (runLogAction)
import Elara.AST.Module (Module (..), Module' (..))
import Elara.AST.Phases.Frontend (Frontend)
import Elara.AST.Phases.Typed (Typed)
import Elara.AST.Region (SourceRegion, unlocated)
import Elara.Data.Pretty (Ann, Doc)
import Elara.Error (ElaraError, ElaraReport, ElaraWarning, dedupeReports, diagnosticReports)
import Elara.LSP.Diagnostics (reportPrimaryFile)
import Elara.ReadFile (FileContents (fileContents))
import Elara.Settings (CompilerSettings (..))
import Elara.SourceFiles (SourceFileOverlay, SourcePath (..))

import Elara qualified
import Elara.Query qualified as Query
import Rock qualified

-- | Everything we learned from compiling one file
data FileSnapshot = FileSnapshot
    { snapshotPath :: FilePath
    -- ^ The path of the file as given to 'checkDocument', which should be canonicalised
    , snapshotText :: Text
    -- ^ The textual contents of the file
    , snapshotReports :: [ElaraReport]
    -- ^ Every error and warning, without duplicates. Some of these may be about other files.
    , snapshotParsed :: Maybe (Module SourceRegion Frontend)
    -- ^ The parsed AST, if we got that far
    , snapshotTyped :: Maybe (Module SourceRegion Typed)
    -- ^ The type-checked AST, if we got that far
    , snapshotBlocker :: Maybe ElaraError
    -- ^ The error that stopped us from fully processing the file, if there was one
    }

-- | The reports that belong in this file's own diagnostics, i.e. reports that match this file, and reports that aren't tied to a specific file
ownReports :: FileSnapshot -> [ElaraReport]
ownReports snapshot =
    filter
        (maybe True (== snapshotPath snapshot) . reportPrimaryFile)
        (snapshotReports snapshot)

-- | Compile one file and everything it imports and collect the results.
checkDocument ::
    CompilerSettings ->
    SourceFileOverlay ->
    -- | The path of the file to check, which should be canonicalised
    FilePath ->
    IO FileSnapshot
checkDocument base overlay path = toSnapshot path <$> compileDocument settings overlay path
  where
    settings = base{mainFile = Just path, dumpTargets = mempty}

-- | What compiling a document produced
data CompileResult = CompileResult
    { compiledText :: Text
    , compiledWarnings :: [ElaraWarning]
    , compiledOutcome :: CompileOutcome
    }

-- | How far compiling a document got
data CompileOutcome
    = -- | The file couldn't be parsed
      ParseFailed ElaraError
    | -- | The file was parsed, but couldn't be type checked
      TypeCheckFailed (Module SourceRegion Frontend) ElaraError
    | -- | The file was parsed and type checked
      Checked (Module SourceRegion Frontend) (Module SourceRegion Typed)
    | -- | An error escaped from outside of any stage
      CompilerFailed ElaraError

-- | Like 'tryError', but without the call stack
tryElara :: Error ElaraError :> es => Eff es a -> Eff es (Either ElaraError a)
tryElara = firstF snd . tryError @ElaraError

{- | Run the compiler on a document, storing any 'ElaraError's in the resultant 'CompileResult'.
Other errors/exceptions are passed to the caller to deal with.
-}
compileDocument :: CompilerSettings -> SourceFileOverlay -> FilePath -> IO CompileResult
compileDocument settings overlay path = do
    (result, warnings) <-
        runEff $
            runWriter @[ElaraWarning] $
                runErrorNoCallStack @ElaraError $
                    runLogAction @_ @(Doc Ann) (LogAction (const pass)) $
                        Elara.withCompilerEnvWithOverlay overlay settings compile
    pure $ case result of
        Left escapedElaraError -> failed warnings escapedElaraError
        Right compiled -> compiled{compiledWarnings = warnings}
  where
    compile = do
        parsed <- tryElara (Rock.fetch (Query.ParsedFile (SourcePath path)))
        outcome <- case parsed of
            Left parseError -> pure (ParseFailed parseError)
            Right ast@(Module _ m) -> do
                typed <- tryElara (Rock.fetch (Query.ModuleByName @Typed (m.moduleName ^. unlocated)))
                pure (either (TypeCheckFailed ast) (Checked ast) typed)
        text <- either (const "") fileContents <$> tryElara (Rock.fetch (Query.GetFileContents (SourcePath path)))
        pure CompileResult{compiledText = text, compiledWarnings = [], compiledOutcome = outcome}

    failed warnings err = CompileResult{compiledText = "", compiledWarnings = warnings, compiledOutcome = CompilerFailed err}

toSnapshot :: FilePath -> CompileResult -> FileSnapshot
toSnapshot path result =
    FileSnapshot
        { snapshotPath = path
        , snapshotText = compiledText result
        , snapshotReports = dedupeReports (concatMap diagnosticReports (compiledWarnings result) <> foldMap diagnosticReports blocker)
        , snapshotParsed = parsed
        , snapshotTyped = typed
        , snapshotBlocker = blocker
        }
  where
    (parsed, typed, blocker) = case compiledOutcome result of
        ParseFailed err -> (Nothing, Nothing, Just err)
        TypeCheckFailed ast err -> (Just ast, Nothing, Just err)
        Checked ast typedAst -> (Just ast, Just typedAst, Nothing)
        CompilerFailed err -> (Nothing, Nothing, Just err)
