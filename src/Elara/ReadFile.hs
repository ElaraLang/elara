module Elara.ReadFile (FileContents (FileContents, fileContents), ReadFileError, ModulePathError (..), runGetFileContentsQuery, getInputFiles) where

import Effectful (Eff, (:>))
import Effectful.Error.Static (Error)

import Data.HashSet qualified as HashSet

import Elara.AST.Name (ModuleName)
import Elara.Data.Pretty
import Elara.Error
import Elara.Settings
import Elara.SourceFiles
import Print (showPretty)

import Elara.Data.Pretty.Styles qualified as Style
import Elara.Error.Codes qualified as Codes

data ReadFileError
    = DecodeError !FilePath !UnicodeException
    | FileNotFound !FilePath
    deriving (Show)

data ModulePathError
    = ModuleNotFound !ModuleName ![FilePath]
    | MultipleModulePaths !ModuleName ![FilePath]
    deriving (Show)

instance Exception ReadFileError

instance ElaraDiagnostic ReadFileError where
    diagnosticMessage (DecodeError path _) = "Couldn't read file " <> pretty path
    diagnosticMessage (FileNotFound path) = "File not found: " <> Style.bold (Style.moduleName (pretty path))
    diagnosticCode (DecodeError _ _) = Just Codes.fileReadError
    diagnosticCode (FileNotFound _) = Just Codes.fileNotFound
    diagnosticMarkers _ = []
    diagnosticNotes _ = []

instance Exception ModulePathError

instance ElaraDiagnostic ModulePathError where
    diagnosticMessage (ModuleNotFound mn _) = "Module not found: " <> pretty mn
    diagnosticMessage (MultipleModulePaths mn _) = "Multiple paths found for module: " <> pretty mn
    diagnosticCode (ModuleNotFound _ _) = Just Codes.fileNotFound
    diagnosticCode (MultipleModulePaths _ _) = Just Codes.ambiguousModulePath
    diagnosticMarkers _ = []
    diagnosticNotes (ModuleNotFound _ paths) = [Elara.Error.Note $ "Looked in: " <> pretty (showPretty paths)]
    diagnosticNotes (MultipleModulePaths _ paths) = [Elara.Error.Note $ "Found in: " <> pretty (showPretty paths)]

instance Pretty ReadFileError where
    pretty = diagnosticMessage

instance Pretty ModulePathError where
    pretty = diagnosticMessage

getInputFiles :: SourceFiles :> es => CompilerSettings -> Eff es (HashSet SourcePath)
getInputFiles settings = do
    let stdlibDir = SourcePath settings.stdlibDir
    stdlib <- fmap (appendSourcePath stdlibDir) <$> listSourceDirectory stdlibDir
    let source = SourcePath (fromMaybe "source.elr" settings.mainFile)

    pure $ HashSet.fromList (stdlib <> [source])

runGetFileContentsQuery ::
    ( SourceFiles :> es
    , Error ElaraError :> es
    , HasCallStack
    ) =>
    SourcePath -> Eff es FileContents
runGetFileContentsQuery path@(SourcePath fp) =
    readSource path >>= \case
        Nothing -> throwElaraError $ FileNotFound fp
        Just contents -> pure $ FileContents fp contents

data FileContents = FileContents
    { filePath :: !FilePath
    , fileContents :: !Text
    }
    deriving (Eq, Generic, Ord, Show)

instance Hashable FileContents
