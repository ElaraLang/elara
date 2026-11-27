-- | Finding the file that defines a module
module Elara.ModuleResolution (
    findModuleFiles,
    searchPaths,
) where

import Effectful (Eff, (:>))
import Effectful.FileSystem (FileSystem, doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, (<.>), (</>))

import Data.Text qualified as Text

import Elara.AST.Name (ModuleName (..))
import Elara.Data.Pretty
import Elara.Settings (CompilerSettings (..))

-- | The directories that modules are looked for in
sourceRoots :: CompilerSettings -> [FilePath]
sourceRoots settings =
    [settings.stdlibDir]
        <> settings.sourceDirs
        <> maybeToList (takeDirectory <$> settings.mainFile)

{- | All the paths a module could be, relative to a source root
>>> relativePaths (ModuleName ("A" :| ["B"]))
["A/B.elr","A/B/mod.elr","A.B.elr"]
-}
relativePaths :: ModuleName -> [FilePath]
relativePaths (ModuleName parts) =
    ordNub
        [ nested <.> "elr"
        , nested </> "mod.elr"
        , toString (Text.intercalate "." (toList parts)) <.> "elr"
        ]
  where
    nested = joinPath (toString <$> toList parts)

-- | Every 'sourceRoots', combined with every 'relativePaths' for some module name
searchPaths :: CompilerSettings -> ModuleName -> [FilePath]
searchPaths settings name =
    ordNub (liftA2 (</>) (sourceRoots settings) (relativePaths name))

{- | Find all the files that match a module's name, ignoring case.
More than one value returned from this means the module resolution is ambiguous.

Resulting paths are spelled using the 'sourceRoots' as given (i.e. not changing capitalisation), followed by the names as they are on disk.
-}
findModuleFiles :: FileSystem :> es => CompilerSettings -> ModuleName -> Eff es [FilePath]
findModuleFiles settings name = do
    roots <- distinct (sourceRoots settings)
    foundPaths <- for (liftA2 (,) roots (relativePaths name)) $ \(root, path) -> do
        findIgnoringCase root (splitDirectories path)
    distinct (concat foundPaths)

-- | Remove paths that refer to the same absolute file as an earlier one in the list, based on 'normalise'-ing and 'makeAbsolute'-ing the paths.
distinct :: FileSystem :> es => [FilePath] -> Eff es [FilePath]
distinct paths = do
    keyed <- for paths $
        \path -> (,path) . normalise <$> makeAbsolute path
    pure (snd <$> ordNubOn fst keyed)

{- | Find the files under a path that match the remaining segments, ignoring case.
Every segment must match completely, and all matches are returned spelled exactly as they are on the disk.
For example, @findIgnoringCase "src" ["A", "B.elr"]@ can return @["src\/a\/b.elr", "src\/A\/b.elr"]@, but NOT @"SRC\/A\/B.elr"@,
as the first argument is only used as given.
-}
findIgnoringCase ::
    FileSystem :> es =>
    FilePath -> [FilePath] -> Eff es [FilePath]
findIgnoringCase path [] = do
    isFile <- doesFileExist path
    pure (guard isFile $> path)
findIgnoringCase directory (segment : rest) = do
    exists <- doesDirectoryExist directory
    entries <- if exists then listDirectory directory else pure []
    concat <$> traverse (\entry -> findIgnoringCase (directory </> entry) rest) (sort (filter matches entries))
  where
    matches entry = fold entry == fold segment
    fold = Text.toCaseFold . toText
