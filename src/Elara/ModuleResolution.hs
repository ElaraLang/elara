-- | Finding the file that defines a module
module Elara.ModuleResolution (
    findModuleFiles,
    searchPaths,
) where

import Effectful (Eff, (:>))
import Relude.Extra.Tuple (traverseToFst)
import System.FilePath (joinPath, splitDirectories, takeDirectory, (<.>), (</>))

import Data.Text qualified as Text

import Elara.AST.Name (ModuleName (..))
import Elara.Settings (CompilerSettings (..))
import Elara.SourceFiles (
    SourceFiles,
    SourcePath (..),
    appendSourcePath,
    canonicalSourcePath,
    doesSourceDirectoryExist,
    doesSourceFileExist,
    listSourceDirectory,
 )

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
findModuleFiles :: SourceFiles :> es => CompilerSettings -> ModuleName -> Eff es [SourcePath]
findModuleFiles settings name = do
    roots <- distinct (SourcePath <$> sourceRoots settings)
    foundPaths <- for (liftA2 (,) roots (relativePaths name)) $ \(root, path) -> do
        findIgnoringCase root (splitDirectories path)
    distinct (concat foundPaths)

-- | Remove paths that refer to the same absolute file as an earlier one in the list, based on 'canonicalSourcePath'.
distinct :: SourceFiles :> es => [SourcePath] -> Eff es [SourcePath]
distinct paths = do
    keyed <- for paths (traverseToFst canonicalSourcePath)
    pure (snd <$> ordNubOn fst keyed)

{- | Find the files under a path that match the remaining segments, ignoring case.
Every segment must match completely, and all matches are returned spelled exactly as they are on the disk.
For example, @findIgnoringCase "src" ["A", "B.elr"]@ can return @["src\/a\/b.elr", "src\/A\/b.elr"]@, but NOT @"SRC\/A\/B.elr"@,
as the first argument is only used as given.
-}
findIgnoringCase ::
    SourceFiles :> es =>
    SourcePath -> [FilePath] -> Eff es [SourcePath]
findIgnoringCase path [] = do
    isFile <- doesSourceFileExist path
    pure (guard isFile $> path)
findIgnoringCase directory (segment : rest) = do
    exists <- doesSourceDirectoryExist directory
    entries <- if exists then listSourceDirectory directory else pure []
    concat <$> traverse (\entry -> findIgnoringCase (appendSourcePath directory entry) rest) (sort (filter matches entries))
  where
    matches entry = fold entry == fold segment
    fold = Text.toCaseFold . toText
