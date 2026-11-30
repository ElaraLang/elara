{-# LANGUAGE TemplateHaskell #-}

-- | Provides access to Elara source files, which may be held in an in-memory overlay (e.g. for LSP unsaved editor buffers) instead of on disk.
module Elara.SourceFiles (
    -- * Paths
    SourcePath (..),
    appendSourcePath,

    -- * Overlays
    SourceFileOverlay,
    overlayFromMap,

    -- * The effect
    SourceFiles,
    runSourceFiles,
    readSource,
    doesSourceFileExist,
    doesSourceDirectoryExist,
    listSourceDirectory,
    canonicalSourcePath,
    canonicalise,
)
where

import Data.List (stripPrefix)
import Effectful (Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.FileSystem (FileSystem)
import Effectful.TH (makeEffect)
import System.FilePath (splitDirectories, (</>))

import Data.HashMap.Strict qualified as HashMap
import Effectful.FileSystem qualified as FileSystem
import Effectful.FileSystem.IO.ByteString qualified as FileSystem

import Elara.Data.Pretty (Pretty (..))

-- | The path of a source file or directory, wrapped for extra type safety
newtype SourcePath = SourcePath {sourceFilePath :: FilePath}
    deriving stock (Generic)
    deriving newtype (Eq, Hashable, Ord, Pretty, Show)

appendSourcePath :: SourcePath -> FilePath -> SourcePath
appendSourcePath (SourcePath directory) name = SourcePath (directory </> name)

{- | A possibly always-empty overlay, a virtual in-memory file system
whose entries always take precedent when using 'SourceFiles' effects
-}
data SourceFileOverlay
    = {- | An immutable always-empty overlay for normal compile runs.
      Untested, but hopefully this will make the normal path avoid a little bit of unnecessary work :)
      -}
      NullOverlay
    | -- | A real in memory file overlay
      RealOverlay !(HashMap SourcePath Text)

overlayFromMap :: HashMap SourcePath Text -> SourceFileOverlay
overlayFromMap files
    | HashMap.null files = NullOverlay
    | otherwise = RealOverlay files

instance Semigroup SourceFileOverlay where
    RealOverlay m1 <> RealOverlay m2 = RealOverlay (m1 <> m2)
    NullOverlay <> r = r
    l <> NullOverlay = l

instance Monoid SourceFileOverlay where
    mempty = NullOverlay

instance One SourceFileOverlay where
    type OneItem SourceFileOverlay = (SourcePath, Text)
    one = RealOverlay . one

{- | Returns all file names directly inside a directory who also have an entry in the overlay.
>>> entriesUnder (SourcePath "src") (fromList [(SourcePath "src/A.elr", "test"), (SourcePath "other.elr", "Not Included"), (SourcePath "src/blah/T.elr", "But this directory is!")])
["blah","A.elr"]
-}
entriesUnder :: SourcePath -> HashMap SourcePath Text -> [FilePath]
entriesUnder (SourcePath directory) files =
    ordNub (mapMaybe childName (HashMap.keys files))
  where
    childName (SourcePath file) =
        stripPrefix (splitDirectories directory) (splitDirectories file) >>= viaNonEmpty head

data SourceFiles :: Effect where
    -- | The contents of a file, if it exists
    ReadSource :: SourcePath -> SourceFiles m (Maybe Text)
    DoesSourceFileExist :: SourcePath -> SourceFiles m Bool
    DoesSourceDirectoryExist :: SourcePath -> SourceFiles m Bool
    -- | The names of the entries in a directory
    ListSourceDirectory :: SourcePath -> SourceFiles m [FilePath]
    -- | See 'canonicalise'
    CanonicalSourcePath :: SourcePath -> SourceFiles m SourcePath

makeEffect ''SourceFiles

{- | Convert a 'SourcePath' to a canonical identification.
This is left up to 'FileSystem.canonicalizePath', and most functions in this module should automatically call this when necessary.
-}
canonicalise :: FileSystem :> es => SourcePath -> Eff es SourcePath
canonicalise (SourcePath path) = SourcePath <$> FileSystem.canonicalizePath path

{- | Run a 'SourceFiles' action by reading from the given 'SourceFileOverlay' first, or the real 'FileSystem' as a fallback.
This first runs 'canonicalise' over the overlay: if the overlay spells the same file in two ways, the exact result used is unspecified (don't do this!)
-}
runSourceFiles :: forall es a. FileSystem :> es => SourceFileOverlay -> Eff (SourceFiles : es) a -> Eff es a
runSourceFiles unresolved action = do
    canonicalisedOverlay <- case unresolved of
        NullOverlay -> pure NullOverlay
        RealOverlay files -> RealOverlay . HashMap.fromList <$> traverse (bitraverse canonicalise pure) (HashMap.toList files)
    interpretSourceFiles canonicalisedOverlay action

interpretSourceFiles :: forall es a. FileSystem :> es => SourceFileOverlay -> Eff (SourceFiles : es) a -> Eff es a
interpretSourceFiles overlay = interpret_ $ \case
    ReadSource path -> readFromOverlayOrDisk path
    DoesSourceFileExist path -> fileExists path
    DoesSourceDirectoryExist path -> directoryExists path
    ListSourceDirectory path -> listEntries path
    CanonicalSourcePath path -> canonicalise path
  where
    readFromOverlayOrDisk :: SourcePath -> Eff es (Maybe Text)
    readFromOverlayOrDisk = case overlay of
        NullOverlay -> readDisk
        RealOverlay files -> \path -> do
            key <- canonicalise path
            maybe (readDisk path) (pure . Just) (HashMap.lookup key files)

    fileExists :: SourcePath -> Eff es Bool
    fileExists = case overlay of
        NullOverlay -> diskFileExists
        RealOverlay files -> \path -> do
            key <- canonicalise path
            if HashMap.member key files then pure True else diskFileExists path

    directoryExists :: SourcePath -> Eff es Bool
    directoryExists = case overlay of
        NullOverlay -> diskDirectoryExists
        RealOverlay files -> \path -> do
            directory <- canonicalise path
            if null (entriesUnder directory files) then diskDirectoryExists path else pure True

    listEntries :: SourcePath -> Eff es [FilePath]
    listEntries = case overlay of
        NullOverlay -> listDisk
        RealOverlay files -> \path -> do
            directory <- canonicalise path
            case entriesUnder directory files of
                [] -> listDisk path
                unsaved -> do
                    -- check the real disk as well, then merge both (with overlay taking priority)
                    exists <- diskDirectoryExists path
                    saved <- if exists then listDisk path else pure []
                    pure (ordNub (saved <> unsaved))

    diskFileExists :: SourcePath -> Eff es Bool
    diskFileExists (SourcePath path) = FileSystem.doesFileExist path

    diskDirectoryExists :: SourcePath -> Eff es Bool
    diskDirectoryExists (SourcePath path) = FileSystem.doesDirectoryExist path

    listDisk :: SourcePath -> Eff es [FilePath]
    listDisk (SourcePath path) = FileSystem.listDirectory path

    readDisk :: SourcePath -> Eff es (Maybe Text)
    readDisk (SourcePath path) = do
        exists <- FileSystem.doesFileExist path
        if exists
            then Just . decodeUtf8 <$> FileSystem.readFile path
            else pure Nothing
