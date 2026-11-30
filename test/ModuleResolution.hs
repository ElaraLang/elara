module ModuleResolution (spec) where

import Effectful (runEff)
import Effectful.FileSystem (createDirectoryIfMissing, runFileSystem)
import Effectful.Temporary (runTemporary, withSystemTempDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Syd (Spec, describe, it)

import Common ((<=>))
import Elara.AST.Name (ModuleName (..))
import Elara.Logging (ignoreStructuredDebug)
import Elara.ModuleResolution (findModuleFiles)
import Elara.Settings (CompilerSettings (..), defaultSettings)
import Elara.SourceFiles (SourcePath (..), runSourceFiles)

spec :: Spec
spec = do
    let b = ModuleName ("B" :| [])
        nested = ModuleName ("A" :| ["B"])

    describe "beside the main file" $ do
        it "finds a module" $
            resolves ["B.elr"] b ["B.elr"]
        it "ignores case, returning the name as it is on disk" $
            resolves ["b.elr"] b ["b.elr"]
        it "finds a nested module, ignoring the case of directories" $
            resolves ["a/B.elr"] nested ["a/B.elr"]
        it "finds a flat module" $
            resolves ["A.B.elr"] nested ["A.B.elr"]
        it "finds a mod.elr" $
            resolves ["B/mod.elr"] b ["B/mod.elr"]
        it "finds every file that could be the module" $
            resolves ["B.elr", "B/mod.elr"] b ["B.elr", "B/mod.elr"]
        it "finds nothing for a module that isn't there" $
            resolves ["C.elr", ".hidden/B.elr"] b []
        it "doesn't count a directory as a module" $
            resolves ["B.elr/C.elr"] b []

    describe "source roots" $ do
        it "are all searched" $
            withFiles ["one/B.elr", "two/B.elr"] $ \dir -> do
                found <- find defaultSettings{stdlibDir = dir </> "one", sourceDirs = [dir </> "two"]} b
                found <=> map SourcePath [dir </> "one" </> "B.elr", dir </> "two" </> "B.elr"]
        it "are only searched once, however they are spelled" $
            withFiles ["B.elr"] $ \dir -> do
                found <- find defaultSettings{stdlibDir = dir, sourceDirs = [dir </> "."], mainFile = Just (dir </> "Main.elr")} b
                found <=> [SourcePath (dir </> "B.elr")]
  where
    find settings name =
        runEff . runFileSystem . runSourceFiles mempty $
            ignoreStructuredDebug $
                findModuleFiles settings name

    resolves files name expected =
        withFiles files $ \dir -> do
            found <- find defaultSettings{stdlibDir = dir </> "no-stdlib", mainFile = Just (dir </> "Main.elr")} name
            found <=> map (SourcePath . (dir </>)) expected

withFiles :: [FilePath] -> (FilePath -> IO a) -> IO a
withFiles files act = runEff . runFileSystem . runTemporary $ withSystemTempDirectory "elara-modules" $ \dir -> do
    for_ files $ \file -> do
        createDirectoryIfMissing True (takeDirectory (dir </> file))
        writeFileText (dir </> file) ""
    liftIO (act dir)
