-- | The Elara language server protocol (LSP) implementation.
module Elara.LSP (
    runLanguageServer,
    snapshotDiagnostics,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_)
import Control.Exception.Safe (tryAny, tryIO)
import Effectful (runEff)
import Effectful.FileSystem (runFileSystem)
import Language.LSP.Diagnostics (partitionBySource)

import Data.HashMap.Strict qualified as HashMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Language.LSP.Protocol.Message qualified as LSP
import Language.LSP.Protocol.Types qualified as LSP
import Language.LSP.Server qualified as LSP
import Language.LSP.VFS qualified as VFS

import Elara.Data.Pretty (prettyToUnannotatedText)
import Elara.Error (ElaraReport (..), ElaraSeverity (..), diagnosticReports)
import Elara.LSP.Check (FileSnapshot (..), checkDocument, ownReports)
import Elara.LSP.Diagnostics (diagnosticSource, reportFiles, reportLocation, reportToDiagnostic)
import Elara.LSP.Hover (hoverAt)
import Elara.LSP.Position (zeroLSPRange)
import Elara.LSP.Utils (maybeToLspInl)
import Elara.Settings (CompilerSettings (..))
import Elara.SourceFiles (SourcePath (..), canonicalise, overlayFromMap, readSource, runSourceFiles)

data ServerState = ServerState
    { baseSettings :: CompilerSettings
    {- ^ Compiler settings shared by every document.
    The 'mainFile' attribute is 'Nothing' or ignored, since 'checkDocument' checks each document as if it was the main file.
    -}
    , pending :: MVar (Set LSP.NormalizedUri)
    -- ^ documents waiting to be processed
    , wake :: MVar ()
    -- ^ filled when there is something in 'pending'
    , snapshots :: IORef (Map LSP.NormalizedUri FileSnapshot)
    -- ^ the result of the latest check of each open document
    }

-- | Run the language server over stdin/stdout until the client manually quits. Returns the exit code that 'LSP.runServer' returns.
runLanguageServer :: CompilerSettings -> IO Int
runLanguageServer settings = do
    stdlib <- canonicalPath settings.stdlibDir
    sources <- traverse canonicalPath settings.sourceDirs
    st <-
        ServerState settings{stdlibDir = stdlib, sourceDirs = sources}
            <$> newMVar Set.empty
            <*> newEmptyMVar
            <*> newIORef Map.empty
    LSP.runServer (serverDefinition st)

serverDefinition :: ServerState -> LSP.ServerDefinition ()
serverDefinition st =
    LSP.ServerDefinition
        { LSP.defaultConfig = ()
        , LSP.configSection = "elara"
        , LSP.parseConfig = \_ _ -> Right ()
        , LSP.onConfigChange = const pass
        , LSP.doInitialize = \env _ -> do
            _ <- forkIO (LSP.runLspT env (vacuous $ worker st))
            pure (Right env)
        , LSP.staticHandlers = const (handlers st)
        , LSP.interpretHandler = \env -> LSP.Iso (LSP.runLspT env) liftIO
        , LSP.options =
            LSP.defaultOptions
                { LSP.optTextDocumentSync =
                    Just
                        LSP.TextDocumentSyncOptions
                            { _openClose = Just True
                            , _change = Just LSP.TextDocumentSyncKind_Incremental
                            , _willSave = Nothing
                            , _willSaveWaitUntil = Nothing
                            , _save = Just (LSP.InR (LSP.SaveOptions (Just False)))
                            }
                }
        }

handlers :: ServerState -> LSP.Handlers (LSP.LspM ())
handlers st =
    mconcat
        [ LSP.notificationHandler LSP.SMethod_Initialized (const pass) -- do nothing on initialize
        , LSP.notificationHandler LSP.SMethod_TextDocumentDidOpen $ -- process on file open
            \(LSP.TNotificationMessage _ _ (LSP.DidOpenTextDocumentParams (LSP.TextDocumentItem uri _ _ _))) ->
                enqueue st uri
        , LSP.notificationHandler LSP.SMethod_TextDocumentDidChange $ -- the user started typing, start processing, letting LSP library track the file contents
            \(LSP.TNotificationMessage _ _ (LSP.DidChangeTextDocumentParams (LSP.VersionedTextDocumentIdentifier uri _) _)) ->
                enqueue st uri
        , LSP.notificationHandler LSP.SMethod_TextDocumentDidSave $ -- process on file save
            \(LSP.TNotificationMessage _ _ (LSP.DidSaveTextDocumentParams (LSP.TextDocumentIdentifier uri) _)) ->
                enqueue st uri
        , LSP.notificationHandler LSP.SMethod_TextDocumentDidClose $ -- clear cache on file close
            \(LSP.TNotificationMessage _ _ (LSP.DidCloseTextDocumentParams (LSP.TextDocumentIdentifier uri))) ->
                do
                    liftIO $ modifyMVar_ st.pending (pure . Set.delete (LSP.toNormalizedUri uri))
                    modifyIORef' st.snapshots (Map.delete (LSP.toNormalizedUri uri))
                    publish (LSP.toNormalizedUri uri) []
                    wakeWorker st -- closing a file means it gets flushed to disk, so update any other documents with the new info
        , LSP.requestHandler LSP.SMethod_TextDocumentHover $ -- on hover, show hover info
            \(LSP.TRequestMessage _ _ _ (LSP.HoverParams (LSP.TextDocumentIdentifier uri) position _)) respond -> do
                known <- readIORef st.snapshots -- the snapshot should already be present in cache
                respond . Right . maybeToLspInl $
                    Map.lookup (LSP.toNormalizedUri uri) known >>= (`hoverAt` position)
        , LSP.notificationHandler LSP.SMethod_WorkspaceDidChangeConfiguration $ -- nothing to do here, plugin's job to restart server
            const pass
        ]

-- | Queue a document to be checked
enqueue :: ServerState -> LSP.Uri -> LSP.LspM () ()
enqueue st uri = do
    liftIO $ modifyMVar_ st.pending (pure . Set.insert (LSP.toNormalizedUri uri))
    wakeWorker st

wakeWorker :: ServerState -> LSP.LspM () ()
wakeWorker st = void (tryPutMVar st.wake ())

{- | Checks and publishes documents at most every 150ms (we introduce a debounce to prevent redundant work)
This first processes any queued documents in 'pending',
and then any other open document in 'openFiles', since they might import a now-changed doc from 'pending'
-}
worker :: ServerState -> LSP.LspM () Void
worker st = infinitely $ do
    takeMVar st.wake *> liftIO (threadDelay 150_000)
    queued <- liftIO $ modifyMVar st.pending (\queued -> pure (Set.empty, queued))
    open <- Map.keysSet <$> openFiles
    for_ (Set.toList queued <> Set.toList (open Set.\\ queued)) $ \uri -> do
        result <- tryAny (checkAndPublish st uri) -- catch literally any exception, including the compiler crashing
        whenLeft_ result (publishCrash st uri)

-- | Replace whatever we knew about a document with information about the crash that stopped us checking it
publishCrash :: ServerState -> LSP.NormalizedUri -> SomeException -> LSP.LspM () ()
publishCrash st uri exception = whenOpen uri $ do
    modifyIORef' st.snapshots (Map.delete uri)
    publish uri [reportToDiagnostic (const Nothing) report]
  where
    report = ElaraReport ErrorSeverity Nothing ("internal compiler error: " <> fromString (show exception)) [] []

-- | Run an action only if the document hasn't been closed
whenOpen :: LSP.NormalizedUri -> LSP.LspM () () -> LSP.LspM () ()
whenOpen uri action = whenJustM (LSP.getVirtualFile uri) (const action)

insertSnapshot :: MonadIO m => ServerState -> LSP.NormalizedUri -> FileSnapshot -> m ()
insertSnapshot st uri snapshot = liftIO (modifyIORef' st.snapshots (Map.insert uri snapshot))

-- | All the documents that the client currently has open
openFiles :: LSP.LspM () (Map LSP.NormalizedUri VFS.VirtualFile)
openFiles = do
    VFS.VFS entries <- LSP.getVirtualFiles
    pure $ flip Map.mapMaybe entries $ \case
        VFS.Open file -> Just file
        VFS.Closed _ -> Nothing

-- | The canonical path of a possibly in-memory document, if it is a file, otherwise 'Nothing'
documentPath :: MonadIO m => LSP.NormalizedUri -> m (Maybe FilePath)
documentPath uri =
    for (LSP.uriToFilePath (LSP.fromNormalizedUri uri)) (liftIO . canonicalPath)

-- | Canonicalise a 'FilePath' using the 'canonicalise' function for 'SourcePath's
canonicalPath :: FilePath -> IO FilePath
canonicalPath = fmap sourceFilePath . runEff . runFileSystem . canonicalise . SourcePath

-- | The contents of the open documents, including any unsaved changes
openContents :: LSP.LspM () (HashMap SourcePath Text)
openContents = do
    files <- Map.toList <$> openFiles
    contents <- for files $ \(uri, file) ->
        fmap (\p -> (SourcePath p, VFS.virtualFileText file)) <$> documentPath uri
    pure (HashMap.fromList (catMaybes contents))

-- | Check a file and publish its result to the client
checkAndPublish :: ServerState -> LSP.NormalizedUri -> LSP.LspM () ()
checkAndPublish st uri = whenJustM (documentPath uri) $ \path -> do
    unsavedContents <- openContents
    let overlay = overlayFromMap unsavedContents
    snapshot <- liftIO (checkDocument st.baseSettings overlay path)

    -- errors can point into other files (imported modules), and we need their text to turn those into ranges
    let blockerReports =
            -- all reports from the error
            maybe [] diagnosticReports snapshot.snapshotBlocker
        otherFiles =
            -- any _other_ file paths mentioned in the error
            filter (/= path) (ordNub (concatMap reportFiles (snapshot.snapshotReports <> blockerReports)))

    -- the textual contents of the 'otherFiles' as the compiler sees them
    otherTexts <- liftIO . runEff . runFileSystem . runSourceFiles overlay $
        fmap (HashMap.fromList . catMaybes) . for otherFiles $ \otherFilePath -> do
            text <- tryIO (readSource (SourcePath otherFilePath))
            pure ((otherFilePath,) <$> fromRight Nothing text)

    let readFile' other =
            if other == path
                then Just snapshot.snapshotText
                else HashMap.lookup other otherTexts

    -- force the info here so that any exceptions are caught by the worker's tryAny, rather than being thrown during later communication to the client
    diagnostics <- evaluateNF (snapshotDiagnostics readFile' snapshot)

    -- the document could have been closed while it was being checked
    whenOpen uri $ do
        insertSnapshot st uri snapshot
        publish uri diagnostics

-- | Filter the diagnostics that belong in the document that was checked
snapshotDiagnostics ::
    -- | read/lookup a file's content if known
    (FilePath -> Maybe Text) ->
    FileSnapshot ->
    [LSP.Diagnostic]
snapshotDiagnostics readFile' snapshot = mainDiagnostics <> transitiveDiagnostic
  where
    blockerReports = maybe [] diagnosticReports snapshot.snapshotBlocker

    mainDiagnostics = reportToDiagnostic readFile' <$> ownReports snapshot

    -- if we couldn't type check this file because of something in another file, say so,
    -- otherwise the file would look fine while nothing about it works
    transitiveDiagnostic
        | couldNotCheck = [blockedDiagnostic]
        | otherwise = []

    couldNotCheck =
        isNothing (snapshotTyped snapshot)
            && isJust (snapshotBlocker snapshot)
            && any isError (snapshotReports snapshot)
            && not (any isError (ownReports snapshot))

    isError = (== ErrorSeverity) . reportSeverity

    blockedDiagnostic =
        LSP.Diagnostic
            { _range = zeroLSPRange
            , _severity = Just LSP.DiagnosticSeverity_Error
            , _code = Nothing
            , _codeDescription = Nothing
            , _source = Just diagnosticSource
            , _message = "This module could not be checked because of errors in other modules"
            , _tags = Nothing
            , _relatedInformation = Just blockerLocations
            , _data_ = Nothing
            }

    -- point at (some of) the errors that are the real problem
    blockerLocations = mapMaybe blockerLocation (take 10 blockerReports)

    blockerLocation report = do
        location <- reportLocation readFile' report
        pure (LSP.DiagnosticRelatedInformation location (prettyToUnannotatedText (reportMessage report)))

-- | Replace all the diagnostics shown to the client for a document.
publish :: LSP.NormalizedUri -> [LSP.Diagnostic] -> LSP.LspM () ()
publish uri diagnostics
    | null diagnostics = LSP.flushDiagnosticsBySourceAndUri maxDiagnostics (Just diagnosticSource) uri
    | otherwise = LSP.publishDiagnostics maxDiagnostics uri Nothing (partitionBySource diagnostics)
  where
    maxDiagnostics = 100
