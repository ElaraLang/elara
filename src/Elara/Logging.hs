{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}

module Elara.Logging (
    -- * Co-log RichMessage Integration
    ElaraMessage (..),
    LogLevel (..),

    -- * Configuration
    LogConfig (..),
    defaultLogConfig,
    getLogConfigFromEnv,

    -- * Structured Debug Effect
    StructuredDebug,

    -- * Basic Logging Functions
    logDebug,
    logInfo,
    logWarning,
    logError,
    debugWithResult,

    -- * Namespaced Logging Functions
    logDebugNS,
    logInfoNS,
    logWarningNS,
    logErrorNS,

    -- * Scoped Logging Functions
    logDebugWith,
    logInfoWith,
    logDebugWithNS,
    logInfoWithNS,

    -- * Namespace Context
    withNamespace,
    withOverriddenNamespace,

    -- * Interpreters
    structuredDebugToLog,
    structuredDebugToLogWith,
    ignoreStructuredDebug,

    -- * Traceable Functions
    TraceableFn (..),
    runTraceable,
    traceFn,

    -- * Co-log utilities
    formatRichMessage,
    filterByLevel,
    filterByNamespace,
) where

import Colog.Core.Action (LogAction (..), cmapM)
import Control.Concurrent.MVar (withMVar)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, IOE, Limit (..), Persistence (..), UnliftStrategy (..), withEffToIO, (:>))
import Effectful.Dispatch.Static (SideEffects (..), StaticRep, evalStaticRep, getStaticRep, localStaticRep, unsafeEff_)
import GHC.Exts
import GHC.Stack (srcLocFile, srcLocStartLine)
import GHC.TypeLits (KnownSymbol (..), symbolVal)

import Data.Text qualified as T

import Elara.Data.Pretty

import Effectful.Colog qualified as Log
import Elara.Data.Pretty.Styles qualified as Style

{- | Log levels for structured debug messages
Using our own type instead of co-log's Severity for better integration with Pretty
-}
data LogLevel
    = Debug
    | Info
    | Warning
    | Error
    deriving (Eq, Generic, Ord, Show)

instance Pretty LogLevel where
    pretty Debug = Style.keyword "DEBUG"
    pretty Info = Style.varName "INFO"
    pretty Warning = Style.warning "WARN"
    pretty Error = Style.error "ERROR"

{- | Rich message type for Elara logging - extends co-log's RichMessage pattern
This contains all the context we need for structured logging
-}
data ElaraMessage = ElaraMessage
    { emLevel :: !LogLevel
    -- ^ Log severity level
    , emMessage :: !(Doc Ann)
    -- ^ The actual log message
    , emNamespace :: ![T.Text]
    -- ^ Namespace hierarchy
    , emDepth :: !Int
    -- ^ Indentation depth for hierarchical logging
    , emStack :: !(Maybe CallStack)
    -- ^ Call stack for source location
    , emTime :: !(Maybe UTCTime)
    -- ^ Timestamp (populated by enrichment)
    }
    deriving (Generic)

-- | Configuration for the structured debug system
data LogConfig = LogConfig
    { minLogLevel :: LogLevel
    -- ^ Minimum log level to display
    , showTimestamps :: Bool
    -- ^ Whether to show timestamps in log messages
    , showSourceLoc :: Bool
    -- ^ Whether to show source location (file:line) in log messages
    , namespaceFilter :: Maybe [T.Text]
    -- ^ Optional namespace filter - only log messages matching this prefix
    }
    deriving (Eq, Show)

{- | Default log configuration
Optimized for readability during simple debugging - timestamps and source locations are disabled by default
Enable them via environment variables when needed for detailed diagnostics
-}
defaultLogConfig :: LogConfig
defaultLogConfig =
    LogConfig
        { minLogLevel = Debug
        , showTimestamps = False
        , showSourceLoc = False
        , namespaceFilter = Nothing
        }

{- | Parse a boolean value from environment variable
Accepts: "true", "True", "TRUE", "1", "yes", "Yes", "YES"
Anything else (including Nothing) is treated as False
-}
parseBool :: Maybe Text -> Bool
parseBool Nothing = False
parseBool (Just s) = T.toLower s `elem` ["true", "1", "yes"]

{- | Get log configuration from environment variables
Environment variables:
  - ELARA_DEBUG: If set, enables debug level logging
  - ELARA_LOG_LEVEL: Set to DEBUG, INFO, WARN, or ERROR
  - ELARA_LOG_TIMESTAMPS: Set to "true"/"1"/"yes" (case-insensitive) to enable timestamps (default: false)
  - ELARA_LOG_SOURCE_LOC: Set to "true"/"1"/"yes" (case-insensitive) to enable source locations (default: false)
  - ELARA_LOG_NAMESPACE: Filter logs to only show messages from this namespace (dot-separated)
-}
getLogConfigFromEnv :: IO LogConfig
getLogConfigFromEnv = do
    debugEnabled <- lookupEnv "ELARA_DEBUG"
    logLevel <- lookupEnv "ELARA_LOG_LEVEL"
    showTimestamps <- fmap toText <$> lookupEnv "ELARA_LOG_TIMESTAMPS"
    showSourceLoc <- fmap toText <$> lookupEnv "ELARA_LOG_SOURCE_LOC"
    namespaceFilter <- fmap toText <$> lookupEnv "ELARA_LOG_NAMESPACE"

    let minLevel = case logLevel of
            Just "ERROR" -> Error
            Just "WARN" -> Warning
            Just "INFO" -> Info
            Just "DEBUG" -> Debug
            _ -> if isJust debugEnabled then Debug else Info

    pure $
        LogConfig
            { minLogLevel = minLevel
            , showTimestamps = parseBool showTimestamps
            , showSourceLoc = parseBool showSourceLoc
            , namespaceFilter = fmap (T.split (== '.') . toText) namespaceFilter
            }

{- | Co-log filter by log level
Uses co-log's pattern of filtering messages based on severity
-}
filterByLevel :: Applicative m => LogConfig -> LogAction m ElaraMessage -> LogAction m ElaraMessage
filterByLevel config (LogAction action) = LogAction $ \msg ->
    when (emLevel msg >= minLogLevel config) $ action msg

{- | Co-log filter by namespace
Uses co-log's pattern of filtering messages based on custom fields
-}
filterByNamespace :: Applicative m => LogConfig -> LogAction m ElaraMessage -> LogAction m ElaraMessage
filterByNamespace config (LogAction action) = LogAction $ \msg ->
    let shouldLog = case namespaceFilter config of
            Nothing -> True
            Just filterNs -> filterNs `isPrefixOf` emNamespace msg
     in when shouldLog $ action msg

-- | Enrich ElaraMessage with timestamp
enrichWithTime :: LogAction IO ElaraMessage -> LogAction IO ElaraMessage
enrichWithTime = cmapM $ \msg -> do
    time <- getCurrentTime
    pure msg{emTime = Just time}

{- | Format ElaraMessage to Doc Ann using co-log's cmap pattern
This is where we convert our structured message to the final output format
-}
formatRichMessage :: LogConfig -> ElaraMessage -> Doc Ann
formatRichMessage config msg =
    let timestampDoc =
            case emTime msg of
                Just time
                    | showTimestamps config ->
                        let timeStr = show time -- Simple formatting for now
                         in Style.punctuation (pretty (take 19 timeStr)) <> " "
                _ -> mempty

        levelDoc = "[" <> pretty (emLevel msg) <> "]" <> " "

        nsDoc =
            if null (emNamespace msg)
                then mempty
                else pretty ("[" <> T.intercalate "." (emNamespace msg) <> "] ")

        locDoc =
            case emStack msg of
                Just stack | showSourceLoc config ->
                    case getCallStack stack of
                        ((_, loc) : _) ->
                            Style.punctuation (pretty (srcLocFile loc) <> ":" <> pretty (srcLocStartLine loc)) <> " "
                        [] -> mempty
                _ -> mempty

        prefix = stimes (emDepth msg) "│ "
        indentedMsg = prefix <> hang (2 * emDepth msg) (emMessage msg)
     in timestampDoc <> levelDoc <> locDoc <> nsDoc <> indentedMsg

{- | An effect for structured debug logging.

This is designed in a slightly unusual way for performance reasons.
Static so that a disabled call is a single read and branch, with no handler dispatch.
-}
data StructuredDebug :: Effect

{- | We use a static dispatch so that when logging is disabled, there is minimal runtime cost.
We say that the representation uses 'NoSideEffects' so that pure code can use 'ignoreStructuredDebug' without
introducing unnecessary effects.
This ends up needing some unsafe operations which are discussed in the documentation for 'logAt'
-}
type instance DispatchOf StructuredDebug = 'Static 'NoSideEffects

-- | The underlying representation is a 'LogEnv' if logging is enabled, otherwise 'Nothing'
newtype instance StaticRep StructuredDebug = Logger (Maybe LogEnv)

-- | The data the logging operations have access to.
data LogEnv = LogEnv
    { leConfig :: !LogConfig
    , leDepth :: !Int
    -- ^ the current depth (for 'scopedAt') we're at
    , leNamespace :: ![T.Text]
    -- ^ the current namespace we're at
    , leEmit :: !(ElaraMessage -> IO ())
    -- ^ A handle of how to actually emit a message
    }

-- | Smart constructor for 'ElaraMessage' that checks 'showSourceLoc' automatically
mkMessage :: LogEnv -> CallStack -> LogLevel -> [T.Text] -> Doc Ann -> ElaraMessage
mkMessage env stack level names msg =
    ElaraMessage
        { emLevel = level
        , emMessage = msg
        , emNamespace = env.leNamespace <> names
        , emDepth = env.leDepth
        , emStack = if env.leConfig.showSourceLoc then Just stack else Nothing
        , emTime = Nothing
        }

-- | The logger for a given level, if one is installed and configured to display at the level
activeLogger :: StructuredDebug :> r => LogLevel -> Eff r (Maybe LogEnv)
activeLogger level =
    getStaticRep <&> \(Logger env) -> case env of
        Just e | level >= e.leConfig.minLogLevel -> env
        _ -> Nothing
{-# INLINE activeLogger #-}

{- | Emit a log message.
*Implementation Detail*
We use 'unsafeEff_' here to perform the underlying 'IO' action of 'leEmit'.
This is safe because the only way to create an enabled 'LogEnv' (i.e. a 'Just') is by calling 'structuredDebugToLogWith',
which has 'IOE' in its effect stack. Keep this in mind!!!
-}
logAt ::
    StructuredDebug :> r =>
    CallStack ->
    -- | The level to log at
    LogLevel ->
    -- | The namespace to log at
    [T.Text] ->
    -- | The message to log
    Doc Ann ->
    Eff r ()
logAt stack level names msg =
    activeLogger level >>= \case
        Just env -> unsafeEff_ (env.leEmit (mkMessage env stack level names msg))
        Nothing -> pass
{-# INLINE logAt #-}

-- | Run an 'Eff' at a new logging depth, with the rest of the parameters being identical to that of 'logAt'
scopedAt :: StructuredDebug :> r => CallStack -> LogLevel -> [T.Text] -> Doc Ann -> Eff r a -> Eff r a
scopedAt stack level names msg act =
    activeLogger level >>= \case
        Nothing -> act
        Just env -> do
            -- emit the message
            unsafeEff_ (env.leEmit (mkMessage env stack level names msg))

            let incrementDepthAndPushNamespace l = l{leDepth = l.leDepth + 1, leNamespace = l.leNamespace <> names}

            -- execute the action under a new logging environment
            localStaticRep
                (\(Logger e) -> Logger (fmap incrementDepthAndPushNamespace e))
                act
{-# INLINE scopedAt #-}

-- | Run a logging 'Eff' with an updated 'leNamespace'
withNamespaceAt :: StructuredDebug :> r => ([T.Text] -> [T.Text]) -> Eff r a -> Eff r a
withNamespaceAt f =
    localStaticRep
        (\(Logger e) -> Logger (e <&> \l -> l{leNamespace = f l.leNamespace}))
{-# INLINE withNamespaceAt #-}

-- | Log a message, then run the action, 'logDebug' the result of the action, then return the result
debugWithResult :: (StructuredDebug :> r, Pretty a) => Doc Ann -> Eff r a -> Eff r a
debugWithResult msg act = withFrozenCallStack $ logDebugWith msg $ do
    res <- act
    logDebug ("Result: " <> pretty res)
    pure res
{-# INLINE debugWithResult #-}

-- | Log a message at 'Debug' level
logDebug :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r ()
logDebug msg = withFrozenCallStack $ logAt callStack Debug [] msg

-- | Log a message at 'Info' level
logInfo :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r ()
logInfo msg = withFrozenCallStack $ logAt callStack Info [] msg

-- | Log a message at 'Warning' level
logWarning :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r ()
logWarning msg = withFrozenCallStack $ logAt callStack Warning [] msg

-- | Log a message at 'Error' level
logError :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r ()
logError msg = withFrozenCallStack $ logAt callStack Error [] msg

-- | Log a message at 'Debug' level with namespace
logDebugNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r ()
logDebugNS ns msg = withFrozenCallStack $ logAt callStack Debug ns msg

-- | Log a message at 'Info' level with namespace
logInfoNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r ()
logInfoNS ns msg = withFrozenCallStack $ logAt callStack Info ns msg

-- | Log a message at 'Warning' level with namespace
logWarningNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r ()
logWarningNS ns msg = withFrozenCallStack $ logAt callStack Warning ns msg

-- | Log a message at 'Error' level with namespace
logErrorNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r ()
logErrorNS ns msg = withFrozenCallStack $ logAt callStack Error ns msg

-- | Execute an action with a debug log message showing entry/exit
logDebugWith :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r a -> Eff r a
logDebugWith msg act = withFrozenCallStack $ scopedAt callStack Debug [] msg act
{-# INLINE logDebugWith #-}

-- | Execute an action with an info log message showing entry/exit
logInfoWith :: HasCallStack => StructuredDebug :> r => Doc Ann -> Eff r a -> Eff r a
logInfoWith msg act = withFrozenCallStack $ scopedAt callStack Info [] msg act

-- | Execute an action with a debug log message and namespace
logDebugWithNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r a -> Eff r a
logDebugWithNS ns msg act = withFrozenCallStack $ scopedAt callStack Debug ns msg act

-- | Execute an action with an info log message and namespace
logInfoWithNS :: HasCallStack => StructuredDebug :> r => [T.Text] -> Doc Ann -> Eff r a -> Eff r a
logInfoWithNS ns msg act = withFrozenCallStack $ scopedAt callStack Info ns msg act

{- | Set a namespace context for a block of code
All log messages within this block will automatically include the namespace
without needing to specify it explicitly.

Example:
@
withNamespace ["TypeInfer", "Unification"] $ do
    logDebug "Unifying types"  -- Automatically includes namespace
    logInfo "Unification complete"
@
-}
withNamespace :: StructuredDebug :> r => [T.Text] -> Eff r a -> Eff r a
withNamespace ns = withNamespaceAt (<> ns)

-- | Fully override the current namespace for a block of code. The provided namespace will replace any existing namespace context.
withOverriddenNamespace :: StructuredDebug :> r => [T.Text] -> Eff r a -> Eff r a
withOverriddenNamespace ns = withNamespaceAt (const ns)

-- | Build a co-log LogAction that applies configuration-based filtering and formatting
buildLogAction :: LogConfig -> (Doc Ann -> IO ()) -> LogAction IO ElaraMessage
buildLogAction config out =
    let baseAction = LogAction $ out . formatRichMessage config
        enriched = if config.showTimestamps then enrichWithTime baseAction else baseAction
     in filterByLevel config $ filterByNamespace config enriched

structuredDebugToLog :: (HasCallStack, IOE :> r, Log.Log (Doc Ann) :> r) => Eff (StructuredDebug : r) a -> Eff r a
structuredDebugToLog = structuredDebugToLogWith defaultLogConfig

-- | Interpret StructuredDebug by sending messages that pass the configured filters to the co-log 'Log.Log' effect. Safe to use from multiple threads; each message is written atomically.
structuredDebugToLogWith :: (HasCallStack, IOE :> r, Log.Log (Doc Ann) :> r) => LogConfig -> Eff (StructuredDebug : r) a -> Eff r a
structuredDebugToLogWith config act = withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift -> do
    lock <- newMVar ()
    let LogAction emit = buildLogAction config (\doc -> withMVar lock (\_ -> unlift (Log.logMsg doc)))
    unlift $ evalStaticRep (Logger (Just LogEnv{leConfig = config, leDepth = 0, leNamespace = [], leEmit = emit})) act

-- | Interpret StructuredDebug by discarding every message
ignoreStructuredDebug :: Eff (StructuredDebug : r) a -> Eff r a
ignoreStructuredDebug = evalStaticRep (Logger Nothing)

{- | Inspired by https://x.com/Quelklef/status/1860188828876583146 !
A recursive, pure function, which can be traced with a monadic effect.
-}
newtype TraceableFn (name :: Symbol) a b
    = TraceableFn (forall m. Monad m => (a -> m b) -> a -> m b)

-- | Purely run a traceable function, without any tracing
runTraceable :: TraceableFn name a b -> a -> b
runTraceable (TraceableFn f) a = runIdentity $ do
    f (pure . runTraceable (TraceableFn f)) a

-- | Run a traceable function with structured debug tracing
traceFn ::
    forall (name :: Symbol) a b r.
    ( Pretty a
    , Pretty b
    , StructuredDebug :> r
    , KnownSymbol name
    , HasCallStack
    ) =>
    TraceableFn name a b -> (a -> Eff r b)
traceFn (TraceableFn f) a = withFrozenCallStack $ do
    let stack = callStack
    let p = symbolVal (Proxy @name)
    res <- scopedAt stack Debug [] (pretty p <> ":" <+> pretty a) $ do
        f (traceFn @name (TraceableFn f)) a
    logAt callStack Debug [] (pretty res)
    pure res
