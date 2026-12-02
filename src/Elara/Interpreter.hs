{-# LANGUAGE ImplicitParams #-}

-- | Simple interpreter for the Core language
module Elara.Interpreter where

import Effectful
import Effectful.Dispatch.Dynamic hiding (LocalEnv)
import Effectful.Error.Static
import Effectful.State.Static.Local
import GHC.Show (Show (..))

import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text

import Elara.AST.Name (ModuleName (..), NameLike (nameText), Qualified (..))
import Elara.AST.VarRef
import Elara.Core hiding (Literal (..))
import Elara.Core.Generic (Bind (..))
import Elara.Core.Module
import Elara.Data.Pretty
import Elara.Data.Unique
import Elara.Data.Unique.Map (UniqueMap)
import Elara.Error (ElaraDiagnostic (..), ElaraError (..), runErrorAsElaraError)
import Elara.Logging (StructuredDebug, logDebug, logDebugWith)
import Elara.Prim.Core
import Elara.Query.Effects (ConsQueryEffects, QueryEffects)
import Elara.ReadFile
import Elara.Settings
import Elara.SourceFiles (SourcePath (..))
import Prelude hiding (force)

import Elara.Core qualified as Core
import Elara.Data.Pretty.Styles qualified as Style
import Elara.Data.Unique.Map qualified as UniqueMap
import Elara.Prim qualified as Prim
import Elara.Query qualified
import Rock qualified

type Interpreter r =
    ( State ElaraState :> r
    , Error InterpreterError :> r
    , Error ElaraError :> r
    , QueryEffects r
    , Rock.Rock Elara.Query.Query :> r
    , StructuredDebug :> r
    , InterpreterOutput :> r
    , IOE :> r
    , HasCallStack
    )

data InterpreterOutput :: Effect where
    Print :: Text -> InterpreterOutput m ()

type instance DispatchOf InterpreterOutput = Dynamic

printText :: InterpreterOutput :> r => Text -> Eff r ()
printText t = send (Print t)

interpretInterpreterOutput :: (Text -> Eff r ()) -> Eff (InterpreterOutput : r) a -> Eff r a
interpretInterpreterOutput f = interpret (const $ \case Print t -> f t)

runInterpreterOutput :: IOE :> r => Eff (InterpreterOutput : r) a -> Eff r a
runInterpreterOutput = interpretInterpreterOutput putTextLn

type InterpreterEffects =
    ConsQueryEffects
        '[ InterpreterOutput
         , State ElaraState
         , Error InterpreterError
         , Error ElaraError
         , StructuredDebug
         , Rock.Rock Elara.Query.Query
         , IOE
         ]

-- | Local variables in scope, passed around as an implicit parameter @?env@.
type LocalEnv = UniqueMap Text Value

data ElaraState = ElaraState
    { globalBindings :: Map (Qualified Text) Value
    , loadedModules :: Set ModuleName
    }
    deriving (Generic)

instance Pretty ElaraState

data InterpreterError
    = UnboundVariable (UnlocatedVarRef Text) ElaraState
    | NotAFunction Value
    | UnknownPrimitive Text
    | UnhandledExpr CoreExpr
    | NonExhaustiveMatch Value [Core.Alt Var]
    | NoMainFound ElaraState
    | TypeMismatch
        { expected :: Text
        , actual :: Value
        }
    | CodeThrewError Value
    | RecursiveValueDetected (Unique Text)
    | MissingPrimType (Qualified Text)
    deriving (Generic)

instance Show InterpreterError where
    show = Prelude.show . pretty

data ThunkState = Unevaluated | Evaluating | Evaluated Value
    deriving (Generic)

instance Pretty InterpreterError where
    pretty (TypeMismatch expected actual) =
        "Type mismatch: expected" <+> Style.bold (pretty expected) <+> "but got" <+> Style.bold (prettyValueWithType actual)
    pretty x = gpretty x

instance Exception InterpreterError

instance ElaraDiagnostic InterpreterError where
    diagnosticMessage = pretty

data Value
    = Int Int64
    | String Text
    | Char Char
    | Double Double
    | -- | Data constructor invocation
      Ctor DataCon [Value]
    | Closure
        { env :: LocalEnv -- Captured local variables
        , param :: Unique Text -- Parameter name
        , body :: CoreExpr -- Function body
        }
    | RecClosure
        { recEnv :: LocalEnv -- Captured local variables, lazy as it contains this closure environment
        , name :: UnlocatedVarRef Text -- This function's name
        , param :: Unique Text -- Parameter
        , body :: CoreExpr
        }
    | VPrimOp Prim.PrimOp
    | PartialApplication Value Value
    | IOAction (Eff InterpreterEffects Value)
    | Thunk (IORef ThunkState) (Eff InterpreterEffects Value)
    deriving (Generic)

instance Eq Value where
    Int a == Int b = a == b
    String a == String b = a == b
    Char a == Char b = a == b
    Double a == Double b = a == b
    Ctor a b == Ctor c d = a == c && b == d
    Closure{} == Closure{} = False
    VPrimOp a == VPrimOp b = a == b
    PartialApplication a b == PartialApplication c d = a == c && b == d
    IOAction{} == IOAction{} = False
    _ == _ = False

-- bit of a hack
instance Pretty (Eff InterpreterEffects a) where
    pretty _ = "<IO>"

instance Pretty (IORef ThunkState) where
    pretty _ = "<Thunk>"

instance Pretty Value where
    pretty (Closure _ p _) = "Closure accepting" <+> pretty p
    pretty (RecClosure _ n p _) = "RecClosure" <+> pretty n <+> "accepting" <+> pretty p
    pretty (Int i) = pretty i
    pretty (String s) = pretty '"' <> pretty s <> pretty '"'
    pretty (Char c) = pretty c
    pretty (Double d) = pretty d
    pretty (Ctor (DataCon listName _ _) []) | listName == (nameText <$> Prim.nilCtorName) = "[]"
    pretty (Ctor (DataCon listName _ _) [head', tail']) | listName == (nameText <$> Prim.consCtorName) = "[" <> go head' tail' <> "]"
      where
        go h (Ctor (DataCon listName' _ _) []) | listName' == (nameText <$> Prim.nilCtorName) = pretty h
        go h (Ctor (DataCon listName' _ _) [h', t']) | listName' == (nameText <$> Prim.consCtorName) = pretty h <> ", " <> go h' t'
        go h t = pretty h <> ", " <> pretty t
    pretty (Ctor c []) = pretty c.name
    pretty (Ctor (DataCon tuple2 _ _) [arg1, arg2]) | tuple2 == (nameText <$> Prim.tuple2CtorName) = parens (pretty arg1 <> comma <+> pretty arg2)
    pretty (Ctor c args) = parens (pretty c.name <+> hsep (pretty <$> args))
    pretty (Thunk _ _) = "<Thunk>"
    pretty p = gpretty p

prettyValueWithType = \case
    Int x -> pretty x <+> ":: Int"
    s@String{} -> pretty s <+> ":: String"
    c@Char{} -> pretty c <+> ":: Char"
    d@Double{} -> pretty d <+> ":: Double"
    ctor@(Ctor c _) -> pretty ctor <+> "::" <+> pretty c.dataConType
    Closure{} -> "Closure"
    RecClosure{} -> "RecClosure"
    VPrimOp name -> "Primitive operation" <+> pretty (Prelude.show name :: Text)
    PartialApplication f a ->
        "Partial application of"
            <+> prettyValueWithType f
            <+> "to"
            <+> prettyValueWithType a
    IOAction{} -> "<IO>"
    Thunk _ _ -> "<Thunk>"

boolValue :: Bool -> Value
boolValue True = Ctor trueCtor []
boolValue False = Ctor falseCtor []

-- Force a value once (for thunks), detecting recursive value loops
force :: Value -> Eff InterpreterEffects Value
force (Thunk ref act) = do
    st <- liftIO (readIORef ref)
    case st of
        Evaluated v -> pure v
        Evaluating -> throwError_ $ CodeThrewError (String "Recursive value detected")
        Unevaluated -> do
            liftIO (writeIORef ref Evaluating)
            v <- act
            liftIO (writeIORef ref (Evaluated v))
            pure v
force v = pure v

lookupVar :: (?env :: LocalEnv) => UnlocatedVarRef Text -> Eff InterpreterEffects Value
lookupVar (Local v) =
    case UniqueMap.lookup v ?env of
        Just val -> pure val
        Nothing -> get >>= throwError_ . UnboundVariable (Local v)
lookupVar (Global v) = logDebugWith ("lookupVar: " <> pretty v) $ do
    s <- get
    case Map.lookup v (globalBindings s) of
        Just val -> pure val
        Nothing -> case v of
            qn -> do
                mod <- Rock.fetch (Elara.Query.GetFinalisedCoreModule (qualifier qn))
                loadModule mod
                newS <- get
                logDebug $ "After loading " <+> pretty (qualifier qn) <+> ", bindings: " <+> pretty (globalBindings newS)
                case Map.lookup v (globalBindings newS) of
                    Just val -> pure val
                    Nothing -> throwError_ (UnboundVariable (Global v) newS)

evalPrim :: Prim.PrimOp -> Eff InterpreterEffects Value
evalPrim Prim.PrimGetArgs = do
    -- has to be handled specially because it has 0 args
    nilCon <-
        Rock.fetch (Elara.Query.GetDataCon Prim.nilCtorName)
            ?:! throwError_ (MissingPrimType (nameText <$> Prim.nilCtorName))
    consCon <-
        Rock.fetch (Elara.Query.GetDataCon Prim.consCtorName)
            ?:! throwError_ (MissingPrimType (nameText <$> Prim.consCtorName))

    pure $ IOAction $ do
        args <- (.programArgs) <$> Rock.fetch Elara.Query.GetCompilerSettings
        let toValueList [] = Ctor nilCon []
            toValueList (x : xs) = Ctor consCon [String (toText x), toValueList xs]
        pure $ toValueList args
evalPrim op = pure $ VPrimOp op

interpretExpr :: (?env :: LocalEnv) => CoreExpr -> Eff InterpreterEffects Value
interpretExpr (Lit (Core.Int i)) = pure $ Int i
interpretExpr (Lit (Core.String s)) = pure $ String s
interpretExpr (Lit (Core.Char c)) = pure $ Char c
interpretExpr (Lit (Core.Double d)) = pure $ Double d
interpretExpr (Lit Core.Unit) = pure $ Ctor unitCtor []
interpretExpr (Core.PrimOp op _) = evalPrim op
interpretExpr (Var (Id v _ _)) = lookupVar v
interpretExpr (Let bind in') = logDebugWith ("interpretExpr: " <+> pretty bind) $ do
    env' <- interpretBinding bind
    let ?env = env'
    interpretExpr in'
interpretExpr (Lam (Id (Local v) _ _) e) = pure $ Closure ?env v e
interpretExpr (App f a) = do
    f' <- interpretExpr f
    a' <- interpretExpr a
    apply f' a'
interpretExpr (Match e of' alts) = do
    e' <- interpretExpr e >>= force
    logDebug $ "forced match scrutinee to" <+> pretty e'
    let ?env = maybe ?env (\(Id (Local v) _ _) -> UniqueMap.insert v e' ?env) of'

    let go :: [Core.Alt Var] -> Eff InterpreterEffects Value
        go [] = throwError_ $ NonExhaustiveMatch e' alts
        go ((DataAlt c, vs, branchBody) : rest) = do
            case e' of
                Ctor c' args | c.name == c'.name -> do
                    -- perf: comparing by constructor names is sufficient, doing c == c' compares types too
                    let vs' = (\(Id (Local i) _ _) -> i) <$> vs
                    let ?env = foldr (uncurry UniqueMap.insert) ?env (zip vs' args)
                    interpretExpr branchBody
                _ -> go rest
        go ((LitAlt l, _, branchBody) : rest) = do
            case e' of
                Int i | l == Core.Int i -> interpretExpr branchBody
                String s | l == Core.String s -> interpretExpr branchBody
                Char c | l == Core.Char c -> interpretExpr branchBody
                Double d | l == Core.Double d -> interpretExpr branchBody
                _ -> go rest
        go ((DEFAULT, _, branchBody) : _) = interpretExpr branchBody
    go alts
interpretExpr (TyApp e _) = interpretExpr e -- lol
interpretExpr other = throwError_ $ UnhandledExpr other

apply :: Value -> Value -> Eff InterpreterEffects Value
apply f' a' = case f' of
    RecClosure env _ p e -> do
        let ?env = UniqueMap.insert p a' env
        interpretExpr e
    Closure env p e -> do
        let ?env = UniqueMap.insert p a' env
        interpretExpr e
    VPrimOp Prim.PrimToString -> do
        let asText = case a' of
                Ctor (DataCon (Qualified "Tuple2" _) _ _) [arg1, arg2] ->
                    prettyToText (arg1, arg2)
                other -> prettyToUnannotatedText other
        pure $ String asText
    VPrimOp Prim.PrimThrowError -> do
        throwError_ $ CodeThrewError a'
    VPrimOp Prim.PrimPrintln -> do
        pure $ IOAction $ do
            let asString = case a' of
                    String s -> s
                    other -> prettyToUnannotatedText other
            printText asString
            pure (Ctor unitCtor [])
    VPrimOp Prim.PrimIOPure ->
        pure $ IOAction (pure a')
    VPrimOp Prim.PrimReadFile -> do
        case a' of
            String s -> pure $ IOAction $ do
                contents <- Rock.fetch (Elara.Query.GetFileContents (SourcePath (toString s)))
                pure $ String contents.fileContents
            _ -> throwError_ TypeMismatch{expected = "String", actual = a'}
    VPrimOp Prim.PrimIntNegate -> do
        case a' of
            Int i -> pure $ Int (-i)
            Double d -> pure $ Double (-d)
            _ -> throwError_ TypeMismatch{expected = "Int or Double", actual = a'}
    VPrimOp Prim.PrimStringIsEmpty -> do
        case a' of
            String s -> pure $ boolValue (Text.null s)
            _ -> throwError_ TypeMismatch{expected = "String", actual = a'}
    VPrimOp Prim.PrimStringHead -> do
        case a' of
            String s -> pure $ Char (Text.head s)
            _ -> throwError_ TypeMismatch{expected = "String", actual = a'}
    VPrimOp Prim.PrimStringTail -> do
        case a' of
            String s -> pure $ String (Text.tail s)
            _ -> throwError_ TypeMismatch{expected = "String", actual = a'}
    PartialApplication (VPrimOp Prim.PrimStringCons) fst -> do
        case (fst, a') of
            (Char c, String s) -> pure $ String (Text.cons c s)
            _ -> throwError_ TypeMismatch{expected = "Char and String", actual = a'}
    PartialApplication (VPrimOp Prim.PrimEquals) fst -> do
        pure (boolValue (a' == fst))
    PartialApplication (VPrimOp Prim.PrimIntAdd) fst -> do
        case (a', fst) of
            (Int a, Int b) -> pure $ Int (a + b)
            (Double a, Double b) -> pure $ Double (a + b)
            _ -> throwError_ TypeMismatch{expected = "(+): Int or Double", actual = a'}
    PartialApplication (VPrimOp Prim.PrimIntSubtract) fst -> do
        case (fst, a') of
            (Int a, Int b) -> pure $ Int (a - b)
            (Double a, Double b) -> pure $ Double (a - b)
            _ -> throwError_ TypeMismatch{expected = "(-): Int or Double", actual = a'}
    PartialApplication (VPrimOp Prim.PrimIntMultiply) fst -> do
        case (a', fst) of
            (Int a, Int b) -> pure $ Int (a * b)
            (Double a, Double b) -> pure $ Double (a * b)
            _ -> throwError_ TypeMismatch{expected = "(*): Int or Double", actual = a'}
    PartialApplication (VPrimOp Prim.PrimIntDivide) fst -> do
        case (fst, a') of
            (Int a, Int b) -> pure $ Int (a `div` b)
            (Double a, Double b) -> pure $ Double (a / b)
            _ -> throwError_ TypeMismatch{expected = "(/): Int or Double", actual = a'}
    PartialApplication (VPrimOp Prim.PrimIntRemainder) fst -> do
        case (fst, a') of
            (Int a, Int b) -> pure $ Int (a `mod` b)
            _ -> throwError_ TypeMismatch{expected = "(%): Int", actual = a'}
    PartialApplication (VPrimOp Prim.PrimCompare) fst -> do
        let orderingToInt = \case
                LT -> -1
                EQ -> 0
                GT -> 1
        case (fst, a') of
            (Int a, Int b) -> pure $ Int (orderingToInt (compare a b))
            (Double a, Double b) -> pure $ Int (orderingToInt (compare a b))
            (Char a, Char b) -> pure $ Int (orderingToInt (compare a b))
            _ -> throwError_ TypeMismatch{expected = "(compare): Int or Double or Char", actual = a'}
    PartialApplication (VPrimOp Prim.PrimDebugWithMsg) fst -> do
        logDebug $ "Source Code Debug  (" <> pretty fst <> "):  " <> pretty a'
        pure a'
    VPrimOp op -> do
        if Prim.primOpArity op > 1
            then pure $ PartialApplication f' a'
            else throwError_ $ UnknownPrimitive (Prelude.show op)
    PartialApplication (VPrimOp Prim.PrimIOBind) fst -> do
        case fst of
            IOAction io -> do
                pure $ IOAction $ do
                    val <- io
                    rhsValue <- apply a' val
                    case rhsValue of
                        IOAction rhsIo -> rhsIo
                        _ -> throwError_ TypeMismatch{expected = "IO", actual = rhsValue}
            _ -> throwError_ TypeMismatch{expected = "IO", actual = fst}
    Ctor c args | typeArity c.dataConType < length args -> do
        throwError_ $ NotAFunction f'
    Ctor c args -> do
        pure $ Ctor c (args <> [a'])
    Thunk{} -> do
        forced <- force f'
        apply forced a'
    other -> throwError_ $ NotAFunction other

interpretBinding ::
    (?env :: LocalEnv) =>
    CoreBind ->
    -- | the local environment extended with the binding
    Eff InterpreterEffects LocalEnv
interpretBinding (NonRecursive (Id v _ _, e)) = logDebugWith ("interpretBinding: " <> pretty v) $ do
    val <- interpretExpr e
    case v of
        Global qn -> do
            modify (\s -> s{globalBindings = Map.insert qn val (globalBindings s)})
            pure ?env
        Local localV -> pure $ UniqueMap.insert localV val ?env
interpretBinding (NonRecursive (TyVar _, _)) = error "Cannot bind a type variable"
-- Tie-the-knot letrec with thunks for non-functions, RecClosure for functions
interpretBinding (Recursive bs) = logDebugWith ("interpretBinding Rec: " <> pretty (fst <$> bs)) $ do
    withRefs <- for bs $ \bind -> (bind,) <$> liftIO (newIORef Unevaluated)
    -- finalEnv and the values refer to each other, so every RHS can see the whole group
    let values =
            withRefs <&> \((Id v _ _, rhs), ref) ->
                ( v
                , case rhs of
                    Lam (Id (Local p) _ _) body -> RecClosure finalEnv v p body
                    _ -> Thunk ref (let ?env = finalEnv in interpretExpr rhs)
                )
        (locals, globals) =
            partitionEithers $
                values <&> \case
                    (Local u, val) -> Left (u, val)
                    (Global q, val) -> Right (q, val)
        finalEnv = UniqueMap.union (UniqueMap.fromList locals) ?env
    modify (\s -> s{globalBindings = Map.union (Map.fromList globals) (globalBindings s)})
    pure finalEnv

-- | Load a module into the interpreter
loadModule :: CoreModule CoreBind -> Eff InterpreterEffects ()
loadModule (CoreModule name decls) = logDebugWith ("loadModule:" <+> pretty name) $ do
    loaded <- gets loadedModules
    if Set.member name loaded
        then logDebug $ "Module" <+> pretty name <+> "already loaded, skipping"
        else do
            modify (\s -> s{loadedModules = Set.insert name (loadedModules s)})
            oldBindings <- gets globalBindings
            for_
                decls
                ( \case
                    (CoreValue v) -> do
                        let ?env = UniqueMap.empty
                        void $ interpretBinding v
                    (CoreType decl) -> loadTypeDecl decl
                )
            newEnv <- gets globalBindings
            logDebug $ "Loaded module" <+> pretty name <+> "with bindings" <+> pretty (Map.difference newEnv oldBindings)

loadTypeDecl :: CoreTypeDecl -> Eff InterpreterEffects ()
loadTypeDecl (CoreTypeDecl _ _ _ (CoreDataDecl _ cons)) = for_ cons $ \con@(DataCon name _ _) -> do
    modify (\s -> s{globalBindings = Map.insert name (Ctor con []) (globalBindings s)})
loadTypeDecl (CoreTypeDecl _ _ _ (CoreTypeAlias _)) = pass

evalIO :: Value -> Eff InterpreterEffects Value
evalIO (IOAction io) = io
evalIO other = pure other

-- | Looks for a value Main.main in the bindings and runs it
run :: Interpreter r => Eff r ()
run = inject runMain

runMain :: Eff InterpreterEffects ()
runMain = do
    mainModule <- Rock.fetch (Elara.Query.GetFinalisedCoreModule (ModuleName ("Main" :| [])))
    loadModule mainModule
    logDebug "Starting execution from Main.main"
    s <- get
    let main = Map.lookup (Qualified "main" (ModuleName ("Main" :| []))) s.globalBindings
    logDebug $ "Main: " <+> pretty main
    case main of
        Just val -> do
            evalIO val
            pass
        _ -> throwError_ $ NoMainFound s

runInterpreter eff = do
    let s = ElaraState{globalBindings = Map.empty, loadedModules = Set.empty}
    inject (runErrorAsElaraError @InterpreterError $ evalState s eff)
