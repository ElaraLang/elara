{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}

module Elara.Lexer.Utils (
    LexMonad,
    ParseState (),
    AlexInput (),
    LexerError (..),
    getPosition,
    stringBuf,
    lexSC,
    commentDepth,
    pendingPosition,
    input,
    pendingTokens,
    position,
    rest,
    createRegionStartingAt,
    emitAt,
    createRegion,
    splitQualName,
    startWhite,
    alexGetByte,
    initialLexState,
    triggerIndentLayout,
    checkBlockLayout,
) where

import Codec.Binary.UTF8.String (encodeChar)
import Data.Char
import Data.Kind (Type)
import Data.List.NonEmpty (span, (<|))
import Effectful (Eff)
import Effectful.Error.Static
import Effectful.State.Static.Local

import Data.Text qualified as T

import Effectful.State.Extra (use', (%=), (.=))
import Elara.AST.Name (ModuleName (..))
import Elara.AST.Region (Located (Located), RealPosition (..), RealSourceRegion (..), SourceRegion (..), endPos, mkSourceRegionIn)
import Elara.Data.Pretty hiding (indent)
import Elara.Error
import Elara.Lexer.Token (Lexeme, TokPosition, Token (..), isLayoutBreak, tokenEndsExpr)
import Elara.Logging (StructuredDebug)
import Prelude hiding (span)

import Elara.Error.Codes qualified as Codes

data AlexInput = AlexInput
    { _filePath :: FilePath
    , _prev :: Char
    , _bytes :: [Word8]
    , _rest :: Text
    , _position :: RealPosition
    }
    deriving (Generic, Show)
instance Pretty AlexInput

data IndentInfo = IndentInfo
    { _indent :: Int
    , _indentPos :: RealPosition
    , _openedAtDepth :: Int
    -- ^ the delimDepth when this indent was opened
    }
    deriving (Generic, Show)

instance Pretty IndentInfo

data ParseState = ParseState
    { _input :: AlexInput
    , _lexSC :: Int
    -- ^ lexer start code
    , _stringBuf :: Text
    -- ^ temporary storage for strings
    , _pendingTokens :: [Lexeme]
    -- ^ right now used when Parser consumes the lookahead and decided to put it back
    , _indentStack :: NonEmpty IndentInfo
    -- ^ stack of indentation levels
    , _pendingPosition :: TokPosition
    -- ^ needed when parsing strings, chars, multi-line strings
    , _prevEndsExpr :: Bool
    -- ^ did the previous token end an expression? (used for offside rule)
    , _delimDepth :: Int
    -- ^ current depth of open delimiters ((), [], {
    , _commentDepth :: Int
    -- ^ nested comment depth
    , _layoutExpected :: Maybe LayoutExpectation
    -- ^ Tracks if the previous token triggers a layout block
    , _prevTokenEnd :: RealPosition
    {- ^ Where the last real (non-layout) token ended.
    This dictates what location information virtual layout breaks tokens are given.
    -}
    }
    deriving (Generic, Show)

instance Pretty ParseState

data LayoutExpectation
    = -- | Just checks alignment (like match/with)
      ExpectIndent
    | -- | Starts a new block at the next token (let/where/do)
      ExpectBlock
    deriving (Eq, Generic, Show)
instance Pretty LayoutExpectation

makeLenses ''AlexInput
makeLenses ''IndentInfo
makeLenses ''ParseState

type LexMonad :: Type -> Type
type LexMonad a = Eff '[State ParseState, Error LexerError, StructuredDebug] a

setPrevEndsExpr :: Bool -> LexMonad ()
setPrevEndsExpr b = modify (\st -> st{_prevEndsExpr = b})

getPrevEndsExpr :: LexMonad Bool
getPrevEndsExpr = gets _prevEndsExpr

mkIndentInfo :: Int -> LexMonad IndentInfo
mkIndentInfo i = do
    pos <- use' (input % position)
    d <- use' delimDepth
    pure (IndentInfo i pos d)

data LexerError
    = -- | When an element is indented more than expected
      TooMuchIndentation
        -- | The expected indentation
        IndentInfo
        -- | The potential further indentation
        (Maybe IndentInfo)
        -- | The actual indentation
        Int
        -- | The current state of the lexer
        ParseState
    | UnterminatedStringLiteral ParseState
    | GenericAlexError AlexInput
    | IntegerLiteralOutOfBounds RealSourceRegion Text
    deriving (Generic, Show)

instance Pretty LexerError

instance Exception LexerError

instance ElaraDiagnostic LexerError where
    diagnosticMessage (TooMuchIndentation{}) = "Unexpected change in indentation"
    diagnosticMessage (GenericAlexError _) = "Lexical error"
    diagnosticMessage (UnterminatedStringLiteral _) = "Unterminated string literal"
    diagnosticMessage (IntegerLiteralOutOfBounds _ s) = "Integer literal out of bounds:" <+> pretty s

    diagnosticCode (TooMuchIndentation{}) = Just Codes.tooMuchIndentation
    diagnosticCode (GenericAlexError _) = Just Codes.genericLexicalError
    diagnosticCode (UnterminatedStringLiteral _) = Just Codes.unterminatedStringLiteral
    diagnosticCode (IntegerLiteralOutOfBounds{}) = Just Codes.integerLiteralOutOfBounds

    diagnosticMarkers (TooMuchIndentation _ _ _ s) =
        [ ElaraMarker
            (RealSourceRegion $ mkSourceRegionIn (Just $ view (input % filePath) s) (view (input % position) s) (view (input % position) s))
            PrimaryMarker
            "this line is indented incorrectly"
        ]
    diagnosticMarkers (GenericAlexError ai) =
        [ ElaraMarker
            (RealSourceRegion $ mkSourceRegionIn (Just $ view filePath ai) (view position ai) (view position ai))
            PrimaryMarker
            "lexical error occurred here"
        ]
    diagnosticMarkers (UnterminatedStringLiteral s) =
        [ ElaraMarker
            (RealSourceRegion $ mkSourceRegionIn (Just $ view (input % filePath) s) (view (input % position) s) (view (input % position) s))
            PrimaryMarker
            "this string literal is unterminated"
        ]
    diagnosticMarkers (IntegerLiteralOutOfBounds region _) =
        [ ElaraMarker
            (RealSourceRegion region)
            PrimaryMarker
            "This literal is out of bounds"
        ]

    diagnosticNotes (TooMuchIndentation _ further actual _) =
        let hint :: Text
            hint = case further of
                Nothing -> "Try removing the extra indentation."
                Just f -> "Try removing the extra indentation or indenting the line by " <> show (f ^. indent - actual) <> " space(s)."
         in [ Note "When using lightweight syntax, the level of indentation is very important. Currently, I can't tell what expression this line is supposed to be a part of as it doesn't line up with anything, and didn't appear in a place where indentation can begin."
            , Hint (pretty hint)
            ]
    diagnosticNotes (GenericAlexError _) =
        [ Note "The lexer encountered an invalid character or sequence of characters that it could not process."
        ]
    diagnosticNotes (UnterminatedStringLiteral _) =
        [ Note "String literals are delimited by double quotes (\")."
        , Hint "Make sure that the string literal is terminated with a double quote (\")."
        ]
    diagnosticNotes (IntegerLiteralOutOfBounds _ _) =
        [Hint "Elara only supports 64-bit integers, i.e. from -9223372036854775808 to 9223372036854775807"]

initialLexState :: FilePath -> Text -> ParseState
initialLexState fp s =
    ParseState
        { _input =
            AlexInput
                { _filePath = fp
                , _prev = '\n'
                , _bytes = []
                , _rest = s
                , _position = Position 1 1
                }
        , _lexSC = 0
        , _stringBuf = ""
        , _pendingTokens = []
        , _indentStack =
            IndentInfo
                0
                (Position 1 1)
                0
                :| []
        , _pendingPosition = Position 1 1
        , _prevEndsExpr = True
        , _delimDepth = 0
        , _commentDepth = 0
        , _layoutExpected = Nothing
        , _prevTokenEnd = Position 1 1
        }

pushFront :: Lexeme -> LexMonad ()
pushFront lex = modify (over pendingTokens (lex :))

pushBack :: Lexeme -> LexMonad ()
pushBack lex = modify (over pendingTokens (\toks -> toks <> [lex]))

triggerIndentLayout :: LexMonad ()
triggerIndentLayout =
    layoutExpected .= Just ExpectIndent

{- | If a (block) layout is expected, check the current token's indentation against the top of the stack,
and insert an INDENT token if necessary
-}
checkBlockLayout :: Int -> LexMonad ()
checkBlockLayout tokenLen = do
    m <- use' layoutExpected
    case m of
        Just ExpectBlock -> do
            pos@(Position _ col) <- getPosition tokenLen

            indentInfo <- mkIndentInfo (col - 1)
            indentStack %= (indentInfo <|)

            -- push a virtual indent token before the current token
            r <- createRegion pos pos
            pushFront (Located (RealSourceRegion r) TokenIndent)

            -- reset
            layoutExpected .= Nothing
        _ -> pass

-- | Stores 'endPos' of 'region' in 'prevTokenEnd' if @'not' ('isLayoutBreak' t)@, otherwise does nothing.
recordTokenEnd :: Token -> SourceRegion -> LexMonad ()
recordTokenEnd t region = case region of
    RealSourceRegion r | not (isLayoutBreak t) -> prevTokenEnd .= (r ^. endPos)
    _ -> pass

-- Emits a token, updating the prevEndsExpr state if necessary
emitAt :: Token -> SourceRegion -> LexMonad (Maybe Lexeme)
emitAt t region = do
    layoutExpected .= Nothing -- reset layout expectation
    prevEnds <- getPrevEndsExpr
    -- Suppress LINESEP if previous token cannot end an expression
    case t of
        TokenLeftParen; TokenLeftBracket; TokenLeftBrace -> modify (delimDepth %~ (+ 1)) *> emit
        TokenRightParen; TokenRightBracket; TokenRightBrace -> emitCloser t region
        TokenLineSeparator | not prevEnds -> do
            pure Nothing
        _ -> emit
  where
    emit = do
        recordTokenEnd t region
        setPrevEndsExpr (tokenEndsExpr t)
        let lex = Located region t
        pending <- use' pendingTokens
        if null pending
            then pure (Just lex)
            else do
                pushBack lex
                pure Nothing

popPending :: LexMonad (Maybe Lexeme)
popPending = do
    s <- get
    case _pendingTokens s of
        (x : xs) -> put s{_pendingTokens = xs} >> pure (Just x)
        [] -> pure Nothing

{- | Emit DEDENTs for layout opened inside current delimiter depth, then the closer.
Return the first pending token (typically a DEDENT) so stream becomes "… <DEDENT> ) …"
-}
emitCloser :: Token -> SourceRegion -> LexMonad (Maybe Lexeme)
emitCloser closerTok closerReg = do
    flushLayoutBeforeCloser
    recordTokenEnd closerTok closerReg
    modify (delimDepth %~ (\x -> max 0 (x - 1)))
    let closerLex = Located closerReg closerTok
    pushBack closerLex
    m <- popPending
    -- keep prevEndsExpr consistent
    case m of
        Just (Located _ tok) -> setPrevEndsExpr (tokenEndsExpr tok)
        Nothing -> setPrevEndsExpr (tokenEndsExpr closerTok)
    pure m

-- | Close only layout started at or inside current delimiter depth
flushLayoutBeforeCloser :: LexMonad ()
flushLayoutBeforeCloser = do
    d <- use' delimDepth
    st <- get
    let stk = st ^. indentStack
        (toClose, keep) = span (\ii -> ii ^. openedAtDepth >= d) stk
    case keep of
        [] -> pass -- base should remain
        (b : bs) -> do
            put (st & indentStack .~ (b :| bs))
            ds <- catMaybes <$> traverse (const emitDedent) toClose
            mapM_ pushFront (reverse ds)

emitLayoutAt :: Token -> RealSourceRegion -> LexMonad (Maybe Lexeme)
emitLayoutAt t r = pure (Just (Located (RealSourceRegion r) t))

emitIndentAt :: RealPosition -> LexMonad (Maybe Lexeme)
emitIndentAt pos = do
    r <- createRegion pos pos
    emitLayoutAt TokenIndent r

-- | Create a 'RealSourceRegion' from the current 'prevTokenEnd'
layoutBreakRegion :: LexMonad RealSourceRegion
layoutBreakRegion = do
    end <- use' prevTokenEnd
    createRegion end end

emitDedent :: LexMonad (Maybe Lexeme)
emitDedent = layoutBreakRegion >>= emitLayoutAt TokenDedent

emitLineSep :: LexMonad (Maybe Lexeme)
emitLineSep = layoutBreakRegion >>= emitLayoutAt TokenLineSeparator

startWhite :: Int -> Text -> LexMonad (Maybe Lexeme)
startWhite _ str = do
    let indentation = T.length $ T.takeWhileEnd (/= '\n') str
    s <- get
    let indents@(cur :| _) = s ^. indentStack

    curPos <- use' (input % position)
    let expectingLayout = isJust (s ^. layoutExpected)
    layoutExpected .= Nothing

    case indentation `compare` (cur ^. indent) of
        GT | expectingLayout -> do
            fakeLb <- emitIndentAt curPos
            indentInfo <- mkIndentInfo indentation
            let push = maybe identity (:) fakeLb
            -- Indent starts a block, usually shouldn't immediately end expr
            setPrevEndsExpr False
            put s{_indentStack = indentInfo <| indents, _pendingTokens = push (_pendingTokens s)}
            pure Nothing
        GT -> pure Nothing -- ignore indentation increases that don't follow layout triggers
        LT -> do
            -- Pop all levels strictly greater than current indentation
            let (closingLevels, topAndRest) = span (view (indent % to (> indentation))) indents

            case topAndRest of
                (top : xs) -> do
                    -- emit DEDENTs for everything we popped
                    dedents <- catMaybes <$> traverse (const emitDedent) closingLevels

                    -- check validity against the new top of stack
                    -- a valid continuation is one that is >= top indent
                    let validContinuation = indentation >= top ^. indent

                    if validContinuation
                        then do
                            -- emit separator _only_ if we match exactly, i.e. it's a new statement
                            -- if indentation > top, it's a continuation, so no separator
                            let isNewStmt = indentation == top ^. indent

                            sep <-
                                if isNewStmt
                                    then emitLineSep
                                    else pure Nothing -- no separator for continuations
                            setPrevEndsExpr False

                            let closings = dedents <> maybeToList sep

                            indentStack .= (top :| xs)
                            pendingTokens %= (closings <>)

                            pure Nothing
                        else
                            throwError (TooMuchIndentation top (viaNonEmpty last $ init indents) indentation s)
                [] -> error (" Indent stack contains nothing greater than " <> show indentation)
            pure Nothing
        EQ -> do
            ends <- getPrevEndsExpr
            if ends
                then do
                    setPrevEndsExpr False
                    emitLineSep
                else pure Nothing

-- The functions that must be provided to Alex's basic interface

-- | Read a byte from the input
alexGetByte :: AlexInput -> Maybe (Word8, AlexInput)
alexGetByte ai@AlexInput{..} =
    case _bytes of
        (b : bs) ->
            Just (b, ai{_bytes = bs})
        [] ->
            case T.uncons _rest of
                Nothing -> Nothing
                Just (char, chars) ->
                    let (Position n c) = _position
                        n' = if char == '\n' then n + 1 else n
                        c' = if char == '\n' then 1 else c + 1
                        (b :| bs) = fromList $ encodeChar char
                     in Just
                            ( b
                            , ai
                                { _prev = char
                                , _bytes = bs
                                , _rest = chars
                                , _position = Position n' c'
                                }
                            )

getPosition :: Int -> LexMonad TokPosition
getPosition tokenLength = do
    ParseState{_input = AlexInput{_position = (Position ln cn)}} <- get
    pure $ Position ln (cn - tokenLength)

createRegion :: TokPosition -> TokPosition -> LexMonad RealSourceRegion
createRegion start end = do
    fp <- use' (input % filePath)
    pure $ mkSourceRegionIn (Just fp) start end

createRegionStartingAt :: TokPosition -> LexMonad RealSourceRegion
createRegionStartingAt start = do
    end <- getPosition 0
    createRegion start end

{- | Splits a qualified name into the qualifier and the name.
Throws an error if the name is not qualified.

Examples:

>>> splitQualName "Hello.world"
(ModuleName ("Hello" :| []),"world")

>>> splitQualName "A.B.C"
(ModuleName ("A" :| ["B"]),"C")

>>> splitQualName "Prelude..+"
(ModuleName ("Prelude" :| []),".+")

>>> splitQualName "A.!."
(ModuleName ("A" :| []),"!.")
-}
splitQualName :: Text -> (ModuleName, Text)
splitQualName t = do
    let parts = T.splitOn "." t
    case parts of
        [] -> error "Empty string"
        [""] -> error "Empty string"
        [_] -> error "No module name"
        xs ->
            -- we have to be careful here, we can't just take the 'init' because that will break operators that start with .
            -- >>> ["Prelude", "", "+"] = ("Prelude", ".+")
            -- >>> ["Prelude", "T"] = ("Prelude", "T")
            -- >>> ["Prelude", "T", ""] = ("Prelude.T", ".")
            -- >>> ["A", "!", ""] = ("A", "!.")
            let isAlphaNumeric = T.all (\c -> isAlpha c || isDigit c || c == '_')
                (modPart, namePart) = span (liftA2 (&&) isAlphaNumeric (not . T.null)) (fromList xs)
             in if null namePart
                    then -- TODO: this isn't very efficient
                        (ModuleName $ fromList (init (fromList modPart)), last (fromList modPart))
                    else (ModuleName $ fromList modPart, T.intercalate "." namePart)
