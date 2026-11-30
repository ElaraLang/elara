module Elara.Lexer.Reader where

import Data.List (dropWhileEnd)
import Effectful (Eff, inject, (:>))
import Effectful.Error.Static
import Effectful.State.Static.Local

import Data.Text qualified as Text

import Effectful.State.Extra (use', (.=))
import Elara.AST.Region (Located (Located), SourceRegion (..), unlocated)
import Elara.Data.Pretty
import Elara.Error (runErrorAsElaraError)
import Elara.Lexer.Lexer
import Elara.Lexer.Token
import Elara.Lexer.Utils
import Elara.Logging (StructuredDebug, logDebug, logDebugWith)
import Elara.Query (Query (GetFileContents))
import Elara.Query.Effects
import Elara.ReadFile (FileContents (FileContents))
import Elara.SourceFiles (SourcePath)

import Rock qualified

readToken :: LexMonad Lexeme
readToken = do
    s <- get
    case s ^. pendingTokens of
        (token : tokens) -> do
            modify (pendingTokens .~ tokens)
            pure token
        [] ->
            case alexScan (s ^. input) (s ^. lexSC) of
                AlexEOF -> do
                    when (s ^. lexSC == stringSC) (throwError (UnterminatedStringLiteral s))
                    pos <- use' (input % position)
                    region <- createRegion pos pos
                    let eofToken = Located (RealSourceRegion region) TokenEOF
                    modify (over pendingTokens (<> [eofToken]))
                    readToken
                AlexError token -> throwError (GenericAlexError token)
                AlexSkip inp _ -> do
                    input .= inp

                    readToken
                AlexToken inp n act -> do
                    let buf = s ^. input % rest
                    input .= inp

                    res <- act n (Text.take n buf)
                    maybe readToken pure res

{- | Lexes the whole input into tokens, not including the final 'TokenEOF', and dropping any 'isLayoutBreak' tokens
at the end of the stream.

See <https://elara.readthedocs.io/en/latest/compiler/internals/stages/lexing.html#end-of-input the lexing documentation> the rationale behind this.
-}
readTokens :: LexMonad [Lexeme]
readTokens = logDebugWith "readTokens" $ dropWhileEnd (isLayoutBreak . view unlocated) <$> readUntilEof
  where
    readUntilEof = do
        tok <- readToken
        logDebug $ "Read " <+> pretty tok
        case tok ^. unlocated of
            TokenEOF -> pure []
            _ -> (tok :) <$> readUntilEof

readTokensWith ::
    (Error LexerError :> es, StructuredDebug :> es) =>
    FileContents -> Eff es [Lexeme]
readTokensWith (FileContents fp s) = do
    evalState (initialLexState fp s) (inject readTokens)

getLexedFile :: (QueryEffects es, Rock.Rock Query :> es) => SourcePath -> Eff es [Lexeme]
getLexedFile fp = runErrorAsElaraError @LexerError $ do
    fileContents <- Rock.fetch (GetFileContents fp)
    readTokensWith fileContents

lexer :: (Lexeme -> LexMonad a) -> LexMonad a
lexer cont = do
    tok <- readToken
    cont tok
