-- | Golden tests for end-to-end compiler validation
module Golden (spec) where

import Colog.Core (LogAction (..))
import Data.Text (stripEnd)
import Effectful (Eff)
import Effectful.State.Static.Local (execState, modify)
import Error.Diagnose (TabSize (..), WithUnicode (..), prettyDiagnostic')
import Prettyprinter (defaultLayoutOptions, layoutSmart)
import System.Exit (ExitCode (..))
import System.Info (arch)
import System.Process (readProcessWithExitCode)
import Test.Syd (GoldenTest, Spec, describe, expectationFailure, goldenStringFile, it)

import Prettyprinter.Render.Text qualified as Text

import Boilerplate (finaliseEffects, pipelineResShouldSucceed)
import Effectful.Colog (runLogAction)
import Elara.Data.Pretty (Ann, Doc)
import Elara.Error.Diagnose
import Elara.Settings (CompilerSettings (..), defaultSettings)

import Elara qualified
import Elara.Interpreter qualified as Interpreter

availableBackends :: [Elara.Backend]
availableBackends
    | arch == "wasm32" = [Elara.Interpreter] -- WASI can't spawn java
    | otherwise = [Elara.Interpreter, Elara.JVM]

spec :: Spec
spec = describe "Golden tests" $ do
    forM_ availableBackends $ \backend -> describe ("Success tests on backend: " <> show backend) $ do
        it "Runs hello world" $ do
            runGolden defaultSettings backend "simple-1"

        it "Counts to ten" $
            runGolden defaultSettings backend "count-to-ten"

        it "Computes Fibonacci recursively" $
            runGolden defaultSettings backend "recursion"

        it "Currying and partial application" $
            runGolden defaultSettings backend "currying"

        describe "Tuples" $ do
            it "Tuples and pattern matching on tuples" $
                runGolden defaultSettings backend "tuples"

            it "Larger tuples" $
                runGolden defaultSettings backend "bigger-tuples"

        it "Type aliases" $
            runGolden defaultSettings backend "type-aliases"

        it "Expression type ascriptions" $
            runGolden defaultSettings backend "type-ascriptions"

        it "ADTs with pattern matching" $
            runGolden defaultSettings backend "adt-shapes"

        it "Option type and matching" $
            runGolden defaultSettings backend "option-type"

        it "Constructor patterns in annotated polymorphic operators" $
            runGolden defaultSettings backend "adt-operator-patterns"

        it "Higher-order functions (identity, const, flip)" $
            runGolden defaultSettings backend "higher-order"

        it "List operations (map, filter, lambdas)" $
            runGolden defaultSettings backend "list-operations"

        it "Closures capturing variables" $
            runGolden defaultSettings backend "closures"

        it "Nested pattern matching on recursive ADT" $
            runGolden defaultSettings backend "nested-patterns"

        it "Result type with qualified imports" $
            runGolden defaultSettings backend "result-type"

        it "String operations" $
            runGolden defaultSettings backend "string-ops"

        it "IO sequencing with >>" $
            runGolden defaultSettings backend "io-sequencing"

        it "Types and constructors resolve in their own namespaces" $
            runGolden defaultSettings backend "constructor-namespaces"

        it "Constructors used as infix operators" $
            runGolden defaultSettings backend "infix-constructors"

        it "Integer overflow" $
            runGolden defaultSettings backend "integer-overflow"

    -- Golden tests that are supposed to fail, i.e. to test failure
    describe "Error golden tests" $ do
        it "Type mismatch in function argument" $
            runGoldenError defaultSettings "error-type-mismatch"

        it "Undefined variable reference" $
            runGoldenError defaultSettings "error-undefined-var"

        it "Undefined type in annotation" $
            runGoldenError defaultSettings "error-undefined-type"

        it "Parse error surfaces as module not found" $
            runGoldenError defaultSettings "error-parse-missing-expr"

        it "Match arms not indented" $
            runGoldenError defaultSettings "error-parse-match-arms-not-indented"

        it "If branch not indented" $
            runGoldenError defaultSettings "error-parse-then-not-indented"

        it "Else branch not indented" $
            runGoldenError defaultSettings "error-parse-else-not-indented"

        it "Lambda body not indented" $
            runGoldenError defaultSettings "error-parse-lambda-body-not-indented"

        it "Unclosed paren at end of input has no indentation hint" $
            runGoldenError defaultSettings "error-parse-unclosed-paren-eof"

        it "Unclosed list mid-file is not an indentation error" $
            runGoldenError defaultSettings "error-parse-unclosed-list-mid-file"

        it "Dangling operator in nested block is not an indentation error" $
            runGoldenError defaultSettings "error-parse-dangling-operator-nested"

        it "Match without 'with' is not an indentation error" $
            runGoldenError defaultSettings "error-parse-match-missing-with"

        it "Unclosed paren in nested block at end of input is not an indentation error" $
            runGoldenError defaultSettings "error-parse-unclosed-paren-nested-eof"

        it "Missing else body at end of input is not an indentation error" $
            runGoldenError defaultSettings "error-parse-missing-else-body-nested-eof"

        it "Missing then body followed by the next declaration" $
            runGoldenError defaultSettings "error-parse-missing-then-body-before-decl"

        it "Missing else body followed by the next declaration" $
            runGoldenError defaultSettings "error-parse-missing-else-body-before-decl"

        it "Match arm with no indented body" $
            runGoldenError defaultSettings "error-parse-missing-arm-body"

        it "Duplicate definition" $
            runGoldenError defaultSettings "error-duplicate-def"

        it "If expression without else branch" $
            runGoldenError defaultSettings "error-if-no-else"

        it "Unclosed list literal" $
            runGoldenError defaultSettings "error-unclosed-list"

        it "Trailing operator with no right operand" $
            runGoldenError defaultSettings "error-trailing-operator"

        it "Expression annotation that doesn't match the expression's type" $
            runGoldenError defaultSettings "error-annotation-mismatch"

        it "Block whose last statement is a let binding" $
            runGoldenError defaultSettings "error-desugar-block-ends-with-let"

        it "Multi-statement block whose last statement is a let binding" $
            runGoldenError defaultSettings "error-desugar-block-ends-with-let-multi"

        it "Block whose last statement is a monadic let binding" $
            runGoldenError defaultSettings "error-desugar-block-ends-with-let-bang"

        describe "Rename error golden tests" $ do
            it "Explicit import of a name that doesn't exist in the module" $
                runGoldenError defaultSettings "error-rename-nonexistent-import"

            it "Type alias body references an unbound type variable" $
                runGoldenError defaultSettings "error-rename-unknown-type-var"

            it "Type alias that refers to itself" $
                runGoldenError defaultSettings "error-rename-recursive-alias"

            it "Annotation that doesn't exist" $
                runGoldenError defaultSettings "error-annotation-unknown-name"

            it "A type name used as an annotation" $
                runGoldenError defaultSettings "error-rename-type-as-annotation"

            it "A type name used as an expression" $
                runGoldenError defaultSettings "error-rename-type-as-expression"

            it "A type name used as a pattern" $
                runGoldenError defaultSettings "error-rename-type-as-pattern"

            it "A type name used as an infix operator" $
                runGoldenError defaultSettings "error-rename-type-as-infix"

            it "A qualified type name used as an expression" $
                runGoldenError defaultSettings "error-rename-qualified-type-as-expression"

            it "A constructor used as a type" $
                runGoldenError defaultSettings "error-rename-constructor-as-type"

            it "A qualified constructor used as a type" $
                runGoldenError defaultSettings "error-rename-qualified-constructor-as-type"

            it "A constructor defined by two types" $
                runGoldenError defaultSettings "error-rename-ambiguous-constructor"

            it "A type alias used as a constructor has no suggestions" $
                runGoldenError defaultSettings "error-rename-alias-as-expression"

            it "A constructor that doesn't exist" $
                runGoldenError defaultSettings "error-rename-unknown-constructor"

    describe "Type inference characterisation" $ do
        describe "Generalises where it should" $ do
            forM_ availableBackends $ \backend -> describe ("On backend " <> show backend) $ do
                it "A let-bound identity is usable at two types" $
                    runGolden defaultSettings backend "inferred-polymorphism"

                it "A let binding is polymorphic in its argument but not in what it captures" $
                    runGolden defaultSettings backend "inferred-polymorphism-capture"

                it "A let-bound higher-order function is sufficiently polymorphic" $
                    runGolden defaultSettings backend "inferred-polymorphism-nested"

                it "A recursive let is generalised once its group is solved" $
                    runGolden defaultSettings backend "recursive-let-polymorphism"

        describe "Does not over-generalise a lambda-bound variable" $ do
            it "bound directly by a local let" $
                runGoldenError defaultSettings "error-over-generalisation"

            it "reached through a pattern match" $
                runGoldenError defaultSettings "error-over-generalisation-pattern-match"

            it "captured by a local function" $
                runGoldenError defaultSettings "error-over-generalisation-closure"

            it "shared across a mutually recursive group" $
                runGoldenError defaultSettings "error-over-generalisation-mutual"

        describe "Rejects ill-typed programs" $ do
            it "Self application is an infinite type" $
                runGoldenError defaultSettings "error-occurs-check"

            it "A signature more polymorphic than its body" $
                runGoldenError defaultSettings "error-annotation-too-polymorphic"

        it "Rejects integer literals that are too long" $ do
            runGoldenError defaultSettings "error-int-too-long"

runGolden :: CompilerSettings -> Elara.Backend -> FilePath -> GoldenTest String
runGolden settings backend goldenName = do
    let inputPrefix = "test/test_resources/golden_inputs/"
    let compilerSettings =
            settings
                { mainFile = Just (inputPrefix <> goldenName <> ".elr")
                , outputDir = "test/build/" <> show backend <> "/" <> goldenName
                }
    goldenStringFile ("test/test_resources/golden_outputs/" <> goldenName <> ".txt") $ do
        case backend of
            Elara.Interpreter -> runInterpreterCapture compilerSettings
            Elara.JVM -> runJVMCapture compilerSettings

runInterpreterCapture :: CompilerSettings -> IO String
runInterpreterCapture compilerSettings = do
    output <-
        pipelineResShouldSucceed $
            finaliseEffects $
                runLogAction (LogAction (const pass) :: LogAction (Eff _) (Doc Ann)) $
                    Elara.withCompilerEnv compilerSettings $
                        execState ([] :: [Text]) $
                            Interpreter.interpretInterpreterOutput (modify . (:)) $
                                Interpreter.runInterpreter Interpreter.run

    pure (toString $ stripEnd $ unlines $ reverse output)

-- | Run a compiled java class, intercepting and returning the stdout output
runJVMCapture :: CompilerSettings -> IO String
runJVMCapture compilerSettings = do
    _ <-
        pipelineResShouldSucceed $
            finaliseEffects $
                runLogAction (LogAction (const pass) :: LogAction (Eff _) (Doc Ann)) $
                    Elara.withCompilerEnv compilerSettings $
                        Elara.compile compilerSettings (Elara.CompileAndEmit Elara.JVM)

    (code, out, err) <- readProcessWithExitCode "java" ["-cp", compilerSettings.outputDir, "Main"] ""
    case code of
        ExitSuccess -> pure (toString $ stripEnd $ fromString out)
        ExitFailure n -> expectationFailure $ "java exited with " <> show n <> "\n--- stderr ---\n" <> err <> "\n--- stdout ---\n" <> out

-- | Run a golden test that expects compiler failure, comparing the diagnostic output
runGoldenError :: CompilerSettings -> FilePath -> GoldenTest String
runGoldenError settings goldenName = do
    let inputPrefix = "test/test_resources/golden_inputs/"
    let compilerSettings =
            settings
                { mainFile = Just (inputPrefix <> goldenName <> ".elr")
                }
    goldenStringFile ("test/test_resources/golden_outputs/" <> goldenName <> ".txt") $ do
        (reports, _result) <-
            finaliseEffects $
                runLogAction (LogAction (const pass) :: LogAction (Eff _) (Doc Ann)) $
                    Elara.withCompilerEnv compilerSettings $
                        execState ([] :: [Text]) $
                            Interpreter.interpretInterpreterOutput (modify . (:)) $
                                Interpreter.runInterpreter Interpreter.run
        when (null reports) $
            expectationFailure "Expected compiler error but compilation succeeded"
        diag <- reportsToDiagnostic reports
        let rendered = prettyDiagnostic' WithUnicode (TabSize 4) diag
        let plainText = Text.renderStrict $ layoutSmart defaultLayoutOptions rendered
        pure (toString plainText)
