{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE UndecidableInstances #-}

module Elara.Rules where

import Elara.AST.Module (Module (..), Module' (..))
import Elara.AST.Region (unlocated)
import Elara.Core.LiftClosures (runGetClosureLiftedModuleQuery)
import Elara.CoreToCore (runGetANFCoreModuleQuery, runGetFinalisedCoreModuleQuery, runGetOptimisedCoreModuleQuery)
import Elara.Desugar (getDesugaredModule)
import Elara.Error (throwElaraError)
import Elara.Lexer.Reader (getLexedFile)
import Elara.ModuleResolution (findModuleFiles, searchPaths)
import Elara.Parse (getParsedFileQuery, getParsedModuleQuery)
import Elara.Query
import Elara.ReadFile (ModulePathError (..), getInputFiles, runGetFileContentsQuery)
import Elara.SCC (buildSCCs, runFreeVarsQuery, runReachableSubgraphQuery)
import Elara.Settings (CompilerSettings (..))
import Elara.Shunt (runGetOpInfoQuery, runGetOpTableInQuery)
import Elara.SourceFiles (SourcePath (..))
import Elara.ToCore (runGetCoreModuleQuery, runGetDataConQuery, runGetTyConQuery)
import Elara.TypeInfer (runGetTypeAliasQuery, runInferSCCQuery, runKindOfQuery, runTypeCheckedDeclarationQuery, runTypeCheckedExprQuery, runTypeOfQuery)

import Elara.JVM.Query qualified
import Rock qualified

rules :: HasCallStack => CompilerSettings -> Rock.Rules Query
rules compilerSettings key = case key of
    GetCompilerSettings -> pure compilerSettings
    InputFiles -> getInputFiles compilerSettings
    GetFileContents fp -> runGetFileContentsQuery fp
    LexedFile fp -> getLexedFile fp
    ParsedFile fp -> getParsedFileQuery fp
    ModulePath mn -> do
        -- Check main file first (parses main file to check declared name)
        let checkMain = case compilerSettings.mainFile of
                Nothing -> pure Nothing
                Just mainFile -> do
                    let mainPath = SourcePath mainFile
                    Module _ m <- Rock.fetch (Elara.Query.ParsedFile mainPath)
                    pure (if moduleName m ^. unlocated == mn then Just mainPath else Nothing)

        maybeMain <- checkMain
        case maybeMain of
            Just p -> pure p
            Nothing ->
                findModuleFiles compilerSettings mn >>= \case
                    [] -> throwElaraError $ ModuleNotFound mn (searchPaths compilerSettings mn)
                    [single] -> pure single
                    multiple -> throwElaraError $ MultipleModulePaths mn (map sourceFilePath multiple)
    ParsedModule mn -> getParsedModuleQuery mn
    DesugaredModule mn -> getDesugaredModule mn
    ModuleByName @ast mn -> getModuleByName @ast mn
    DeclarationByName @ast name -> getDeclarationByName @ast name
    RequiredDeclarationByName @ast name -> getRequiredDeclarationByName @ast name
    ConstructorDeclaration @ast conRef -> getConstructorDeclaration @ast conRef
    DeclarationAnnotations @ast name -> getDeclarationAnnotations @ast name
    DeclarationAnnotationsOfType @ast (name, annotationName) -> getDeclarationAnnotationsOfType @ast (name, annotationName)
    GetOpInfo opName -> runGetOpInfoQuery opName
    GetOpTableIn mn -> runGetOpTableInQuery mn
    FreeVarsOf name -> runFreeVarsQuery name
    ReachableSubgraphOf name -> runReachableSubgraphQuery name
    GetSCCsOf name -> do
        subgraph <- runReachableSubgraphQuery name
        pure $ buildSCCs subgraph
    SCCKeyOf _ -> error "SCCKeyOf not implemented"
    TypeCheckedExpr exprId -> runTypeCheckedExprQuery exprId
    TypeCheckedDeclaration name -> runTypeCheckedDeclarationQuery name
    InferSCC sccKey -> runInferSCCQuery sccKey
    TypeOf key -> runTypeOfQuery key
    KindOf qtn -> runKindOfQuery qtn
    GetTypeAlias qtn -> runGetTypeAliasQuery qtn
    GetCoreModule mn -> runGetCoreModuleQuery mn
    GetTyCon qn -> runGetTyConQuery qn
    GetDataCon qn -> runGetDataConQuery qn
    GetOptimisedCoreModule mn -> runGetOptimisedCoreModuleQuery mn
    GetANFCoreModule mn -> runGetANFCoreModuleQuery mn
    GetClosureLiftedModule mn -> runGetClosureLiftedModuleQuery mn
    GetFinalisedCoreModule mn -> runGetFinalisedCoreModuleQuery mn
    -- JVM Backend Queries
    GetJVMIRModule mn -> Elara.JVM.Query.runGetJVMIRModuleQuery mn
    GetJVMClassFiles mn -> Elara.JVM.Query.runGetJVMClassFilesQuery mn
    GetJVMClassBytes mn -> Elara.JVM.Query.runGetJVMClassBytesQuery mn
