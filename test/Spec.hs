import Test.Syd (Spec, describe, sydTest)

import CoreToCore qualified
import Golden qualified
import Infer qualified
import LSP qualified
import Lex qualified
import LiftClosures qualified
import Logging qualified
import ModuleResolution qualified
import Parse qualified
import Shunt qualified
import Stdlib qualified
import ToANF qualified

main :: IO ()
main = do
    sydTest spec

spec :: Spec
spec = do
    describe "Lexing test" Lex.spec
    describe "Parsing Test" Parse.spec
    describe "Infer Test" Infer.spec
    describe "Shunt Test" Shunt.spec
    describe "Closure Lifting Test" LiftClosures.spec
    describe "Core-to-Core Test" CoreToCore.spec
    describe "ToANF Test" ToANF.spec

    describe "Golden Test" Golden.spec
    describe "Logging Test" Logging.spec
    describe "LSP Test" LSP.spec
    describe "Module resolution" ModuleResolution.spec
    describe "Stdlib Test" Stdlib.spec
