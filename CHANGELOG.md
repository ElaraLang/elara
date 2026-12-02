# Changelog

All notable changes to this project will be documented in this file.

Note that while Elara follows SemVer where possible, most of the source code is not considered public API with regards to breaking changes.
As such, breaking changes may occur between minor versions until a stable release of the language.

## [0.3.0](https://github.com/ElaraLang/elara/compare/v0.2.0...v0.3.0) (2026-12-02)


### Features

* **stdlib:** add `Char.isSpace` ([5522f2d](https://github.com/ElaraLang/elara/commit/5522f2d46e7d23bc47e7d858f3d52560bc94a00b))
* **stdlib:** add `Option.??` and `Option.map` ([41e8be8](https://github.com/ElaraLang/elara/commit/41e8be861c48d0453807ae6455ebb04e8bf60246))
* **stdlib:** greatly expand the stdlib's list and string functions ([332e61a](https://github.com/ElaraLang/elara/commit/332e61a2a61e1d76b90c3be99ab6108383de3a5d))
* use 64-bit integers everywhere ([b86f91a](https://github.com/ElaraLang/elara/commit/b86f91a67e4d6aa709abc00f9d143cbbd53a5266))


### Bug Fixes

* **jvm:** nonexhaustive pattern match ([aeb91c5](https://github.com/ElaraLang/elara/commit/aeb91c56008ecf00beaee546ace4f7ef455e6835))
* **pretty:** add `Pretty RealSourceRegion` instance ([5664fe3](https://github.com/ElaraLang/elara/commit/5664fe3936170c7555e9eb96c639d1ff3525eb36))
* **stdlib:** add missing associativity & fixity annotations to standard operators ([24b8628](https://github.com/ElaraLang/elara/commit/24b862801866729d476cd2ef5ea3f5204db0c1df))


### Performance Improvements

* **interpreter:** match constructors by name ([c5b5357](https://github.com/ElaraLang/elara/commit/c5b535769edb51ee7db81dbf004ca61328224164))
* **interpreter:** pass the local environment as an implicit parameter ([fe7710f](https://github.com/ElaraLang/elara/commit/fe7710f677f3dbbcd6acbdb41dc97923e32b6b84))
* **interpreter:** run interpreter on pre-ANF core rather than post-ANF ([5f9163c](https://github.com/ElaraLang/elara/commit/5f9163c4ce4b75baed74cb5fa1c96c75e31d3c9d))
* **interpreter:** use a static effect stack ([ddd4d00](https://github.com/ElaraLang/elara/commit/ddd4d00a03f8643676975d827940a957cd15e034))
* **interpreter:** use more efficient `Map` representation for storing values of local variables ([b4f6e43](https://github.com/ElaraLang/elara/commit/b4f6e436c0fb39391d0b82145682392e1abd59c6))
* **logging:** inline a debug function ([f80b9d3](https://github.com/ElaraLang/elara/commit/f80b9d36112276b7eec3dbc663c8b0abef4b4433))
* **logging:** Use a static representation of `StructuredDebug` to reduce runtime cost of disabled log level calls ([22569d9](https://github.com/ElaraLang/elara/commit/22569d93d8a0c25cbea7c52b8a0c136c3cebb3e4))
* update RTS options to improve performance ([5c7eb57](https://github.com/ElaraLang/elara/commit/5c7eb5755e62f04c9ff6ec14ae146fa0ff8a2a17))

## [0.2.0](https://github.com/ElaraLang/elara/compare/v0.1.0...v0.2.0) (2026-12-01)


### Features

* :label: Add basic higher-kinded type support ([28bb0af](https://github.com/ElaraLang/elara/commit/28bb0afc4c0d4158c0ddda953b2af56e830fd161))
* :loud_sound: Improve CallStack collection in query system ([c6db430](https://github.com/ElaraLang/elara/commit/c6db430ddd912faa9c6c51762b76125c447bbe17))
* :sparkles: Add pretty instance for 6-tuple ([1189208](https://github.com/ElaraLang/elara/commit/118920892de6df9abac0afc92ff733203f01765f))
* :sparkles: add type annotation / ascription syntax ([7351516](https://github.com/ElaraLang/elara/commit/7351516b2c8f68f4165c522a338a40be8bd0c053))
* :sparkles: Allow certain AST elements to be assigned polytypes ([43022fe](https://github.com/ElaraLang/elara/commit/43022fe145869564df71a763160b870992a1b762))
* Actually implement closure lifting ([67bfbb4](https://github.com/ElaraLang/elara/commit/67bfbb4cf46b3dc941434f745e81fbfd07f7bf5c))
* Add (barely supported) Float type ([bf70f56](https://github.com/ElaraLang/elara/commit/bf70f565e7394061ae7e7cd99fa64147d16819ec))
* add `pure` IO prim ([6cecf3b](https://github.com/ElaraLang/elara/commit/6cecf3b0a165f408212c967910d4b4d0b2337fce))
* Add a half-finished `getArgs` primitive ([35c7de6](https://github.com/ElaraLang/elara/commit/35c7de641e9a0ab1638030c81da8cc31d83f6863))
* add more error codes ([0792ed4](https://github.com/ElaraLang/elara/commit/0792ed499722d5e5628a0cb689a74576ff6d7f1a))
* Add support for `hiding` declarations in imports ([d803bec](https://github.com/ElaraLang/elara/commit/d803bec7a9a637a7b20b536ceec269e2bb060dc5))
* add support for getArgs and readFile primops in jvm backend ([1107294](https://github.com/ElaraLang/elara/commit/11072949e9311ba8f3e4f516489c61f6b849bd34))
* allow passing custom program arguments ([10e7e15](https://github.com/ElaraLang/elara/commit/10e7e1532566554fabcefcf0b0faf2ef28bc0887))
* **annotations:** Implement basic annotation checking for shunter! ([10d4533](https://github.com/ElaraLang/elara/commit/10d4533d559759177e278e5aa110f69bc34c0ae0))
* **annotations:** thread annotation types through ast ([9747b6a](https://github.com/ElaraLang/elara/commit/9747b6a3e87fbd298f21d3591accc2f5135d71fa))
* **ci:** Update Nix CI Action to run flake checks ([112168d](https://github.com/ElaraLang/elara/commit/112168de4b97944bc661ff90c802f16d47854f6a))
* **core:** :art: Add the primitive `doubleCon` name to Elara.Prim.Core ([78cf21b](https://github.com/ElaraLang/elara/commit/78cf21bba1c6e27123db80c5c0d62373342ad8fd))
* **core:** :bug: Fix/improve core type checking of patterns ([fe74822](https://github.com/ElaraLang/elara/commit/fe74822ecd5e6dcbe1c8b7b4fdbc15bd2dc9ab72))
* **core:** :safety_vest: Add a check for pattern matches missing binders in core typecheck ([9f6eac6](https://github.com/ElaraLang/elara/commit/9f6eac69f6622529cff0325f3c79a27c3f346d6c))
* **core:** :sparkles: Add a function to calculate ("infer"?) the type of a core expression ([34ac8e6](https://github.com/ElaraLang/elara/commit/34ac8e633e92cb8343b92f6389f7680c870d4eb0))
* **core:** :sparkles: Add match inference for core tc ([17af4fc](https://github.com/ElaraLang/elara/commit/17af4fc8d9e41338955bdcf0404283904214d367))
* **core:** :sparkles: Core type checking! ([72cac00](https://github.com/ElaraLang/elara/commit/72cac00c63ae90e7baedb6342261b1e631d2ffd9))
* embed the JVM stdlib into the binary for more portabiltiy ([36d2512](https://github.com/ElaraLang/elara/commit/36d2512b8200ece69f24c9a55bc73a4d0580e775))
* **emit:** :sparkles: Add JVM IR and JVM Emitting ([26cd24e](https://github.com/ElaraLang/elara/commit/26cd24ed66e98517905caffdc2d4935065eb70a5))
* **emit:** update emitter code to use updated h2jvm and various improvements ([85f8fe4](https://github.com/ElaraLang/elara/commit/85f8fe419b94f9bab5cddc1ab808969310f5ead7))
* **examples:** add simple shapes example ([ce9a730](https://github.com/ElaraLang/elara/commit/ce9a73099b05c65a06abb83f117d12d1ed10cf48))
* first draft of monadic let and let-in (`let!`) ([7ed59bf](https://github.com/ElaraLang/elara/commit/7ed59bf409cdb460e4f9b1179351434db5cc5c15))
* **grammar:** add script to generate a TextMate grammar for Elara ([1683648](https://github.com/ElaraLang/elara/commit/16836484939fc294d2b6ea9e4247eacdc4d5cc8c))
* Implement tuple types ([4a187d7](https://github.com/ElaraLang/elara/commit/4a187d7648cd49a587a10f6cbe9728df29a72fc6))
* Improve module system significantly making it more flexible ([3e78ed5](https://github.com/ElaraLang/elara/commit/3e78ed5e43b2e67a9b940ea15683ba2c9f9c5ce6))
* Improve parser errors ([54f3e0b](https://github.com/ElaraLang/elara/commit/54f3e0bb9297ecc88a6f522bbd241a524776b4b0))
* improve support of larger tuples ([3de4907](https://github.com/ElaraLang/elara/commit/3de49076dfa1aafb3de5be219ee4251b09c18c20))
* **interpreter:** :sparkles: Interpreter correctly handles type applications now! ([6e23029](https://github.com/ElaraLang/elara/commit/6e230296cae98d4d05cc7e290c860552a2ebb1ff))
* **interpreter:** :sparkles: It works! Mostly ([49d49a2](https://github.com/ElaraLang/elara/commit/49d49a23d762961e8b028d5223d021eb0949201f))
* **interpreter:** add a hardcoded toString case for Tuples ([5d83ff2](https://github.com/ElaraLang/elara/commit/5d83ff27912f33204cff57c399ce676d5bd5750e))
* **interpreter:** Add a nice print output for tuple and list ([0e94eca](https://github.com/ElaraLang/elara/commit/0e94ecab8b4146b50d3dd35a84b807096a401610))
* **interpreter:** add more prim ops ([f165b89](https://github.com/ElaraLang/elara/commit/f165b89235abf4cc511c20fa58fbef2ae6f5ea35))
* **interpreter:** Add prim `ReadFile` support ([38ae34f](https://github.com/ElaraLang/elara/commit/38ae34f5d59a222fa4eeca7394eadddbb6e8e9b4))
* **interpreter:** implement integer division (/) and modulo (%) ([e6a8c6f](https://github.com/ElaraLang/elara/commit/e6a8c6f658dbe912356ec772d93005c6ae9c43e7))
* **interpreter:** Large interpreter improvements and bugfixes ([c6747ca](https://github.com/ElaraLang/elara/commit/c6747ca1c683b5d1b7e073fb120ea36cc9c551a0))
* **interpreter:** make stringCons primitive work ([6e0db02](https://github.com/ElaraLang/elara/commit/6e0db02b4b26a7f481f39e93b50797f5bdb5cb19))
* **lexer:** Improve indentation handling ([4c3e6eb](https://github.com/ElaraLang/elara/commit/4c3e6ebfe866186d5a085adde82feadfcad10db7))
* **lexer:** Improve lexer's robustness wrt indentation and closing parentheses ([4748cc7](https://github.com/ElaraLang/elara/commit/4748cc7a8b978bde97631dc6d5bf56a9a7bc1fdb))
* **lexer:** place layout break tokens at the end of the last real token ([4423c1a](https://github.com/ElaraLang/elara/commit/4423c1a566c577abc901516c983787100d52a984))
* **lexer:** stop closing open layout blocks at end of input ([310d9da](https://github.com/ElaraLang/elara/commit/310d9dacbaf3bcbb6b19f5f4c6e5998af6a1f6e4))
* **lexer:** Support comments properly ([d08bf58](https://github.com/ElaraLang/elara/commit/d08bf58000efc51c2fbf01a4c331678ceba0baec))
* **logging:** Improve pretty output of some elements ([7e17b22](https://github.com/ElaraLang/elara/commit/7e17b228cca625043d7671e8c88d1f41585fd8cc))
* **logging:** Write logs to a file because they're getting big! And properly use terminal width now ([3fe538c](https://github.com/ElaraLang/elara/commit/3fe538c928aa795d65e2e006bce390382df927c6))
* **lsp:** add diagnostic mapping from elara to lsp ([df6dab6](https://github.com/ElaraLang/elara/commit/df6dab6eb3c0f41068bd02d139076fad41f2636f))
* **lsp:** Add Elara&lt;-&gt;LSP position and region converting boilerplate ([cdc4e3a](https://github.com/ElaraLang/elara/commit/cdc4e3acf805229e2ed937dd331ee9293412d3d0))
* **lsp:** Add function to filter out duplicate errors ([17f474b](https://github.com/ElaraLang/elara/commit/17f474b149dfef22e481b73e1314b8720138fa5e))
* **lsp:** Check documents while typing before they're saved to disk ([b0a9fb2](https://github.com/ElaraLang/elara/commit/b0a9fb2695e06cbe3a4aadaa424a729d668e5ee9))
* **lsp:** set up in-memory file system overlay effect ([1d02855](https://github.com/ElaraLang/elara/commit/1d0285570e82d351b4d21a400e0278d8bd250f22))
* **lsp:** wire up basic LSP impl with error reporting and hover to display errors ([597db37](https://github.com/ElaraLang/elara/commit/597db3759fa1ae7bfa64e7d8e4bb4f6a5530060e))
* **main:** :lipstick: Introduce proper CLI ([1f35590](https://github.com/ElaraLang/elara/commit/1f355903199d4c486429285f338d9a1e44af48ff))
* **main:** Add support for capturing a query graph and rendering as D2 ([c2e0c63](https://github.com/ElaraLang/elara/commit/c2e0c637c488df8fc4afb5daf4ba37d778686f5d))
* **main:** Make debug output toggleable again ([267e7a8](https://github.com/ElaraLang/elara/commit/267e7a8634e8a1c29de86c3db33535defbfb5a7a))
* **nix:** Enable actionlint in treefmt configuration ([ce014f6](https://github.com/ElaraLang/elara/commit/ce014f63a4beb4f0a45abe819fb94f33f18944a8))
* **parse:** hint when a block's body isn't indented far enough ([9b9a30d](https://github.com/ElaraLang/elara/commit/9b9a30dacc83b5a693fc228d42a451b8ec50ef58))
* **parser:** Allow infix patterns in declarations, eg `let x + y = ...` ([81dad53](https://github.com/ElaraLang/elara/commit/81dad531db85ba8e6cb581c995569111ac1c99e5))
* **parse:** report ExpectedIndentation (E0006) when a block body isn't indented ([0c994af](https://github.com/ElaraLang/elara/commit/0c994afe9d39653ea305bea30757932d1d60f440))
* **parser:** Parse tuple types ([8fea9ca](https://github.com/ElaraLang/elara/commit/8fea9ca5e0a2d10f365b5fc1a9eaebfc42da92fb))
* **parser:** start work parsing annotations ([a4bcbc6](https://github.com/ElaraLang/elara/commit/a4bcbc6961d813b7b1424d4ca66ccd3187f37ed5))
* **pattern-matching:** Make pattern matching compilation work... ([b15cc93](https://github.com/ElaraLang/elara/commit/b15cc937f2c580ede3ad40c8f2f4ddcb4e4e6b86))
* **pretty:** add Pretty CallStack instance ([5644720](https://github.com/ElaraLang/elara/commit/56447201839ba9c9c340e4f23d8fa56d687bc595))
* **pretty:** highlight `def` as a keyword ([d9e552f](https://github.com/ElaraLang/elara/commit/d9e552f25b0f0176a2abbdfe810845feba56d489))
* Properly implement closure lifting, including tests ([d96db34](https://github.com/ElaraLang/elara/commit/d96db346d4ccb91fdab43b81f006c5265e593574))
* **query:** Integrate JVM backend into Rock query system ([82f9211](https://github.com/ElaraLang/elara/commit/82f9211e4f114c5a44f5535d3fc9caedbb616a93))
* **stdlib:** add (&gt;&gt;) operator for IO sequencing ([70601d3](https://github.com/ElaraLang/elara/commit/70601d37b85556bd8918795812e4123d06073f3b))
* **stdlib:** add `List.map` ([130a5ae](https://github.com/ElaraLang/elara/commit/130a5ae19b2f2fdc8213001dcb4e8775a77a456a))
* **stdlib:** Add a `Result` type to stdlib and improve the json parser example's error messages ([262e4d8](https://github.com/ElaraLang/elara/commit/262e4d8163952b61779455e50b8ca777c0e7f681))
* **stdlib:** Add divide and remainder to JVM prelude ([d9ec22e](https://github.com/ElaraLang/elara/commit/d9ec22e98e50ab66e800cfbba8eaffcbee0948b0))
* **stdlib:** Add some fun new library functions ([c216c55](https://github.com/ElaraLang/elara/commit/c216c553282fd9490f1c7f9ca00548106be6f9f5))
* **stdlib:** General stdlib improvements ([5acb092](https://github.com/ElaraLang/elara/commit/5acb092f56a8a3a9d6fc401497109babe1f9c26b))
* **stdlib:** Lots of stdlib additions! ([79f6e77](https://github.com/ElaraLang/elara/commit/79f6e776a4cb0282bea23dc623677cbcd105791d))
* **stdlib:** make elara source stdlib portable by bundling into binary ([ecda257](https://github.com/ElaraLang/elara/commit/ecda257b9cd30d9723fad9a797a0607d38d35a8c))
* **stdlib:** Make json_parser example round-trip ([2ca4c48](https://github.com/ElaraLang/elara/commit/2ca4c48feaa11ce57e91d3836cb77731764afcce))
* **stdlib:** Support (x, y) tuple syntax in patterns ([6f157ff](https://github.com/ElaraLang/elara/commit/6f157ff194c7650ded1ce1c9e6f94b22d834aa1e))
* Support qualified imports ([1022ba8](https://github.com/ElaraLang/elara/commit/1022ba8a08bb5859b85d2828ed752cd6e3604c39))
* Support type aliases ([3befe85](https://github.com/ElaraLang/elara/commit/3befe85496a75250929e02d926cca8abd390e371))
* Tie closure lifting into query system ([7bd42ef](https://github.com/ElaraLang/elara/commit/7bd42ef76317de54ac4b6acf0173e66e9d057c23))
* **to-core:** :sparkles: Add the main conversion functionality back ([35201bd](https://github.com/ElaraLang/elara/commit/35201bda746ed2aef70e7cda3b513fc053f49801))
* **to-core:** :sparkles: Get very basic (and probably super buggy) conversion to ANF working! ([2283e6c](https://github.com/ElaraLang/elara/commit/2283e6c089058a6d2a80617a3f4c177b62e772e4))
* **to-core:** :sparkles: Implement recursive let detection for to-core ([8c72069](https://github.com/ElaraLang/elara/commit/8c72069ff3aba2fb72206de4ce9ee9b5202f7574))
* **to-core:** :sparkles: Start to reimplement to-core phase ([7e46451](https://github.com/ElaraLang/elara/commit/7e46451412cc79c9dba40281d85b8e721923038b))
* **to-core:** :zap: Add a core-to-core pass which removes reundant let-in's ([0d3bc53](https://github.com/ElaraLang/elara/commit/0d3bc5397c8b6754c3ebd2c64373844249d78684))
* **to-core:** Add ADT to-core back ([f831ee5](https://github.com/ElaraLang/elara/commit/f831ee523d97fce5069ee8ebc7c67768c5df3f3b))
* **type-infer:** :lipstick: Improve output of NotFunctionType error ([2508123](https://github.com/ElaraLang/elara/commit/25081239a78878b089460c85e2c0465072b0ccb2))
* **type-infer:** :lipstick: Improve presentation of ScalarMismatch error ([e1410f4](https://github.com/ElaraLang/elara/commit/e1410f4c17c581039f64c987c4cddf02319a8c91))
* **type-infer:** :loud_sound: Add pretty instance for ReachableSubgraph ([60a1584](https://github.com/ElaraLang/elara/commit/60a15842c0a4d88e6ed3fe2cbbbea7baa37ba840))
* **type-infer:** :sparkles: Add type applications! ([542189b](https://github.com/ElaraLang/elara/commit/542189b1e391d2c9c2cf840dac0678a43a9483ce))
* **type-infer:** :technologist: Significantly improve type errors ([dff0441](https://github.com/ElaraLang/elara/commit/dff04418827e4221247170d5deed72db821fc388))
* **type-infer:** add pattern arity mismatch error ([55a7701](https://github.com/ElaraLang/elara/commit/55a770126c01a95da1fbbba939693ce00645ae3e))
* **type-infer:** Basic type inference for ADTs ([c259e89](https://github.com/ElaraLang/elara/commit/c259e89c348f33b0067619e2cbe8d3ce963250d3))
* Update jvm stdlib, adding more useful features ([9cdd42f](https://github.com/ElaraLang/elara/commit/9cdd42f953bf044811b2b902e8cf6a83ffcc7714))
* **vscode:** add a VS Code extension with highlighting and an LSP client ([9067689](https://github.com/ElaraLang/elara/commit/90676898593e4407b921f360b1fb4586b94036b8))


### Bug Fixes

* :thread: Update RTS flags to prevent threading issues ([b0fc917](https://github.com/ElaraLang/elara/commit/b0fc917c583137868e55fe0417b5c93a514d5dcd))
* **annotations:** fix crash and make prim compile ([4824e9f](https://github.com/ElaraLang/elara/commit/4824e9faf4b3164221e6ec7bf0748b90f6164689))
* **ast:** :rotating_light: Fix tests etc not compiling ([56a2dfb](https://github.com/ElaraLang/elara/commit/56a2dfb33f6eb27d9a68a44bc818a0d7e071f2c4))
* **ast:** Fix `RealSourceRegion` `Semigroup` instance being non-associative ([25f4b32](https://github.com/ElaraLang/elara/commit/25f4b324d99ce4e345011435c973616d73fd8382))
* **ast:** Fix some location based bugs ([ba416a7](https://github.com/ElaraLang/elara/commit/ba416a7ac5b52d587d958cb126cfd1017b6c8f0f))
* **ast:** Significantly simplify (sort of) `Plated` stuff ([1b75979](https://github.com/ElaraLang/elara/commit/1b75979182e01eb44720bfbb440fc9505e8361b6))
* badly formatted (well, supposedly) github action script ([bbbda6e](https://github.com/ElaraLang/elara/commit/bbbda6e68cba652249f67886398d17341aa14ffb))
* **cabal:** Make sure we compile with -threaded ([4d9d4c5](https://github.com/ElaraLang/elara/commit/4d9d4c54a006e4a95923056ceb6cda847c4dfa85))
* **cli:** exit with a failure code when compilation fails ([f09990a](https://github.com/ElaraLang/elara/commit/f09990a5a36b2dfacb52b85ff8785e86d77d30dc))
* **cli:** print compiler messages to stderr ([aa14f90](https://github.com/ElaraLang/elara/commit/aa14f900a21a90f03fef414892047b48d851af7d))
* compiler error ([a5470f2](https://github.com/ElaraLang/elara/commit/a5470f2c7a5612e3ed13e9f5c1faacca4724bd92))
* **core:** fix(core):  ([19e66d7](https://github.com/ElaraLang/elara/commit/19e66d77f530cdba24c8fba7c0503ebb639bfa23))
* **core-to-core:** do not lift top level lambdas ([b7d3ea1](https://github.com/ElaraLang/elara/commit/b7d3ea144e6cb745f3e7cb9c810c06a8aea6ee6f))
* **core:** :bug: Fix `exprType` for polymorphic function applications ([29fe7cc](https://github.com/ElaraLang/elara/commit/29fe7cc0fe087cee15bbee9efba86a26e83a9372))
* **core:** :bug: Fix core type checking for some cases ([c0c0c01](https://github.com/ElaraLang/elara/commit/c0c0c01cfe67851c276052157fc53cbcb22ee26f))
* **core:** :bug: Fix core typecheck incorrectly reporting unbound vars ([b5e0972](https://github.com/ElaraLang/elara/commit/b5e0972800eaee8c5f40c800bd9ce5c2257e2fa0))
* **core:** :bug: Fix lambda ANF transformations ([a3c86e9](https://github.com/ElaraLang/elara/commit/a3c86e98eebadfc0a4416876e673e212ab036d61))
* **core:** :bug: Fix recursive let binds not being converted to ANF correctly ([d6ffdee](https://github.com/ElaraLang/elara/commit/d6ffdee9bcff8039d2d8e969ed1f17007c6f298b))
* **core:** :bug: Fix recursive lets (aptly) infinite looping when being converted to ANF ([34a0633](https://github.com/ElaraLang/elara/commit/34a063303e27f825a41787172ee4366ef8c75a4e))
* **core:** :bug: Fix ToANF incorrectly handling lets ([6dec072](https://github.com/ElaraLang/elara/commit/6dec0726cf8052869ff5f400d38c192bc18e2019))
* **core:** :bug: Fix/implement 'HasDependencies (CoreModule bind)' ([9230cd1](https://github.com/ElaraLang/elara/commit/9230cd101020bb1bad4476a7422982bcc9320907))
* **core:** Correct implementation of equalUnderSubst function and tidy up code ([b96b7fc](https://github.com/ElaraLang/elara/commit/b96b7fc329e405a1b47a0d80713f91dec276c2ab))
* **core:** Fix bug in `FreeCoreVars` implementation for ANF ([2f7af58](https://github.com/ElaraLang/elara/commit/2f7af588312fac37f684ea651605ec383edfc6eb))
* **core:** fix core typechecker not considering aliases for literals ([6b1a59c](https://github.com/ElaraLang/elara/commit/6b1a59ca69c1037e27f5909f931202fc7c5cbc43))
* **core:** nicer pretty output of core ([57844a0](https://github.com/ElaraLang/elara/commit/57844a0cc705e23dabe1f45f90a0b6044ac8eead))
* **core:** unalias both sides when comparing Core types ([171d357](https://github.com/ElaraLang/elara/commit/171d357e7906f78640c57241b145f038bb5a77eb))
* correct information about bool type constructor ([b9ea2ed](https://github.com/ElaraLang/elara/commit/b9ea2ed7da1de90fc5c4a72d1a6ee27f1af1abb8))
* Create stdlib directory if it's missing ([2bcb263](https://github.com/ElaraLang/elara/commit/2bcb263167c13d58220ee79d939015110b8b689b))
* **docs:** Fix readthedocs confgi ([c26df0e](https://github.com/ElaraLang/elara/commit/c26df0ed9f22a00ad59aa0f875233156e10da7a6))
* **examples:** Ditto for another example ([d4f45d7](https://github.com/ElaraLang/elara/commit/d4f45d7b7a113a1d70efb519bcf16eceab4cb6f1))
* **examples:** Fix example using wrong IO sequence operator ([99073aa](https://github.com/ElaraLang/elara/commit/99073aa0dc885c9c9eeb1880aa761faa0abce03c))
* **examples:** json parser type error ([6d89800](https://github.com/ElaraLang/elara/commit/6d89800dab3c31bb46b8bb1dd2de8d794a7b1845))
* **examples:** make source.elr compile ([5bfd77a](https://github.com/ElaraLang/elara/commit/5bfd77a3428c026f8545c0c34f5cf2efe6523d19))
* **examples:** repair `higher-order` and `pattern_matching` ([42823ff](https://github.com/ElaraLang/elara/commit/42823ffb7c328a3e0c2224ff6906b5079bcd5ed3))
* Fix unique implementation having a questionable Eq/Ord Instance ([162734a](https://github.com/ElaraLang/elara/commit/162734a197fb2efa837007ef7fcc70f6c91c2ca7))
* **flake:** :bug: Update flake.lock and flake.nix for dependency resolution (NO MORE DEPENDENCY HELL) ([3762c6d](https://github.com/ElaraLang/elara/commit/3762c6d0e8f830b450699353ce27f9c975b2ff63))
* **flake:** Tidy up nix and fix various dependency bugs ([65bd7d4](https://github.com/ElaraLang/elara/commit/65bd7d4e8c130dd631df5aca4a3c6294855fb20b))
* Improve error message on module not parsing ([2d7c76c](https://github.com/ElaraLang/elara/commit/2d7c76cc0e57eefee17de1e2795d0bcc405143fa))
* Increase thread delay in golden tests ([bae881f](https://github.com/ElaraLang/elara/commit/bae881f42212a1c3b578e41b4973c02354c21226))
* **interpreter:** Allow interpreting thunk functions ([5d23bd9](https://github.com/ElaraLang/elara/commit/5d23bd9f60316ae2b45931df7bb16994f4ddc50f))
* **interpreter:** Fix incorrect evaluation of &gt;&gt;= ([7b032e4](https://github.com/ElaraLang/elara/commit/7b032e45f93552f4d982f6c5b6a8d362f32bdb0c))
* **jvm:** fix missing Elara.String equals and hashCode instances ([dcf1f2b](https://github.com/ElaraLang/elara/commit/dcf1f2bb6d0ae9bee5dff9d08df1e580479480f4))
* **jvm:** fix PrimOps#toString using wrong string type ([93b12b1](https://github.com/ElaraLang/elara/commit/93b12b1e502e1c723fa5a076bcbbe2d004430fd8))
* **jvm:** invalid unit literal code generated ([8023b23](https://github.com/ElaraLang/elara/commit/8023b233ab3e38024d59e1cbe30bb5f5a27dab0f))
* **jvm:** Remove JVM-stdlib unit, fix some primitive functions ([4021f26](https://github.com/ElaraLang/elara/commit/4021f265c0e31a1b49e6bd125dc1021f57f9571a))
* **lexer:** allow underscores in qualified module names ([081b479](https://github.com/ElaraLang/elara/commit/081b479c74b568f60342aaf36242c152406ba9d5))
* **lexer:** Fix slightly incorrect whitespace handling ([7d04ef5](https://github.com/ElaraLang/elara/commit/7d04ef53767fb853d1cc958f1fb5b0b7a8e33dd8))
* **lexer:** Improve lexing of explicit layout ([cabc5ad](https://github.com/ElaraLang/elara/commit/cabc5adca63b2a19f371f49af45cc2c21e1d6482))
* **lexer:** Improve location information of fake lexer tokens ([7ad7db2](https://github.com/ElaraLang/elara/commit/7ad7db2fa437c64f92ea8d76deb4652deeed176c))
* **lexer:** include the closing quote in string literal regions ([e9b3aa6](https://github.com/ElaraLang/elara/commit/e9b3aa6926271cfb39cd112401ce9d03990912ad))
* **lexer:** Invalid octal prefix ([3327287](https://github.com/ElaraLang/elara/commit/3327287b715255cb4b9a96d78a4a81ada0f372d9))
* **lexer:** Make lexer much more robust and flexible about the indentation levels it accepts ([ac594d3](https://github.com/ElaraLang/elara/commit/ac594d3557ccede823221de511ba80b2372913b7))
* **logging:** :bug: Fix call stacks in logging ([d3e4620](https://github.com/ElaraLang/elara/commit/d3e4620b9bfc069972393c8a31e3b773002b7d04))
* **logging:** Fix `traceFn` callstack ([727e174](https://github.com/ElaraLang/elara/commit/727e174b6702c71fab0dfff1e008b150f3d0bb54))
* **logging:** Fix callstack logging ([d4d2532](https://github.com/ElaraLang/elara/commit/d4d25329132bc63dcd88eb7961bc4a07b30a762f))
* **logging:** Fix logging code ([2c6677c](https://github.com/ElaraLang/elara/commit/2c6677c157bed8912964da2086f4a03c4ed47b1b))
* **main:** Fix file locked error when dumping certain information ([bd87a13](https://github.com/ElaraLang/elara/commit/bd87a132b083b23cca49066b8b57314dc91d279e))
* **main:** Fix mainFile being undefined in Main ([04e166f](https://github.com/ElaraLang/elara/commit/04e166f60032b066b3dc9fb2537b8732aa00e137))
* make getInputFiles actually work lol ([4c08eb2](https://github.com/ElaraLang/elara/commit/4c08eb290b46803b8c4b949df0b64aa973f8c181))
* Make region construction more robust and safer in case arguments are passed in the wrong order ([59254ab](https://github.com/ElaraLang/elara/commit/59254abe6ded6b46af4601e3952b17fedc892143))
* **nix:** correct output selection for static zlib/bzip2/xz/zstd, scope elfutils to x86_64 ([375fdef](https://github.com/ElaraLang/elara/commit/375fdef59813f902135f8a73275ee1bf7cf9fd76))
* **nix:** disable checkPhase, add elfutils+compression libs for elara-static ([8abe628](https://github.com/ElaraLang/elara/commit/8abe628ee44119137bd86ba391cbd47f8b44cd43))
* **nix:** disable tests for elara-static, avoids libdw static-link chain ([3ca8d51](https://github.com/ElaraLang/elara/commit/3ca8d516f5eb537e35758a5a3939c2430c017f0f))
* **nix:** drop lifted-async 0.11.0 pin, conflicts with hedgehog-1.5's &lt;0.11 bound ([1edee01](https://github.com/ElaraLang/elara/commit/1edee0114eb8022b2f3f43d21f15ac8132396f42))
* **nix:** drop stale hedgehog 1.7 pin from managed lower overrides ([f259891](https://github.com/ElaraLang/elara/commit/f25989149be40f57c11769bd0bc63782889582e3))
* **nix:** explicit -l flags for elfutils' static transitive deps ([ae2dc2b](https://github.com/ElaraLang/elara/commit/ae2dc2bc8b55e60ff2ed94d901b4bac0cc09b712))
* **nix:** fix bizarre nix flake check failing ([0b6e160](https://github.com/ElaraLang/elara/commit/0b6e160dff88afaa8ebc52c5e375310596f07bac))
* **nix:** Fix nix flake failing on aarch64-darwin ([63c3b0a](https://github.com/ElaraLang/elara/commit/63c3b0af4aa7db1a08a09bb803fc37ffb61350f5))
* **nix:** pass absolute .a paths to linker, avoid -l/-L ordering issue ([8f07f77](https://github.com/ElaraLang/elara/commit/8f07f779e0bc46ec998d646c67d3c4377bfcec4a))
* **nix:** pin managed latest/lower compiler to ghc912 ([ab19502](https://github.com/ElaraLang/elara/commit/ab19502ae263ee86911417f6349498c8a515752f))
* **nix:** Remove compat checks to prevent hix trying to build with old GHCs ([7e2afe7](https://github.com/ElaraLang/elara/commit/7e2afe7c4aa50adc720a532f1661b17524c5587e))
* **nix:** static linking failing ([d1a536f](https://github.com/ElaraLang/elara/commit/d1a536f1bf16b7c6580c22921cf4fd0ffe96397f))
* **nix:** strip GHC out of the elara release binary's closure ([a6c8f47](https://github.com/ElaraLang/elara/commit/a6c8f47b992f8f42d1d7663556e16abbeb31d2fd))
* **nix:** supply static glibc/gmp/libffi/ncurses/numactl for elara-static ([c10c629](https://github.com/ElaraLang/elara/commit/c10c629ac4279ea50b207c1f88b8047466158a9f))
* **nix:** Try fix ci ([0953b70](https://github.com/ElaraLang/elara/commit/0953b70c4983f8c9335da20b630d563712e8f78e))
* **parser:** :bug: Fix Nested Constructor Patterns not being correctly parsed ([bfae8ac](https://github.com/ElaraLang/elara/commit/bfae8acea7d3225329b40f1e588361d2f01a1451))
* **parser:** :bug: Fix operators as variables (eg `(+)`) not being correctly parsed ([55de02d](https://github.com/ElaraLang/elara/commit/55de02dcaeb34707588f2824b12a1f25bc6e382c))
* **parser:** :bug: Fix parser incorrectly handling some block inputs ([fcf89e7](https://github.com/ElaraLang/elara/commit/fcf89e730fef162751034ec3647334a58c9d2bb2))
* **parser:** :bug: Fix type declaration parsing wrt indents ([53f148b](https://github.com/ElaraLang/elara/commit/53f148beae28c2ef2465cc2fdd080206f556b2d9))
* **parser:** Allow comments at start of module ([5a1f9f4](https://github.com/ElaraLang/elara/commit/5a1f9f4c71f791e28189eb637d86ca2ab52f4a7a))
* **parser:** do not allow statements in lists ([9d69e54](https://github.com/ElaraLang/elara/commit/9d69e54dc80dc746306e5876267bdcd70f7dd1c0))
* **parser:** Fix matches with explicit braces not being parsed correctly ([8f89a97](https://github.com/ElaraLang/elara/commit/8f89a97388d764c6092d93d341273b3f9b93e053))
* **parser:** Fix parse errors having incorrect location information ([5b814b9](https://github.com/ElaraLang/elara/commit/5b814b97774c37142db4089862c3ebc10e2c9030))
* **parser:** Fix parser alternative orders ([1951046](https://github.com/ElaraLang/elara/commit/195104600aee123588f6718405bed9fe9a10b565))
* **parser:** Fix parser crashing on incomplete expressions ([502bbe6](https://github.com/ElaraLang/elara/commit/502bbe677ce6cda97456eacd8201171853145332))
* **parser:** Fix slightly inaccurate locations of let declarations ([158e5ec](https://github.com/ElaraLang/elara/commit/158e5eca2fac8b061b4a9778f0c7fc6fd8922488))
* **pretty:** more consistent parenthesis in pretty output across stages ([cc6fe77](https://github.com/ElaraLang/elara/commit/cc6fe772723d02f35d963cc446d7e27cd86afe64))
* **prim:** add missing primitive type `Bool` to primitiveTypes ([dd369a3](https://github.com/ElaraLang/elara/commit/dd369a35f30a07ef4f54f5f080a460d7177d7091))
* **prim:** add primitive kind for List ([3773ad0](https://github.com/ElaraLang/elara/commit/3773ad0ff3bad9e0506a1cee98d27b3e4916de89))
* **query:** Fix incorrect query type ([1c0a5c8](https://github.com/ElaraLang/elara/commit/1c0a5c8da7c8b70d49230c428d18e81f6806cbae))
* remove broken import ([7dfd182](https://github.com/ElaraLang/elara/commit/7dfd182a03b38f5aa6124397c6044debf308d178))
* **rename:** allow implicit type variables in tuple signatures ([6425e4f](https://github.com/ElaraLang/elara/commit/6425e4fe846b0b5ba7d3952bb3b9eed8cda679ea))
* **rename:** Fix renaming of recursive lets in a block ([264db37](https://github.com/ElaraLang/elara/commit/264db37d935fef117d5183b28280b48613631faa))
* **renamer:** Don't remove `EAnn` nodes, so that annotations get properly type checked ([d37a25d](https://github.com/ElaraLang/elara/commit/d37a25d897eb0e8778cfb125bee727ece7a41b63))
* **rename:** report type names used as constructors consistently ([8b5fb80](https://github.com/ElaraLang/elara/commit/8b5fb808126d8f32cab6035b89f52e7f22bb0ba6))
* **renamer:** Now qualifies type names ([0c25cad](https://github.com/ElaraLang/elara/commit/0c25cade010b873a4a3fead0cc3df7dad5b64f3e))
* **rock:** improve cycle detection and memoisation ([9ebd2a8](https://github.com/ElaraLang/elara/commit/9ebd2a8d4f88d26ac5118d3bc12a32162924007c))
* **rock:** Improve stack traces from queries ([3e6a1fa](https://github.com/ElaraLang/elara/commit/3e6a1fa18aae30c2c1d08090d1b87c37f809a294))
* safer infix names ([4e61dee](https://github.com/ElaraLang/elara/commit/4e61dee4944f28eda867f62eb52723e4110f7e15))
* separate constructor names into their own namespace ([c240f24](https://github.com/ElaraLang/elara/commit/c240f241a5df65250e2322d90c04815870fb7a37))
* **shunter:** :technologist: Re-add and modernise shunt warnings ([c0ec69e](https://github.com/ElaraLang/elara/commit/c0ec69e90d97c2c32d201a3b701a3d95632f2de9))
* **shunter:** Fix shunter query not being wired properly ([f0ba43a](https://github.com/ElaraLang/elara/commit/f0ba43a7dc78d71fbe2b5dab40930aa446d70fdb))
* **stdlib:** :pencil2: Fix a "typo" in source.elr (so that it works) ([9e1f1fd](https://github.com/ElaraLang/elara/commit/9e1f1fd78c435d78117de605a05f3442c654b823))
* **stdlib:** Fix 'Tuple2' definition in stdlib ([43908bf](https://github.com/ElaraLang/elara/commit/43908bf4b755ce13c835670c08f59d72b80cc57f))
* **tests:** :bug: Fix tests failing due to logging not working in parallel ([33032d6](https://github.com/ElaraLang/elara/commit/33032d67c6c1364b717a8717d8716fc4952f922c))
* **tests:** :test_tube: Fix the unit tests not compiling / succeeding ([730e828](https://github.com/ElaraLang/elara/commit/730e828cd6bfd09e3d05cc5361b0030a55a7b364))
* **tests:** Comments being treated as operators ([ed24e41](https://github.com/ElaraLang/elara/commit/ed24e415474a9d1446147f16a6951c9b35b389e9))
* **tests:** Fix compile issues and adjust golden timeout ([58b25af](https://github.com/ElaraLang/elara/commit/58b25af65fc50615d2eca50f8f70915c3ab2e22e))
* **tests:** Fix round trip test ([83e888a](https://github.com/ElaraLang/elara/commit/83e888a70152435066eee93ddd504fba6497e004))
* **to-core:** :bug: Fix ANF conversion in core not correctly handling match expressions ([6cc25cd](https://github.com/ElaraLang/elara/commit/6cc25cdafde330f383ecbdbcc9b0e639ba3fcc28))
* **to-core:** :bug: Fix global recursive bindings not being created as recursive ([ad3216f](https://github.com/ElaraLang/elara/commit/ad3216f2b2a9f6dd1dd44967d44c34ecb635d1bb))
* **to-core:** :bug: Fix order of type variables/foralls when converting data constructors to core ([c9982f0](https://github.com/ElaraLang/elara/commit/c9982f06007679620dd3a70b359c8346858d5d01))
* **to-core:** :bug: Fix recursive lets not being converted to ANF properly ([3ffd19b](https://github.com/ElaraLang/elara/commit/3ffd19b13719acff03d505d907d38bb3d49dd431))
* **to-core:** :label: Fix ANF Core type mismatch errors ([7e39c4e](https://github.com/ElaraLang/elara/commit/7e39c4e44b57d58e63876070411bd211915a8746))
* **to-core:** Fix core match desugaring not correctly typing patterns ([f5726c2](https://github.com/ElaraLang/elara/commit/f5726c2f0be59a241d345151b63e0bfdc3d4a3b4))
* **to-core:** re-enable `UnsolvedTypeSnuckIn` check ([ef62b8f](https://github.com/ElaraLang/elara/commit/ef62b8f6b0c8634ccdbea5267026406659370920))
* **type-infer:** :bug: Ensure that _every_ type in the AST has the substitution applied ([48acad9](https://github.com/ElaraLang/elara/commit/48acad921cc524e5d3423de868e3def6517b4ae1))
* **type-infer:** :bug: Fix `ftv` implementation for Polytypes not working correctly ([4828e97](https://github.com/ElaraLang/elara/commit/4828e97c421e8a37854ce9204a482e5c82fbe84c))
* **type-infer:** :bug: Fix constraint generation for constructor patterns ([35420e9](https://github.com/ElaraLang/elara/commit/35420e92c124eae0fbf4eb34b03f332e70ca8ac3))
* **type-infer:** :bug: Fix constraint generation for constructor patterns sometimes leaving things unsolved ([39b6c47](https://github.com/ElaraLang/elara/commit/39b6c47bebb2139a7580a5d5c6567101a3c8d8e7))
* **type-infer:** :bug: Fix substitutions not being properly propagated ([9aa552f](https://github.com/ElaraLang/elara/commit/9aa552f8e5653a88fbb6f8beac2400007f9278b5))
* **type-infer:** :bug: Fix type applications not being added in places they should ([2c50294](https://github.com/ElaraLang/elara/commit/2c502945c3e28bc337252b99594f2946bcee9bd4))
* **type-infer:** :bug: Improve handling of skolems wrt generalisation ([db45ce3](https://github.com/ElaraLang/elara/commit/db45ce3b06a2106f9e870c34817986c6222187e0))
* **type-infer:** :label: Fix type errors / missing Pretty instances ([9350f9e](https://github.com/ElaraLang/elara/commit/9350f9edb1b4a496f8a26bd2d7ac15e890ec8ad4))
* **type-infer:** Fix `runReachableSubgraphQuery` not handling mutually recursive dependencies properly ([e2f7b6b](https://github.com/ElaraLang/elara/commit/e2f7b6b717b9026e574ba455035c2b6d539418c2))
* **type-infer:** fix local let bindings being slightly incorrectly generalised ([14a76bf](https://github.com/ElaraLang/elara/commit/14a76bf08fef740a14b732d687994122d80724bf))
* **type-infer:** fix some bugs in type inference ([b48a14f](https://github.com/ElaraLang/elara/commit/b48a14f13ac68a180d15c19f820ff47254a1b4fe))
* **type-infer:** Fix type aliases with type variables ([a005d7e](https://github.com/ElaraLang/elara/commit/a005d7e39eb7bd1aad8e7533b4e7c208e0a606b1))
* **type-infer:** generalise recursive local lets for consistency ([4fa0367](https://github.com/ElaraLang/elara/commit/4fa03672ab7e215499975ca95336392a7f332e85))
* **type-infer:** register constructor schemes once and validate schemes at construction ([61d7497](https://github.com/ElaraLang/elara/commit/61d749753a9db4ffed3bba2ba8e1c78194e040ff))
* **type-infer:** report the right argument position and function type in type mismatches ([ef659c9](https://github.com/ElaraLang/elara/commit/ef659c92cff777bb395b50503c313da6dd13879c))
* **type-infer:** stop local lets over-generalising over variables ([5b21fb2](https://github.com/ElaraLang/elara/commit/5b21fb200ec395a12757e3d20a09bd7f90cf0e87))


### Performance Improvements

* **type-infer:** :zap: Significantly improve type inference performance (&gt; 300% speedup) ([d339766](https://github.com/ElaraLang/elara/commit/d33976681dc1e1ff32560a23353238aa1e16bd85))


### Reverts

* **prim:** Revert those prim changes which were definitely not correct ([946fa0b](https://github.com/ElaraLang/elara/commit/946fa0bd3041e1bccaac3aef10a82e98d97d864c))
* Revert 0185442da's changes to Unique ([40edc03](https://github.com/ElaraLang/elara/commit/40edc0395ab06f931038735780ab043fba389f71))
* **stdlib:** Re-add removed stdlib functions ([cc1ad36](https://github.com/ElaraLang/elara/commit/cc1ad36e7d22cbc10823fde14ee9517b04f6ec6b))

## [0.1.0](https://github.com/ElaraLang/elara/compare/v0.0.2..v0.1.0) - 2024-06-01

### 🚀 Features

- *(renamer)* :bug: Fix #14 and significantly improve error message quality for unknown names - ([d22a9b5](https://github.com/ElaraLang/elara/commit/d22a9b59bdc87a5bbb11a350b95d275d5eae6ab2)) 
- *(renamer)* :lipstick: Use code E0001 for unknown name again - ([8e4d3c0](https://github.com/ElaraLang/elara/commit/8e4d3c07679613ef388837ab2b20db781f7d623a)) 

### 🐛 Bug Fixes

- *(renamer)* :rotating_light: Fix invalid import - ([9162419](https://github.com/ElaraLang/elara/commit/916241968cff7a92feea3441a56161212d308f9e)) 

### 🚜 Refactor

- *(renamer)* :recycle: Change renamer to have the current module be _optional_ - ([515f619](https://github.com/ElaraLang/elara/commit/515f6197597b15760811171b8cbb4f92f607fd07)) 

### 📚 Documentation

- *(changelog)* Update CHANGELOG.md - ([31c62a7](https://github.com/ElaraLang/elara/commit/31c62a74c4273f360f1b8cbb88a57c166ae942c9)) 
- *(changelog)* Use the git-cliff format for current changelog - ([f52b80b](https://github.com/ElaraLang/elara/commit/f52b80b26ba811767b4c0e4cc7059b8c24df8601)) 
- *(changelog)* Use the git-cliff format for current changelog - ([9356157](https://github.com/ElaraLang/elara/commit/9356157d672d7c5f2e402e835a0947e25cf32d03)) 

### 🎨 Styling

- *(renamer)* :rotating_light: Remove unused variable binding - ([bbd9441](https://github.com/ElaraLang/elara/commit/bbd9441fda5ca16c4e49e73f6fe10eb1e838f688)) 
- *(renamer)* :lipstick: Slightly reword unknown name error message - ([8936a7c](https://github.com/ElaraLang/elara/commit/8936a7c61bf3c4039f63bbd62295716621447c9d)) 

### 🧪 Testing

- *(shunter)* Fix shunting tests no longer compiling - ([4e9d196](https://github.com/ElaraLang/elara/commit/4e9d196c4ab64695f7c0c2440abf5a90ddfa8f8d)) 

### ⚙️ Miscellaneous Tasks

- *(cd)* Add action to generate changelogs whenever you push to main - ([cea8bae](https://github.com/ElaraLang/elara/commit/cea8bae0ec2d7fba47b7831ac720f8cc21fce308)) 
- *(cd)* Add action to generate changelogs whenever you push to main - ([bdbcfb9](https://github.com/ElaraLang/elara/commit/bdbcfb900923116c535d046a99b1d1f6d4323864)) 
- *(changelog)* Add release script - ([8dca1bb](https://github.com/ElaraLang/elara/commit/8dca1bb1d6a90ac20d867fb056d54ac809d0b844)) 

### Build

- *(changelog)* Add cliff.toml - ([682cc9f](https://github.com/ElaraLang/elara/commit/682cc9f771b49de35f2f4d70f4829d2e4bd31523)) 
- *(changelog)* Add cliff.toml - ([b498ae3](https://github.com/ElaraLang/elara/commit/b498ae36aaad575f2f375596fc67f8b6b4cfe713)) 
- *(changelog)* Add a safety check to the release script and allow aborting it - ([c1ec919](https://github.com/ElaraLang/elara/commit/c1ec91978c06e527ea1a665f490c24e3380a2f1f)) 
- *(changelog)* :bug: Add more safety checking to release.sh and fix weird sed behaviour - ([1d01db1](https://github.com/ElaraLang/elara/commit/1d01db166fb361126fe4e0cf087342d39a5bdd5d)) 
- *(changelog)* :art: Change changelog generation for tags - ([536e580](https://github.com/ElaraLang/elara/commit/536e5809c4111fa3a1c72b8bf5ee386f5f949f5d)) 
- *(changelog)* :safety_vest: Ask if we're ok before making git tags - ([3e3e457](https://github.com/ElaraLang/elara/commit/3e3e457b238d94b61387187bbe7ddf2eb1e27f58)) 
- *(nix)* Add `git-cliff` to devshell - ([8a6187e](https://github.com/ElaraLang/elara/commit/8a6187e4038f9dc73e756983c6abd9aaec4eb4d9)) 
- *(nix)* Add `git-cliff` to devshell - ([7b5a372](https://github.com/ElaraLang/elara/commit/7b5a372ad3cfccfdbf9c781422926c6f8de4df22)) 

## [0.0.2](https://github.com/ElaraLang/elara/compare/v0.0.1..v0.0.2) - 2024-06-01

### 🚀 Features

- *(renamer)* Add a nice pretty error report for when the renamer catches ambiguous names - ([f31a6cd](https://github.com/ElaraLang/elara/commit/f31a6cd94be1e86fcd419fcc2d0a47b79e08e086)) 

### 🐛 Bug Fixes

- *(renamer)* Fix heavy-handed ambiguous name checking reporting ambiguity when there actually isn't any! Fixes variable shadowing - ([ecb3481](https://github.com/ElaraLang/elara/commit/ecb3481cd8580e8b1ac9cfca42413f0996e5ad81)) 

### 🚜 Refactor

- *(renamer)* Change renaming backend to allow multiple names with the same unqualified name - ([f61f155](https://github.com/ElaraLang/elara/commit/f61f155c4f2c57e069ff82fa1cf7149d69d0dbdf)) 

### 📚 Documentation

- *(changelog)* Update CHANGELOG.md - ([0882b33](https://github.com/ElaraLang/elara/commit/0882b339938554cd083a197b1a4b7092f23b905c)) 

## [0.0.1](https://github.com/ElaraLang/elara/compare/v0.0.0..v0.0.1) - 2024-06-01

### 🚀 Features

- *(stdlib)* Load all the stdlib files dynamically based on what's in the new stdlib folder - ([47e0e90](https://github.com/ElaraLang/elara/commit/47e0e90b71f41d830fe269f7cb99224ef7c0b1b9)) 
- *(stdlib)* Add Option module to stdlib - ([646f1ae](https://github.com/ElaraLang/elara/commit/646f1aefa5b2e6d9ef88c4401acfac24b91369e7)) 
- *(tocore)* Improve reporting of `UnknownConstructor` error in ToCore - ([8fda8b3](https://github.com/ElaraLang/elara/commit/8fda8b31a101f0e70c70e5cdd21ae9967f475a66)) 

### 🐛 Bug Fixes

- *(tocore)* Fix ToCore not being invoked in topological order, causing unknown name errors - ([8737b28](https://github.com/ElaraLang/elara/commit/8737b281c63b8b59055d0c3d1d319f8c31a41119)) 

### 🚜 Refactor

- *(stdlib)* Move all stdlib files into new folder - ([e7cd134](https://github.com/ElaraLang/elara/commit/e7cd1344aa8c04dafc79c2ff8f537985cc62708c)) 

### 🎨 Styling

- *(actions)* Remove blank line - ([20b7d8a](https://github.com/ElaraLang/elara/commit/20b7d8a958a29db2a324fc8987980873f8270807)) 
- *(stdlib)* Make main file a bit more fully-fledged - ([32b919c](https://github.com/ElaraLang/elara/commit/32b919c8358bb844b74228c2148dac3cd53a94d0)) 

### ⚙️ Miscellaneous Tasks

- *(actions)* Try deleting this folder - ([c35171c](https://github.com/ElaraLang/elara/commit/c35171c71d049f4b468ceedea39f97c8407cbcaf)) 
- *(actions)* Change the script...? - ([4ab2c8f](https://github.com/ElaraLang/elara/commit/4ab2c8fa44b3aa0f910bced1b8e663c853594d99)) 
- *(actions)* Run linux builds on self-hosted runner - ([9f8f291](https://github.com/ElaraLang/elara/commit/9f8f291e6e3dab4d50b3682a02e9b7a0c2c6fb42)) 
- *(actions)* Nevermind let's not do that - ([a30d954](https://github.com/ElaraLang/elara/commit/a30d954a686e116764c127e77b0b9d228af40a3c)) 
- *(actions)* Log big files - ([282fb34](https://github.com/ElaraLang/elara/commit/282fb34aec3685f45f1a086d3a4fc418a1412624)) 
- *(actions)* That seemed to work - now remove the logging - ([31478e6](https://github.com/ElaraLang/elara/commit/31478e679894b86feb899a8fa50e3b18babde244)) 

## [0.0.0] - 2024-06-01

### 🚀 Features

- *(logging)* Determine the log level based on elaraDebug variable - ([93f8f8a](https://github.com/ElaraLang/elara/commit/93f8f8aefbe115ccd7bedaac3a404d15e3ececce)) 
- *(pretty-printing)* Improve colourisation of pretty-printer output - ([28492c5](https://github.com/ElaraLang/elara/commit/28492c57370c98ea8142574261dc36d1b80185b9)) 
- *(pretty-printing)* Remove the domain when printing foralls (as it will only ever be type) - ([2b5158e](https://github.com/ElaraLang/elara/commit/2b5158e3eb9459fb67079669025794a7fa81910a)) 
- *(stdlib)* Restore the stdlib to its former glo - ([0fc83e9](https://github.com/ElaraLang/elara/commit/0fc83e918b2ecf1422cf08c226d7f49442f175b7)) 
- *(stdlib)* Add primitive functions for working with strings - ([a582f06](https://github.com/ElaraLang/elara/commit/a582f0619b44bd20fc8fbbcfef4c744eb06a58fb)) 
- *(type-infer)* Add a new error message in the case of multiple tyapps being detected (which shouldn't happen?) - ([7486ea1](https://github.com/ElaraLang/elara/commit/7486ea12c758a85334ff48556be6365bc63302fa)) 

### 🐛 Bug Fixes

- *(codegen)* Fix stringLength primitive not boxing integers - ([85fcf5a](https://github.com/ElaraLang/elara/commit/85fcf5a6e72d2cd27f68c0854de3bf54e7b54b80)) 
- *(logging)* Remove old debugPretty calls - ([64edc03](https://github.com/ElaraLang/elara/commit/64edc0310f539740bc81138b6b042b9333501617)) 
- *(tests)* Fix unit tests not compiling for various reasons - ([e0a2955](https://github.com/ElaraLang/elara/commit/e0a2955d618e7a6ea1d244d2cf4672fb476c51ed)) 
- *(type-infer)* Fix constructor pattern arguments being reversed in type inference - ([321fdd6](https://github.com/ElaraLang/elara/commit/321fdd6fbe6aaad25a547006d753a97f616e18d9)) 
- *(type-infer)* Fix conversion between types when explicitly applying type constructors (eg `def x : Option Int`) - ([940e960](https://github.com/ElaraLang/elara/commit/940e9608a699d06b9324f169cc1367afc43907d9)) 
- *(type-infer)* Fix constructor patterns not being completely solved - ([1dc7624](https://github.com/ElaraLang/elara/commit/1dc7624f1dbaeab084a4fb7e3ae23170eb92337a)) 
- *(type-infer)* Fix type inference logging _always_ being on debug - ([3b34bb1](https://github.com/ElaraLang/elara/commit/3b34bb1e216fafad98cf08c1d0dec4f242b61587)) 
- *(type-infer)* Fix if/else type inference not always unifying correctly and throwing errors - ([33a72c2](https://github.com/ElaraLang/elara/commit/33a72c2103a1657dc9626176c2eb683513e9d4bf)) 
- *(type-infer)* Improve algorithm for detecting tyapps, fixing some edge cases - ([8503c23](https://github.com/ElaraLang/elara/commit/8503c23109a8f79180a70b77393040141d6527df)) 
- Fix the tests - ([1273624](https://github.com/ElaraLang/elara/commit/1273624f5efd8a4dc9a52df073e199c03a180874)) 
- Fix name shadowing in inspection - ([56dc353](https://github.com/ElaraLang/elara/commit/56dc3534dfa22b5aee0582788784570c7560486e)) 
- Fix haddock comment - ([945cd39](https://github.com/ElaraLang/elara/commit/945cd398eaccb880d36017ba8f06279ba93880ae)) 
- Fix latex - ([57cb4ac](https://github.com/ElaraLang/elara/commit/57cb4ac62336eea9cddb65e24c730b70d3533801)) 
- Fix a bunch of warnings :D - ([bef63d7](https://github.com/ElaraLang/elara/commit/bef63d70b55ed5e988bd822513df2ed95c44bdde)) 
- Fix some more warnings - ([ea6b295](https://github.com/ElaraLang/elara/commit/ea6b295a211c57609665f2c23833578738d485a2)) 
- Fix more warnings - ([877fa2d](https://github.com/ElaraLang/elara/commit/877fa2df71692775c9cba46f92c361fae38b747b)) 
- Fix a naughty parser edge case, but now indentation is broken - ([fb64659](https://github.com/ElaraLang/elara/commit/fb646599f65db122aa30e5cea8a250e055de5429)) 
- Fix local let bindings not being annotated properly - ([5437b1b](https://github.com/ElaraLang/elara/commit/5437b1bc0f789b89090689919a0cda3e3f873684)) 
- Fix parsing tests, make let-binding names unqualified - ([16221a2](https://github.com/ElaraLang/elara/commit/16221a2b96fd9ddf7dc6e80b1523c8ae08376253)) 
- Fix funny quickcheck edge cases - ([c231e2a](https://github.com/ElaraLang/elara/commit/c231e2ac6872efe1d4aac5590087f6f01c0ea446)) 
- Fix some haddock typos - ([543a982](https://github.com/ElaraLang/elara/commit/543a982fb6c6c2bb9e288465ace248b64eb73ba0)) 
- Fix let-in error - ([9b60ec8](https://github.com/ElaraLang/elara/commit/9b60ec83ea45e08cfd022832c64c890a0f748a88)) 
- Fix prettyprint infinite loop lol - ([ace5c19](https://github.com/ElaraLang/elara/commit/ace5c19e65adf51e119efa3af67a99eaa8addc66)) 
- Fix unification with type declarations - ([24e2278](https://github.com/ElaraLang/elara/commit/24e2278773432462e072d1e412e530ac30d52026)) 
- Fix da nix - ([7ed19ef](https://github.com/ElaraLang/elara/commit/7ed19ef155b2f56e03544e06de7bdef3ac6aeee4)) 
- Fix da stack (doesnt rhyme sorry) - ([79018aa](https://github.com/ElaraLang/elara/commit/79018aabb9594ee3aef344f8b92c03fbba2b1583)) 
- Fix type inference? - ([b05c98a](https://github.com/ElaraLang/elara/commit/b05c98a9ff0afeabb47155c88ab6c1643253c3fd)) 
- Fix hie - ([2b53f88](https://github.com/ElaraLang/elara/commit/2b53f88ee07827d67cf0c7ccce5520ffeb38b7bc)) 
- Fix unit tests - ([2ef17dd](https://github.com/ElaraLang/elara/commit/2ef17dd60ebfabbec9f05a7b67fcfb2528e02db2)) 
- Fix doctests - ([f2543c7](https://github.com/ElaraLang/elara/commit/f2543c7bd40427ad91488df1dc959d6df58c8774)) 
- Fix the pattern parser & add a lot of tests - ([94d1669](https://github.com/ElaraLang/elara/commit/94d1669fa7c151d4d36964fa3a05ca185173cb1b)) 
- Fix lots of bugs! - ([438e69f](https://github.com/ElaraLang/elara/commit/438e69f744c68b730aa625e891e593d57a5aaff7)) 
- Fix subtyping on custom types - ([c790d2f](https://github.com/ElaraLang/elara/commit/c790d2f756aef3386a5f54ff8fd32898f11dbd27)) 
- Fix stupid ugly CI (maybe) - ([ad7a872](https://github.com/ElaraLang/elara/commit/ad7a87227ce7a506a5903c228ea390f17fb517e7)) 
- Fix some warnings and refactor even more - ([1d96b4d](https://github.com/ElaraLang/elara/commit/1d96b4d7d96379084a914f3d8090bf4de9078be1)) 
- Fix a morbillion more warnings - ([be1c891](https://github.com/ElaraLang/elara/commit/be1c891aadf9850bb817aa0aaca5216b1ba6568b)) 
- Fix almost all the warnings - ([351f7fb](https://github.com/ElaraLang/elara/commit/351f7fb55ed24254401eb88894cc790719a3069d)) 
- Fix a very rare lexer edge case - ([b0369fc](https://github.com/ElaraLang/elara/commit/b0369fcc435934d20876ae0dd08e0c165acc8e11)) 
- Fix build error - ([c154b25](https://github.com/ElaraLang/elara/commit/c154b25657399e75d675761e97f0baf597714dbb)) 
- Fix the tests not compiling (oops) - ([4a620ee](https://github.com/ElaraLang/elara/commit/4a620ee9f3549ce4592ca06a88cfe8f57b9497a4)) 
- Fix the tests not compiling (oops) - ([4ff8661](https://github.com/ElaraLang/elara/commit/4ff8661e822452390a0ebc402a7055c152a638f8)) 
- Fix let-in constructs being given the wrong type in core - ([e52396e](https://github.com/ElaraLang/elara/commit/e52396e44274be57da41a52fe7189040cbd40a57)) 
- Fix maxLocals for <clinit> - ([1a09f30](https://github.com/ElaraLang/elara/commit/1a09f30c220e563ca60d2d610e7b7ab65838a580)) 
- Fix bug in renaming let statements - ([4825d10](https://github.com/ElaraLang/elara/commit/4825d102860a0a61c8dae696875b42cff7eb6c44)) 
- Fix the cons type - ([8813151](https://github.com/ElaraLang/elara/commit/8813151a17505b3224514a429c93df1220e03302)) 
- Fix parse error with higher order functions - ([4452451](https://github.com/ElaraLang/elara/commit/44524515c89c7a84dd3578228fee0c609a539b04)) 
- Fix unnecessary type applications being added - ([09dc4ba](https://github.com/ElaraLang/elara/commit/09dc4ba5e96d93dc09cebe79a170815b0c479d4a)) 
- Fix variables in ToCore using the wrong types - ([d3da4bb](https://github.com/ElaraLang/elara/commit/d3da4bb60b3ee3e376b19939fa067a85819aae95)) 
- Fix (?) type inference for list literals - ([8a20d85](https://github.com/ElaraLang/elara/commit/8a20d856748c3472b488fa719b3c117074a5b07f)) 
- Fix CI - ([34bbcb0](https://github.com/ElaraLang/elara/commit/34bbcb0fe09c74121a723c2da76c6aff86e3887c)) 
- Fix undefined handling - ([85a0df4](https://github.com/ElaraLang/elara/commit/85a0df48b54f9cb6e76ff487150f840d0a4d1cdc)) 
- Fix |> and emitting higher order functions - ([69b3236](https://github.com/ElaraLang/elara/commit/69b3236708023b15ea9aed0b011d324bf7990ae5)) 
- Fix more tyapps - ([70aae06](https://github.com/ElaraLang/elara/commit/70aae06edb2a4ea2ebdcc31707532b1a68624ff3)) 
- Fix redundant pattern match warning with Local' & Global' - ([cd0ca0c](https://github.com/ElaraLang/elara/commit/cd0ca0c8b7982a9083c20ea2adfbfed25ad1a331)) 
- Fix core type instantiation being incorrect - ([97427ab](https://github.com/ElaraLang/elara/commit/97427ab1a7731e19bb4ccec1170c5f4350158e0a)) 
- Fix match expressions inferring to the wrong type - ([ad97cef](https://github.com/ElaraLang/elara/commit/ad97cefc9f91e5385977692e78b78b83974825d1)) 
- Fix ci running - ([a858457](https://github.com/ElaraLang/elara/commit/a8584571399ee3ff27f7fcae80546b012a5945eb)) 
- Fix shunt tests - ([d017534](https://github.com/ElaraLang/elara/commit/d017534f7c17767811bd2663d4167d2b8a30b782)) 
- Fix a bunch of warnings - ([aa811c7](https://github.com/ElaraLang/elara/commit/aa811c7ccc41b085aa58a78cdeb59bfbf57762fe)) 
- Fix the unit tests compiling - ([b2e838d](https://github.com/ElaraLang/elara/commit/b2e838dc9ee35e6a9f8abb7a9a01064904d1c682)) 
- Fix all tests - ([216af73](https://github.com/ElaraLang/elara/commit/216af73edfeb5da214999f961bcbc52bdc73591b)) 
- Fix gh workflow - ([143afe5](https://github.com/ElaraLang/elara/commit/143afe5adb1f55a401bcdd4cda9a545d12e5828f)) 
- Fix order of lambda params - ([34b992c](https://github.com/ElaraLang/elara/commit/34b992c8b58d478dbacf68e54398ecbaa7d384eb)) 
- Fix weird deveshell bug - ([018ad04](https://github.com/ElaraLang/elara/commit/018ad047f2573e477a51b63b0058a554ef5fcc7a)) 
- Fix Show instance for UniqueID - ([69abce6](https://github.com/ElaraLang/elara/commit/69abce637f21705340360d45bb5b247826c50aa9)) 
- Fix a bunch of warnings - ([ca5bada](https://github.com/ElaraLang/elara/commit/ca5badadb5429e8eea76dee44db34eb2aa4bbef0)) 
- Fix tests too - ([8ac8089](https://github.com/ElaraLang/elara/commit/8ac8089176bc12bea0878ab39e202a6a2252c289)) 
- Fix unix build - ([02d1936](https://github.com/ElaraLang/elara/commit/02d1936da432f7fe6c75bfe28c9898fab7e25509)) 
- Fix crlf endings breaking lexer - ([5c23b0c](https://github.com/ElaraLang/elara/commit/5c23b0cc250289fcd99b224df6f54fd34fd559a1)) 
- Fix unit tests - ([164dc28](https://github.com/ElaraLang/elara/commit/164dc284d4d83ecb063bd8208f036811f3f5fed9)) 
- Fix jvm separator on windows - ([59674d7](https://github.com/ElaraLang/elara/commit/59674d7c3bf625dc84c8176d43aa0034b198cbb7)) 
- Fix parsing of constructor patterns with args without parens - ([aadac49](https://github.com/ElaraLang/elara/commit/aadac49e00acf5d3e60b13bef214be081f38b919)) 
- Fix graph topology due from constructor patterns - ([5184f39](https://github.com/ElaraLang/elara/commit/5184f393679f5b66a4f3ac5357a5439382f3cfe8)) 
- Fix constructors with multiple fields being invalidly generated - ([6fd72ae](https://github.com/ElaraLang/elara/commit/6fd72ae0a78a4aabf87112f7e81741669f7b6a05)) 
- Fix wrong toString append being used - ([a668e0a](https://github.com/ElaraLang/elara/commit/a668e0a3530bc5a264e16a15a42ee58e6dabb4f0)) 
- Fix adt match calling in the wrong order - ([a396b22](https://github.com/ElaraLang/elara/commit/a396b224f317bd16b17ce88e849f5c1a4a2ce0ce)) 
- Fix type / kind inference and such - ([49fcb62](https://github.com/ElaraLang/elara/commit/49fcb624a679122d726b5c7b08685b86f6d4a127)) 
- Fix the prettyprinter changes breaking the unit tests - ([207856e](https://github.com/ElaraLang/elara/commit/207856e27346683d85001b2ad8cbb49c66d6b618)) 
- Fix code generation for constructor patterns with multiple arguments breaking - ([6de3e20](https://github.com/ElaraLang/elara/commit/6de3e203a2d6ac90b98e7aea835062189a717621)) 

### 🚜 Refactor

- *(stdlib)* Move ALL mentions of lists to the stdlib - they are no longer a primitive! - ([8e3d367](https://github.com/ElaraLang/elara/commit/8e3d367d94078552ea642851654c7abe7b7ff42e)) 
- *(stdlib)* Refactor Elara Stdlib and add list length function - ([2fa03be](https://github.com/ElaraLang/elara/commit/2fa03be4f9acc294bc2d0a41f5314fb9aceba625)) 
- *(stdlib)* [**breaking**] Change `readFile` to return String rather than EList<String> - ([01f4048](https://github.com/ElaraLang/elara/commit/01f40486c687c47d8f17a7795931d65c4f606e11)) 
- Refactor tests - ([8151cfd](https://github.com/ElaraLang/elara/commit/8151cfde6fec3c8cc106c20ce0ffc7885a507f63)) 
- Refactors - ([718aa8a](https://github.com/ElaraLang/elara/commit/718aa8aa8e3f4a33ede2375f3854c7a33e6948cc)) 
- Refactor HasDependencies to allow multiple keys - ([5d1490e](https://github.com/ElaraLang/elara/commit/5d1490e75e41ad492164850c909a7c96fb2c9619)) 
- Refactor how type constructors are handled in core - ([ba962be](https://github.com/ElaraLang/elara/commit/ba962be52873f8093166170256650c681b48c715)) 
- Slightly tidy up generation of lambdas - ([4654676](https://github.com/ElaraLang/elara/commit/4654676b73c2fa3258d9b3bf044f56e7a2f6e677)) 
- Begin work refactoring lambda generation - keep track of parameter names _eerywhere_ - ([9f8ed70](https://github.com/ElaraLang/elara/commit/9f8ed708d95cab1b5106606d15e96aa9d3aecd91)) 

### 📚 Documentation

- *(stdlib)* Remove mention of EList from readme compiling guide - ([624a156](https://github.com/ElaraLang/elara/commit/624a156569ef71567788a0d380ea13212dd5d9c5)) 
- Document the pipeline a bit - ([efd41ea](https://github.com/ElaraLang/elara/commit/efd41ea37b869d5249de26cf3eee44fb6176915c)) 

### 🎨 Styling

- *(actions)* Remove blank line - ([9b61673](https://github.com/ElaraLang/elara/commit/9b6167309e788bcaa4adc40493db610ef88a70c3)) 
- *(tocore)* Change weird usage of =<< in ToCore - ([936ab2a](https://github.com/ElaraLang/elara/commit/936ab2a3ec0b740fabae2c0954cc29d1f4cb4b24)) 

### 🧪 Testing

- *(type-infer)* Add new tests for type application insertion - ([a341c65](https://github.com/ElaraLang/elara/commit/a341c6597677d6ff814d73cd6896231e7ed3f8b4)) 
- *(type-infer)* Uncomment test for `forall a. a` tyapps - ([e2786a0](https://github.com/ElaraLang/elara/commit/e2786a056b7ab8ba46b96616cc953f6da3e84736)) 
- Test - ([dd1a893](https://github.com/ElaraLang/elara/commit/dd1a8930c50658d46009a6690db05244acd81532)) 

### ⚙️ Miscellaneous Tasks

- *(actions)* Try deleting this folder - ([fb8c8bd](https://github.com/ElaraLang/elara/commit/fb8c8bd56ee9b231b39e1004123883934913c0a6)) 
- *(actions)* Change the script...? - ([27dc8ea](https://github.com/ElaraLang/elara/commit/27dc8eaac5a23a955ae7336e96320b95663906d2)) 
- *(actions)* Run linux builds on self-hosted runner - ([e47fa1a](https://github.com/ElaraLang/elara/commit/e47fa1acbdc2e180788bd8c008331baaa665392a)) 
- *(actions)* Nevermind let's not do that - ([c684cb9](https://github.com/ElaraLang/elara/commit/c684cb95ab3c53c4a2508ccc8a8b676b5c6f7cc7)) 
- *(actions)* Log big files - ([e0158fd](https://github.com/ElaraLang/elara/commit/e0158fd46eb94fcaaf9df45b06dd4ceb8526e4fc)) 
- *(actions)* That seemed to work - now remove the logging - ([f9a9294](https://github.com/ElaraLang/elara/commit/f9a9294cc28589d3204c5c1e3c4e84f0a95764cf)) 
- *(logging)* Change back to info logging (really need to make this configurable at runtime) - ([7666ae9](https://github.com/ElaraLang/elara/commit/7666ae96126238a5f453a4462aedb692d0316093)) 
- *(nix)* Move from mission-control to just - ([ba41767](https://github.com/ElaraLang/elara/commit/ba4176752274ae6b6cdbc870d8bc1d808378380d)) 
- *(nix)* Add the old mission-control scripts back to the justfile - ([1508631](https://github.com/ElaraLang/elara/commit/15086319ecb703d2774a436775312f7409df0489)) 
- *(stdlib)* Remove random list from main file - ([85524a1](https://github.com/ElaraLang/elara/commit/85524a108d84963b0b7090093ffb952e9d4ff4f8)) 

### Build

- *(nix)* Update nix flake - ([f95de02](https://github.com/ElaraLang/elara/commit/f95de028cc2349f71901f8c5c7e7b0cd8e4b1558))
