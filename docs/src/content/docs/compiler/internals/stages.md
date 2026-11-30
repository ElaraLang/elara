---
title: Stages
---

The compiler is divided into a series of stages, each responsible for a specific part of the compilation process. Each stage (usually) takes input from the previous stage and produces output for the next stage. The inputs are fetched using the [Query System](/compiler/internals/architecture/queries/)

The stages are as follows:

1. **[Lexing](/compiler/internals/stages/lexing/)**: The source code is tokenized into a stream of tokens.
2. **[Parsing](/compiler/internals/stages/parsing/)**: The token stream is parsed into a Frontend AST.
3. **[Desugaring](/compiler/internals/stages/desugaring/)**: High-level syntax is simplified into a somewhat more uniform Desugared AST. 
4. **[Renaming](/compiler/internals/stages/renaming/)**: Names are resolved and qualified, some syntax sugar replaced by explicit primitive references.
5. **[Shunting](/compiler/internals/stages/shunting/)**: Operator precedence and associativity are resolved.
6. **[Type Inference](/compiler/internals/stages/type-inference/)**: Types are inferred and checked; kind inference is performed.
7. **[ToCore](/compiler/internals/stages/to-core/)**: The typed AST is lowered to the Core intermediate representation.
8. **[Core-to-Core](/compiler/internals/stages/core-to-core/)**: A series of Core transformation passes: optimisation, ANF conversion, closure lifting, and a second type checking pass.
9. **[JVM Backend](/compiler/internals/stages/jvm-backend/)**: Finalised Core is lowered to JVM IR, then emitted as class files.
