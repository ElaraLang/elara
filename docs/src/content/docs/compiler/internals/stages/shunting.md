---
title: Shunting
---

The shunting stage resolves operator precedence and associativity, transforming flat sequences of infix operators into correctly nested expression trees. It converts binary operator syntax into curried prefix application - for example, `a + b` becomes `((+) a) b`.

Operators are annotated with precedence (0–9) and associativity via source-level [annotations](/language/syntax/annotations/); when no annotation is present, the defaults are precedence 9 and left-associative.

## Core Mechanisms

The module-level entry point is `runGetShuntedModuleQuery`, which takes a `Module SourceRegion Renamed` and produces a `Module SourceRegion Shunted`. The per-expression entry point is `fixExpr`, which first calls `fixOperators` to resolve precedence and associativity, then calls `shuntExpr` to convert binary operators into curried prefix calls.

### Operator Table

Precedence levels are integers in the range 0–9, validated by `mkPrecedence`, with higher precedence binding tighter. The operator table is stored as `OpTable` - a `Map` from location-ignored operator names to `OpInfo` records containing precedence and associativity.

Associativity is one of:

- `LeftAssociative` - `a + b + c` parses as `(a + b) + c`
- `RightAssociative` - `a :: b :: c` parses as `a :: (b :: c)`
- `NonAssociative` - cannot chain without explicit parentheses

Operator info is fetched per-declaration via the `GetOpInfo` query, which looks up `Fixity` and `Associativity` annotations from [annotations](/language/syntax/annotations/) in the source. `runGetOpTableInQuery` currently returns an empty map as a placeholder for future per-module operator scoping.

### Algorithm

`fixOperators` recursively descends through expressions containing `BinaryOperatorExpression` nodes. The core logic lives in `reassoc'`: given two adjacent operators `o1` and `o2` with operands `e1`, `e2`, `e3`:

- `o1` has higher precedence → left-associate
- `o2` has higher precedence → right-associate
- Equal precedence, same associativity → associate accordingly
- Equal precedence, different associativity → error (`SamePrecedenceError`)

Parenthesised expressions preserve their boundaries and re-enter recursion. After restructuring, `shuntExpr` converts each binary operator into a curried prefix call by applying the operator to the left operand, then applying the result to the right operand.

## Error Handling

When the shunting stage encounters problems, it throws a `ShuntError`:

- `SamePrecedenceError`- operators with same precedence but different associativity
- `LocalOperatorInfoNotSupported` - local operator references cannot carry operator info (for now?)

There is also a `ShuntWarning` type with `UnknownPrecedence`, when an operator is declared without a precedennce annotation.
