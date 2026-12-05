# Expressions & Patterns

## Expressions

In Pinafore, the main program is a single expression.
These are the different kinds of expressions:

* *string literals*: `"abc\ndef"`. Use backslash for certain escapes.
* *numeric literals*: `34.5`, `~34.5`. The first is a rational, the second is an inexact number (internally represented as a double).
* *names*: `x`. These are bound by declarators (e.g `let`) and patterns in function bindings (`fn`).
* *functions*: `fn x => x + 2 * x`, `fn {Just x => x; Nothing => 0;}`. These are constructed by `fn`, and may have one "case", matching a pattern to an expression, or multiple cases in `{}` braces.
* *if expressions*: `if t then "yes" else "no"`.
* [*declarated expressions*](declarations.md): `let {x = 3} x + x`, `with N x`. The declarator modifies the expressions to pass declarations.
* [*do-notation*](do-notation.md): `do {x <- f; pure (x + x);}`. This notation makes it easier to work with monad-like types.
* [*applicative notation*](applicative-notation.md): `ap.List {%x + %y}`. This notation makes it easier to work with applicative-like types.
* *function applications*: `sort mylist`. This is applying an expression (the function) to an expression (the argument).
* *list constructors*: `[1,2,3]`.
* *tuple constructors*: `(1,"xyz",())`. Note that there are no tuple types larger than pairs, so this is equivalent to `(1,("xyz",()))`.

## Patterns

Patterns are for matching against values in function cases (`fn`) and in `let`-bindings.
Patterns bind names.

* An underscore matches everything.
* A lower-case name matches everything, and binds that name.
* A capitalised name (followed by zero or more patterns) matches a data constructor.
* The form `P@Q` matches when both patterns `P` and `Q` match, and binds names from both patterns.
* The form `P : T` matches when `P` matches. Pinafore will reject this if pattern `P` cannot be subsumed to type `T`.
* The form `P :? T` matches when the value can be [dynamically cast](dynamic-supertypes.md) to `T`, and `P` matches that.
* The form `P as N` matches when `P` matches. It puts the names that `P` binds in [namespace](declarations.md#namespaces--namespace-declarations) `N` for use outside `P`. Expressions inside `P` use their original scope.
* The form `P let {P1 = E1; P2 = E2; ...}` first matches `P` against the input, then matches each expression against its corresponding pattern from left to right. Each expression can use names bound by `P` and by earlier clauses. The whole pattern binds all of those names. If any match fails, the whole pattern fails.

For example, `fn {Just x let {True = x > 0; y = x + 1} => y; _ => 0}` returns `x + 1` for a positive `x` and `0` otherwise.
