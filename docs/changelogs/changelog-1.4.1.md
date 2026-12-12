# Changelog

## 1.4.1 (unreleased)

### Bug Fixes: macro (`async`)

*   Literal and singleton types required by the expected type are kept instead of widened: vals, match results, lambda bodies, by-name and varargs arguments ([#176], [#180], [#186])
*   An async lambda body or by-name argument whose type is narrower than the expected result compiles with an invariant or abstract `F` (`F[Circle | Square]` where `F[Shape]` is expected) ([#190])
*   Evaluation order: a non-stable qualifier of a method call or an assignment, and a sync argument which is not a pure path, are evaluated before async arguments, once ([#168], [#178], [#182])
*   `if`, `while`, `&&`, `||`, assignment, `throw`: changed sync parts are used when another part is async; fixed assignment to a field of an async qualifier ([#163], [#164])
*   Async partial functions: all pattern binds are rebound, the closure keeps the `PartialFunction` type, a result in `F` is flattened in each case ([#154], [#156], [#158])
*   Substitution of lambda parameters changes the types of local definitions and patterns ([#172])
*   A spliced sequence argument (`xs*`) is bound with the type of the sequence ([#189])
*   `await` of `F[a.type]` with an invariant monad, also in the compiler plugin ([#214])
*   Inline methods: an async lambda bound to a parameter of a transparent inline method; `await` in a by-name argument; `await` in an argument of an inline call returning a lambda; an inline call with bindings as an argument keeps its bindings; a changed binding with an unchanged body is kept; async arguments are awaited in their order, before the next arguments are evaluated ([#185], [#193], [#208], [#227], [#230], [#231])
*   No `-Wunused` warnings for an async context parameter via a context lambda, and for val destructuring inside `async` (`-Wunused:patvars`) ([#146], [#149])
*   `ValCpsTree` moved to another owner: the block with the val is built for the owner of the val, then moved (not reached by current transformations) ([#234])

### Bug Fixes: compiler plugin

*   Literal and singleton types of async values, required by the declared type, are kept ([#198]); `if` / `match` with an async branch, bound to a val with a literal type ([#224])
*   Local direct-style methods are transformed, also when copied into a new lambda ([#206])
*   An async partial function literal with a result in `F` is unshifted ([#195]); via runtime await it stays a partial function ([#219])
*   A block with statements, which ends with a lambda or a partial function, keeps the statements before the lambda ([#218])
*   A `try` whose value is an async lambda stays a `try` ([#220])
*   A record of an inlined binding is found by the symbol of the proxy ([#194])

### Restrictions

Reported as a compile error, instead of failing or generating wrong code:

*   Macro: a match with async cases, expected to have singleton types of terms (`x.type | y.type`) ([#179], [#180])
*   Macro: an async lambda as the result of an inline call, which is cast, applied or bound to a variable ([#192], [#215])
*   Plugin: an async finalizer of a `try` whose value is an async lambda ([#220])

### Build

*   Add Scala 3.10.1 to the cross versions (3.9.0 default, 3.8.4, 3.10.1); the `logic` and `loom` modules are cross-built too ([#239])
*   Bump scala-js to 1.23.0, scalajs-env-nodejs to 1.7.0 ([#236])
*   Bump scala-native to 0.5.13 ([#238])

### Tests

*   Selected `tests-cli` reproductions run against the current build on CI ([#147], [#152])
*   JS: async test methods return the `FutureCompleter` result, so they are awaited ([#160])
*   Loom test runtimes: fixed races (flaky `Test18Loom.testPME`) ([#162], [#173])
*   futureScope: trace of scopes when `testExceptionPropagation` fails or times out ([#181])
*   Compiler-plugin tests: Scala.js classpath without a hard-coded Scala version ([#237])
*   `TestShiftSIP47` (SIP-47 clause interleaving) is enabled again ([9e4e582](https://github.com/dotty-cps-async/dotty-cps-async/commit/9e4e582a))

### Documentation

*   Current release 1.4.1; the library needs Scala 3.9.0 or later (since 1.4.0); the `-next` artifacts, last published for 1.1.2, are no longer listed ([#241])

### Notes

*   With Scala 3.10, `AsyncList.take(n)` and `AsyncIterator.take(n)` without the collection type are ambiguous: the 3.10 standard library adds `Factory.IArrayFactory`. Give the type: `take[List](n)`.

[#146]: https://github.com/dotty-cps-async/dotty-cps-async/pull/146
[#147]: https://github.com/dotty-cps-async/dotty-cps-async/pull/147
[#149]: https://github.com/dotty-cps-async/dotty-cps-async/pull/149
[#152]: https://github.com/dotty-cps-async/dotty-cps-async/pull/152
[#154]: https://github.com/dotty-cps-async/dotty-cps-async/pull/154
[#156]: https://github.com/dotty-cps-async/dotty-cps-async/pull/156
[#158]: https://github.com/dotty-cps-async/dotty-cps-async/pull/158
[#160]: https://github.com/dotty-cps-async/dotty-cps-async/pull/160
[#162]: https://github.com/dotty-cps-async/dotty-cps-async/pull/162
[#163]: https://github.com/dotty-cps-async/dotty-cps-async/pull/163
[#164]: https://github.com/dotty-cps-async/dotty-cps-async/pull/164
[#168]: https://github.com/dotty-cps-async/dotty-cps-async/pull/168
[#172]: https://github.com/dotty-cps-async/dotty-cps-async/pull/172
[#173]: https://github.com/dotty-cps-async/dotty-cps-async/pull/173
[#176]: https://github.com/dotty-cps-async/dotty-cps-async/pull/176
[#178]: https://github.com/dotty-cps-async/dotty-cps-async/pull/178
[#179]: https://github.com/dotty-cps-async/dotty-cps-async/issues/179
[#180]: https://github.com/dotty-cps-async/dotty-cps-async/pull/180
[#181]: https://github.com/dotty-cps-async/dotty-cps-async/pull/181
[#182]: https://github.com/dotty-cps-async/dotty-cps-async/pull/182
[#185]: https://github.com/dotty-cps-async/dotty-cps-async/pull/185
[#186]: https://github.com/dotty-cps-async/dotty-cps-async/pull/186
[#189]: https://github.com/dotty-cps-async/dotty-cps-async/pull/189
[#190]: https://github.com/dotty-cps-async/dotty-cps-async/pull/190
[#192]: https://github.com/dotty-cps-async/dotty-cps-async/issues/192
[#193]: https://github.com/dotty-cps-async/dotty-cps-async/pull/193
[#194]: https://github.com/dotty-cps-async/dotty-cps-async/pull/194
[#195]: https://github.com/dotty-cps-async/dotty-cps-async/pull/195
[#198]: https://github.com/dotty-cps-async/dotty-cps-async/pull/198
[#206]: https://github.com/dotty-cps-async/dotty-cps-async/pull/206
[#208]: https://github.com/dotty-cps-async/dotty-cps-async/pull/208
[#214]: https://github.com/dotty-cps-async/dotty-cps-async/pull/214
[#215]: https://github.com/dotty-cps-async/dotty-cps-async/pull/215
[#218]: https://github.com/dotty-cps-async/dotty-cps-async/pull/218
[#219]: https://github.com/dotty-cps-async/dotty-cps-async/pull/219
[#220]: https://github.com/dotty-cps-async/dotty-cps-async/pull/220
[#224]: https://github.com/dotty-cps-async/dotty-cps-async/pull/224
[#227]: https://github.com/dotty-cps-async/dotty-cps-async/pull/227
[#230]: https://github.com/dotty-cps-async/dotty-cps-async/pull/230
[#231]: https://github.com/dotty-cps-async/dotty-cps-async/pull/231
[#234]: https://github.com/dotty-cps-async/dotty-cps-async/pull/234
[#236]: https://github.com/dotty-cps-async/dotty-cps-async/pull/236
[#237]: https://github.com/dotty-cps-async/dotty-cps-async/pull/237
[#238]: https://github.com/dotty-cps-async/dotty-cps-async/pull/238
[#239]: https://github.com/dotty-cps-async/dotty-cps-async/pull/239
[#241]: https://github.com/dotty-cps-async/dotty-cps-async/pull/241
