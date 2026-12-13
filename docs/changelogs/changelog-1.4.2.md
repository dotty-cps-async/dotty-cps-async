# Changelog

## 1.4.2 (2026-12-13)

### Bug Fixes: macro (`async`)

*   A nested `async` in a lambda argument crashed the compiler in the pickler (`assertion failed: unresolved symbols: value InferAsyncArg_this`) when the monad is given by a lazy val, as `given catsIO` of cps-async-connect-cats-effect: a regression of 1.4.1 ([#244], [#245])
*   The call of an inline method on a receiver with `await`, whose body has types that depend on the receiver (`ctx.T` with `val ctx` of the class), did not compile: the types in the inlined body refer to the awaited value ([#246], [#247])

### Build

*   Packaging fails when a jar contains nested copies of its class tree: the 1.4.1 compiler plugin for Scala 3.9.0 was published with such copies, restored from the sbt 2 cache (39 MB instead of 1.2 MB) ([#248])
*   The javadoc jar of the compiler plugin is a stub with a README ([#249])

### Notes

*   Because of the monthly publishing limit of Maven Central, 1.4.2 is published first to the Maven repository https://dotty-cps-async.github.io/maven-repo/, and to Maven Central later. Until then, add the repository: `resolvers += "dotty-cps-async" at "https://dotty-cps-async.github.io/maven-repo/"` (sbt), `//> using repository https://dotty-cps-async.github.io/maven-repo/` (scala-cli).

[#244]: https://github.com/dotty-cps-async/dotty-cps-async/issues/244
[#245]: https://github.com/dotty-cps-async/dotty-cps-async/pull/245
[#246]: https://github.com/dotty-cps-async/dotty-cps-async/issues/246
[#247]: https://github.com/dotty-cps-async/dotty-cps-async/pull/247
[#248]: https://github.com/dotty-cps-async/dotty-cps-async/pull/248
[#249]: https://github.com/dotty-cps-async/dotty-cps-async/pull/249
