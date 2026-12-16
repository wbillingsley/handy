# handy

A small Scala 3 library (JVM and Scala.js) of composable, possibly-asynchronous references: `Ref` (one value),
`RefOpt` (zero or one), `RefMany` (any number), and their lazy counterparts `Task`, `TaskOpt`, `TaskMany`.

**Read [SEMANTICS.md](SEMANTICS.md) before changing behaviour.** It states what the types promise (cardinality rules,
failure vs absence, re-readability of RefMany, the RefIterator/RefConsumer protocol). Keep code, tests and that
document in agreement.

## Layout

- `handy/` – the core library, cross-built for JVM and JS (`handyJVM`, `handyJS`).
- `handy-reactive-streams/` – reactive-streams interop. Partly moved out of core and does not currently compile.

## Building and testing

- `sbt testFull` runs every test on the JVM and on Scala.js. (sbt 2 caches test results, so plain `sbt test` only
  re-runs tests affected by changes.)
- The toolchain is sbt 2, Scala 3.9 (LTS) and Scala.js. The `.devcontainer` provides it (Temurin 25, coursier, sbt).
- Tests must also run on Scala.js: avoid JVM-only APIs such as `Thread.sleep` in shared test code.
- Test suites extend `RefFunSuite` (not `munit.FunSuite`), so that tests returning a Ref are awaited.
- New RefMany implementations should be added to `RefManySemanticsSuite`.
