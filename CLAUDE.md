# handy

A small Scala 3 library (JVM and Scala.js) of composable, possibly-asynchronous references: `Ref` (one value),
`RefOpt` (zero or one), `RefMany` (any number), and their lazy counterparts `Task`, `TaskOpt`, `TaskMany`.

**Read [SEMANTICS.md](SEMANTICS.md) before changing behaviour.** It states what the types promise (cardinality rules,
failure vs absence, re-readability of RefMany, the RefIterator/RefConsumer protocol). Keep code, tests and that
document in agreement.

## Layout

- `handy/` – the core library, cross-built for JVM and JS (`handyJVM`, `handyJS`).
- `docs/` – the documentation site, a Scala.js app built with Doctacular (from veautiful). Not published.
  - The site shows README.md, SEMANTICS.md and CHANGELOG.md themselves (webpack bundles them as strings), so edit
    those files rather than copying text into the site.
  - Each example's page shows its own source file from `docs/src/main/scala/docs/examples/`, so the code shown is
    the code that runs. The examples must compile against the current library, so a breaking change shows up there.
  - `sbt docs/deployFast` bundles it into `docs/packed/` (run `npm install` in `docs/` first); open
    `docs/index.html` through a local web server to try it.

## Building and testing

- `sbt testFull` runs every test on the JVM and on Scala.js. (sbt 2 caches test results, so plain `sbt test` only
  re-runs tests affected by changes.)
- The toolchain is sbt 2, Scala 3.9 (LTS) and Scala.js. The `.devcontainer` provides it (Temurin 25, coursier, sbt).
- Tests must also run on Scala.js: avoid JVM-only APIs such as `Thread.sleep` in shared test code.
- Test suites extend `RefFunSuite` (not `munit.FunSuite`), so that tests returning a Ref are awaited.
- New RefMany implementations should be added to `RefManySemanticsSuite`.

## Releasing

Publishing follows veautiful's set-up: sbt-ci-release, run by `.github/workflows/ci-release.yml`.

- Every push to master publishes `<versionStr>-SNAPSHOT` (see `versionStr` in build.sbt) to Maven Central's
  snapshot repository, if `sbt testFull` passes.
- Pushing a tag such as `v0.12.0` publishes that release to Maven Central. After a release, raise `versionStr` to
  the next version being worked on.
- `.github/workflows/deploy-docs.yml` builds the docs site on every push to master and publishes it to the
  gh-pages branch (https://www.wbillingsley.com/handy).
- Record user-visible changes in CHANGELOG.md, under the unreleased version, as they are made. Breaking changes go
  under "Upgrading from ...", saying what to change.

