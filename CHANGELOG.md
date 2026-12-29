# Changelog

## 0.12.0 (unreleased)

The first release published to Maven Central, as `"com.wbillingsley" %% "handy" % "0.12.0"`. Earlier versions
were only available as snapshots, from JitPack (`"com.github.wbillingsley.handy" %% "handy" % "v0.11-SNAPSHOT"`)
or elsewhere. [SEMANTICS.md](SEMANTICS.md) describes what the types promise.

### Upgrading from 0.11

- **Scala 3.9 and Scala.js 1.23 are required.** The build uses sbt 2.
- **`collect` is deprecated.** Use `toSeq`, which reads a `RefMany` into a `Ref[Seq[T]]`.
- **A RefMany is exactly as re-readable as its source.** One over a stored collection can be read again. One over
  a single-use source (an `Iterator`, or a database cursor) fails with `RefManyConsumedException` if read a second
  time, rather than silently giving nothing. Mapping over a stored collection is lazy, so each read runs the
  function again. Use `memoise` to keep the items for re-reading, or `toTaskMany` to replay them as a task.
  `knownReusable` says whether a RefMany is known to be re-readable.
- **An exception thrown by the function passed to `foldLeft` gives a failed `Ref`** on every kind of RefMany.
  Some used to throw it.
- **`foreach` on a synchronous RefMany throws when it reaches a failed item.** Some kinds used to skip it.
- **`first` reads only as far as the first item.** Some kinds used to read the whole stream.
- **`RefIterator.process` closes the iterator it is given** when it stops.
- **`Approval.ask(p1, p2, ...)` stops at the first permission that is not approved.** It used to approve if the
  last permission was approved, whatever happened to the others.
- **`askBoolean` is false only for a `Refused`.** Any other failure (a lookup failing, a database being
  unavailable) is now a failure rather than `false`. If a rule refuses with another exception, make it a `Refused`.
- **`Refused` extends `Exception`** (without a stack trace), rather than `Throwable`.
- **The implicit conversion from `Approval` to `Ref[Approval]` is removed.** Write `RefItself(approval)` or
  `approval.itself`. Asking a `Ref[Approval]` (`askOne`, `ask`, `askAny`, `askBoolean`) still works, as extension
  methods.
- **An Approval remembers refusals as well as approvals**, and remembers an answer as soon as the work starts. See
  "Approval and Perm" in SEMANTICS.md.
- **The modules other than `handy` are removed:** `handy-reactive-streams`, `handy-play`, `handy-reactivemongo`,
  `handy-mongodb-async`, `handy-appbase-core` and `handy-user`.

### New

- `take` and `drop` on `RefMany` and `TaskMany`.
- `RefMany.fromResource(open)(read)(close)`, and `close` on `RefIterator`, so that a read that stops early (with
  `take`, `first`, or a failure) releases what it holds.
- `memoise` and `toTaskMany` on `RefMany`; `withFilter`, `toSeq`, `foldLeft` and `first` on `TaskMany`.
- `TaskOpt` can `flatMap` to `TaskMany`.
- `Approval.askAny`, `Perm.allOf` and `Perm.anyOf`.
- A documentation site, at https://www.wbillingsley.com/handy, with examples that run in the browser.

### Fixed

- `RefIterator.process` re-processed items, and ignored the consumer it was given back.
- Nested RefManys stopped at an empty inner collection.
- Asking for a permission by id looked the item up even when the answer was already known.
- Asks for the same permission that overlapped in time each worked it out separately.
- A permission rule that threw made `askOne` and `askBoolean` throw, rather than fail.
