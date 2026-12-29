# Semantics of Ref, RefOpt, RefMany and Task

This describes what handy's types promise. Code and tests should agree with it; if they don't, either the code or this
document is wrong, and the disagreement should be resolved rather than worked around.

## Cardinality

Each type says how many values to expect:

| Type         | Values       | Rough equivalent         |
|--------------|--------------|--------------------------|
| `Ref[T]`     | exactly one  | `Future[T]`              |
| `RefOpt[T]`  | zero or one  | `Future[Option[T]]`      |
| `RefMany[T]` | any number   | an asynchronous `Iterable[T]`, or `Iterator[T]` if its source can only be read once |

Order them One < Opt < Many. `flatMap` (and so a for-comprehension) returns the **higher** of the two cardinalities
involved:

|                | `=> Ref` | `=> RefOpt` | `=> RefMany` |
|----------------|----------|-------------|--------------|
| **Ref**        | Ref      | RefOpt      | RefMany      |
| **RefOpt**     | RefOpt   | RefOpt      | RefMany      |
| **RefMany**    | RefMany  | RefMany     | RefMany      |

The explicit forms are `flatMapOne`, `flatMapOpt` and `flatMapMany`. `Task`, `TaskOpt` and `TaskMany` follow the same
table.

A guard (`if`) in a for-comprehension over a `Ref` produces a `RefOpt`: filtering can make a value absent, so the result
type says so.

## Failure and absence

- Every type can fail: `RefFailed`, `RefOptFailed`, `RefManyFailed`, or a Future that fails. Failure propagates through
  `map` and `flatMap*` and can be handled with `recoverWith` / `recoverManyWith`.
- Absence is `RefNone` (for `RefOpt`) or an empty `RefMany`. Absence is not failure.
- **Convention:** a `NoSuchElementException` means "not found". `RefNone.require` fails with one, and `toRefOpt`
  turns a failure with one back into `RefNone`. Applications rely on this (for example, mapping it to HTTP 404).
  A consequence is that an *unexpected* `NoSuchElementException` (e.g. from `Option.get` or `Map.apply`) inside a
  chain also becomes `RefNone` when converted with `toRefOpt`.
- Known inconsistency: synchronous Refs run functions immediately, so an exception thrown inside `RefItself(x).map(f)`
  is thrown to the caller, whereas the same exception inside a `RefFuture` becomes a failed Ref.

## Eager and lazy

- `Ref`, `RefOpt` and `RefMany` are **eager**: a `RefFuture` is already running when you hold it. Holding a Ref is
  holding a result (or a result in progress), not a description of work.
- `Task[T]` (`ExecutionContext => Ref[T]`) is the **lazy** counterpart: nothing runs until it is given an execution
  context (`runAsync`), and it can be run any number of times. Use `Task.prepare` (`prepareOpt`, `prepareMany`) to
  make sure the work starts on that context rather than when the Task is built.
- In short: Ref types are results; Task types are recipes. To re-run a stream, use `TaskMany`.

## RefMany

A RefMany is a thin layer over its source, and is **exactly as re-readable as that source**.

- **Over a stored collection** (an `Iterable`), it can be read any number of times. Derived RefManys (`map`,
  `flatMap*`, `withFilter`) hold their parent and their function, not results: each read goes back to the parent and
  applies the function again. So reading twice does the work twice (including re-issuing any lookups made in
  `flatMapOne`, and failing if the function reads a single-use source), but nothing is held in memory beyond the
  source. Use `memoise` to read again without redoing the work.
- **Over a single-use source** (an `Iterator`, a cursor, a hot stream), it can be read once. A second read fails with
  `RefManyConsumedException` (or throws it, for `foreach`) rather than silently giving no items. Deriving from a
  RefMany counts as reading it. `RefMany.singleUse(items)` makes such a RefMany, for tests that stand in for a
  database cursor.
- **Ordered.** Items come out in source order, including across `flatMapMany` and asynchronous items.
- **Empty children are not the end.** In a nested RefMany (from `flatMapMany`), an empty inner RefMany, whether known
  synchronously or only once a Future completes, is skipped; later inner RefManys are still read.
- **Every read goes through `iterator`.** `foldLeft`, `first`, `foreach` and `toSeq` are built on it (some
  implementations keep a direct equivalent that runs no caller code). So reads behave the same for every kind of
  RefMany: `first` reads only as far as the first item, and an exception thrown by a fold function becomes a failed
  result.
- `foreach` on an asynchronous RefMany starts the work and returns; it does not wait. It stops at the first failure,
  and throws that failure if it is known synchronously (a failed item or a thrown exception on a synchronous RefMany,
  or a second read of a single-use source).

### take and drop

- `take(n)` gives the first n items, and reading it reads the source only as far as the nth item: it does not ask
  for anything more (no further lookups, no further cursor reads).
- `drop(n)` gives all but the first n items. The dropped items are still read, so a dropped item that fails fails
  the read. (To skip rows in a database, put the skip in the query.)
- Both count items, not empty slots: an element removed by `flatMapOpt` or a filter does not count.
- Both are as re-readable as their source (`knownReusable` is the source's). On a single-use source, reading a
  `take` counts as reading the source, even though the rest of it is left unread.
- They work on any RefMany, through `RefManyFromIterator`, which transforms the source's iterator position by
  position. Shapes that allow it do the same more directly (a view over a stored collection, the first n Refs of
  `RefIterableRef`).

### Reading, keeping, and re-running

| You want | Use | Cost |
|---|---|---|
| The items, as data | `toSeq: Ref[Seq[T]]` | reads everything into memory |
| A RefMany you can read again | `memoise: RefMany[T]` | free if `knownReusable`; otherwise reads everything into memory now |
| Something re-runnable that replays these items | `toTaskMany: TaskMany[T]` | as `memoise` |
| Something re-runnable that re-fetches each run | build a `TaskMany` from the source, e.g. `Task.prepareMany(dao.findMany(q))` | each run redoes the work |

`collect` is deprecated: it is the old name for `toSeq`.

`knownReusable` is **conservative**. It is true only if a re-read is known to be safe and cheap: it cannot fail on a
source that has already been consumed, and it does not redo asynchronous work (such as re-issuing lookups).
Re-applying a pure function is allowed. It is decided from how the RefMany was built, without reading it. False
means "not known", not "not reusable".

| Built as | `knownReusable` |
|---|---|
| A stored collection (`Iterable`), or `RefIterableRef` / `RefIterableRefOpt` directly over stored Refs | true: a re-read revisits the same values, or the same Refs, which hold their results |
| `RefEmpty`, `RefManyFailed`, a memoised RefMany, and the `map` / `withFilter` of a memoised RefMany | true |
| `map`, `withFilter` | the parent's answer (assuming the function is pure) |
| `flatMapOne`, `flatMapOpt`, `flatMapMany`, and anything derived from them | false: a re-read calls the function again, which may redo asynchronous work or read a single-use source |
| Anything that waits on a Future (`RefFutureRefMany`) | false: the inner RefMany may be several Futures away |
| A single-use source | false |

Whether the function in a `flatMap*` returns something synchronous does not change this: a synchronous function can
still read a single-use source (`d => cursor.toSeq`), and re-reading calls it again either way. Actual behaviour on a
re-read is always decided at the source, so the flag can only be wrong in the safe direction. It exists for
`memoise`, which uses it to decide between returning the RefMany as it is and holding its items. In a typical
for-comprehension that does lookups, the flag is false, and `memoise` holds the results (as references to the items,
not copies), so that later reads replay them rather than re-issuing the lookups.

`toTaskMany` **replays**; it does not re-fetch. A RefMany is a result and does not know how to redo the work that
produced it.

## RefIterator and RefConsumer

`RefMany.iterator: RefOpt[RefIterator[T]]` is the streaming primitive. It is `RefNone` only if the RefMany is empty.

A `RefIterator[T]` is an **immutable position** in the stream:

- `item: RefOpt[T]` is the value at this position. `RefNone` here means a *skipped slot* (for instance an element that
  `flatMapOpt` or a filter removed), **not** the end of the stream. A failed `item` is a failed element.
- `next: RefOpt[RefIterator[T]]` is the following position. `RefNone` here, and only here, means the end of the stream.
  Asking for `next` twice gives the same position.

- `close()` releases whatever the read holds (a database cursor, say). It applies to the whole read, not just one
  position, and must be safe to call more than once. The default does nothing.

`item` and `next` may resolve independently: a consumer can learn that there is a next position before the current
item's value has arrived.

A `RefConsumer[T, R]` consumes positions one at a time. `process(state, item)` returns the new state and either
`Some(consumer)` to continue (possibly a different consumer) or `None` to stop early.

`RefIterator.process(start)(iterator, consumer)` drives a consumer over an iterator. It guarantees:

- each item is given to a consumer exactly once, in order;
- each step uses the consumer returned by the previous step;
- it does not grow the stack, however long the stream: synchronous stretches run as a loop, and it hops through a
  Future on the execution context between asynchronous steps.
- an exception thrown by the consumer or the iterator becomes a failed result, not a thrown exception.
- when it stops, however it stops (the end, the consumer stopping early, or a failure), it closes the last position
  it reached. A failure to close fails a successful result, or is added to a failed one as a suppressed exception.

`RefConsumer.foldLeft` is a fold built on this, which skips empty slots.

### Releasing resources

The code that drives a read closes it; the code that uses a RefMany does not need to know there is anything to close.

- Every read built on `RefIterator.process` (`foldLeft`, `first`, `foreach`, `toSeq`, and so `take`, `drop` and the
  rest) closes the iterator when it stops.
- Wrappers (`map`, `flatMap*`, `take`, `drop`, nested RefManys) pass `close` on to what they wrap. `take` closes its
  source as soon as it has its last item. A nested RefMany closes each inner read when it finishes or is abandoned.
- A source releases itself when it reaches its end or fails, so a read that runs to the end is released even if no
  one calls `close`.
- `RefMany.fromResource(open)(read)(close)` builds a RefMany over a resource. It opens the resource when a read starts
  (so a RefMany that is never read holds nothing), and releases it exactly once per read. Each read opens it again,
  so it is re-readable but not `knownReusable`.
- Code that calls `iterator` and walks it by hand, and stops before the end, must call `close` itself.

## Approval and Perm

A `Perm[U]` is a rule, written as ordinary code, that resolves to `Ref[Approved]`. An `Approval[U]` asks rules on
behalf of one user (`who`) and remembers the answers. A rule can ask other rules through the Approval it is given
(`prior ask OtherPerm(...)`), so rules compose. The same rules can run in the browser (Scala.js) and on the server.

- A refusal is a failure with `Refused`. Any other failure (a lookup failing, a database being unavailable, a rule
  throwing) stays a failure, and is not reported as a refusal. A rule that throws fails the ask; it does not throw.
- Permissions that are equal share an answer. `Perm.onId` generators make permissions that are equal when they
  come from the same generator and have the same id, however the item was given. Permissions from different
  generators are never equal, even over the same type. Asking by id only looks the item up if the rule has to run.
- An Approval remembers approvals and refusals, but not other failures, so the next ask tries again. It remembers
  an answer as soon as the work starts, so asks that overlap in time share one resolution.
- Remembered answers are never invalidated. They are a snapshot of the rules' facts (roles, times) when they were
  asked: when those may have changed, use a new Approval, or `askAfresh`.
- A rule must not depend on itself. If it does, asking it never completes.
- `ask(p1, p2, ...)` (and `Perm.allOf`) asks in order and stops at the first that is not approved. `askAny` (and
  `Perm.anyOf`) asks in order and stops at the first approval. If none is approved, it fails with the first failure
  that was not a refusal, or else with a `Refused` giving each different reason.
- `askBoolean` is false for a refusal, and a failure for anything else.

## Testing

- Test suites extend `RefFunSuite`, which makes munit wait for (and fail on) a returned `Ref`, `RefOpt` or `RefMany`.
  A plain `munit.FunSuite` only waits on Futures, so a test returning a Ref would pass even if its assertion failed.
- `RefManySemanticsSuite` checks the properties above across the different RefMany implementations, over both
  re-readable and single-use sources. A new RefMany implementation should be added to it.
- `ApprovalSuite` checks the properties of Approval and Perm.
