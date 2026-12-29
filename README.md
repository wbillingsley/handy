## Handy

<p class="logo-slogan">A library so small you could fork it...</p>

**Handy** is a small library that makes writing asynchronous applications easier in Scala and Scala.js. 

It has two main things in it:

* A tiny effect system that understands plurality (whether you are returning one or many things) across for-comprehensions.  
  This has both `Task`s (pure and lazy descriptions of something to do), and `Ref`s (pragmatic and eager, wrapping `Future` but you could also wrap other effect systems in there if you need)

* A permissions system based on "policy as code". This is very useful for scriptable permissions, such as "the student can only
  edit their own work, and only before the deadline, unless they've got an extension". Rules are ordinary Scala functions that compose by asking each other, and a per-user wallet remembers each answer, so shared rules are worked out once. 

Plus a few small pieces that go with them: typed ids and lookups, and `Latch`.

### How to obtain it

Handy is published to Maven Central for Scala 3 on the JVM and Scala.js. Add this to your build.sbt (with sbt 1, use
`%%%` for a Scala.js project):

    libraryDependencies += "com.wbillingsley" %% "handy" % "0.12.0-SNAPSHOT"

Until 0.12.0 is released, the snapshot needs the Central snapshots resolver:

    resolvers += Resolver.sonatypeCentralSnapshots

The documentation site is at [www.wbillingsley.com/handy](https://www.wbillingsley.com/handy), and
[SEMANTICS.md](SEMANTICS.md) describes what the types promise. Changes are in [CHANGELOG.md](CHANGELOG.md).


### Why handy - the advantages of small libraries in the age of AI...

I'm an academic who only occasionally gets to edit the systems he uses in his teaching courses. So, I used to get very frustrated that if it had been a while, first I'd have to update a lot of large dependencies and make who knows how many breaking changes to my code just because the libraries had updated.

So, I wrote my own tiny libraries, so they'd only update when I wanted them to, and kept them small enough that I can maintain them and that if you decide to use it - it's not a lot for you to maintain either.

Now, we're in the days of AI and I think that's the right decision - why depend on other projects' maintainers, update schedules, and the people writing them still caring about the projects, when maintaining your own (small) code is now so trivial to do.

There are 24 Scala files in the main package. To AI, that's nothing.

It also keeps my applications from being tied too closely to any particular web framework or database driver. The places where my code converts to their types and calls their APIs stay small and well-defined, so I can swap a database, or use two in the same application. And because my permission rules are in my code, not in the web framework, I could drop the framework (or make a native app) without rewriting them.

### An effect system that understands plurality...

Let's use the (impure) `Ref` version in this example - though there is an equivalent lazy and pure version called `Task`. 

* It makes working with for-comprehensions across `Future`, `Future[Option]` and collections simpler by handling *plurality*.

  ```scala
  (for {
    a <- futureSomething().toRef            // Ref[A]
    b <- producesAnOptionB(a).toRefOpt      // RefOpt[B]
    c <- thereAreLotsOfTheseCs(b).toRefMany // RefMany[C]
    d <- eachChasOneD(c).toRef              // RefMany[D] because we had many C 
  } yield d)                                // RefMany[D]
  ```

* Because `Ref` is a trait using *nominal* inheritance, it keeps function signatures small, and is very easy to plumb in an effect class from another system (e.g. an async database driver).

* A `RefMany` streams: reading one (with `foldLeft`, `foreach`, `first`, `take`, ...) pulls items as they are needed, and releases what it holds (such as a database cursor) when the read stops.

`Task` is the lazy and pure version -- it's so small that it's not even a trait, just a set of extension methods over `ExecutionContext => Ref[T]`

### How do the for-comprehensions work under the hood?

`Ref[T]`, `RefOpt[T]` and `RefMany[T]` each implement three binds, one for each kind of result:

* `flatMapOne[B](f: T => Ref[B])`

* `flatMapOpt[B](f: T => RefOpt[B])`

* `flatMapMany[B](f: T => RefMany[B])`

`flatMap` takes a given that is chosen by the type your function returns, and calls the right one. So the type-checker works out the plurality of the result: it is the larger of the two. If you flatMap one-to-opt you'll produce a `RefOpt`, but if you flatMap many-to-opt you'll produce a `RefMany`.

### Permissions as code

A permission is a value (a `Perm`), and a rule is an ordinary function that decides it. An `Approval` is a wallet for one user: you ask it for permissions, and it remembers the answers.

```scala
// Only the author may edit an essay, and only before the deadline
val EditEssay = Perm.onId[User, Essay, EssayId] { (prior, rEssay) =>
  for
    _ <- prior ask IsAuthor(rEssay)       // rules compose by asking other rules
    e <- rEssay
    a <- approveIf(e.open, "It is before the deadline", "The deadline has passed")
  yield a
}

approval ask EditEssay(essayId)           // Ref[Approved], or a failure with Refused
approval askBoolean EditEssay(essayId)    // Ref[Boolean]
```

A few things make this work well:

* **Permissions on an id are equal if their ids are equal**, however the item was given (as an id, or as a `Ref` to the item). So the wallet finds a remembered answer either way, and asking by id only fetches the item if a rule actually needs it.
* **Shared rules are worked out once.** Many rules can depend on the same one (for instance, "can view the course"), and the wallet remembers its answer, even while it is still being worked out.
* **Refusals are failures.** `Refused(message)` is an exception, so it works with the ordinary ways `Future` and `Try` signal failure. Any other failure (such as a database being unavailable) stays a failure, rather than being reported as a refusal.
* `ask(a, b, ...)` and `Perm.allOf` need every permission; `askAny` and `Perm.anyOf` need one.

The same rules can run in the browser (Scala.js) and on the server. The documentation site's
[permissions example](https://www.wbillingsley.com/handy/#/pages/permissions) runs a full set of rules in the browser,
and "Approval and Perm" in [SEMANTICS.md](SEMANTICS.md) describes exactly what the wallet promises.

### Ids and lookups

Ids are typed, so you can't accidentally pass the id of one kind of thing (e.g. a user) to a lookup that expects
another (e.g. a page). Define one by extending `Id`:

```scala
case class UserId(id:String) extends Id[User, String]
case class User(id:UserId, name:String) extends HasId[UserId]

given GetsId[User, UserId] = autoGetsId[User, UserId]   // how to get a User's id, for permissions
```

A lookup is just a function from an id to a `Ref`, so each kind of item can come from a different place (or a
different database):

```scala
given EagerLookUpOne[UserId, User] = id => usersTable.byId(id)

UserId("u1").lookUp     // Ref[User], looked up now
UserId("u1").lazily     // a LazyId: a Ref[User] that is only looked up if something needs the user
```

A `LazyId` is handy for permissions: if the answer is already in the wallet, the item is never fetched. An
`Approval` also carries a `LookUpCache`, so rules can avoid fetching the same item twice.

### One for-comprehension per API call

Because `Ref` unifies all these, a typical API call ends up as a single for-comprehension across each piece of
behaviour it needs:

```scala
def updatePage(approval:Approval[User], pageId:PageId, data:Json):Ref[Json] =
  for
    _ <- approval ask EditPage(pageId)
    updated <- PageModel.update(pageId.lazily, data)
    json <- PageToJson.toJson(updated)
  yield json
```

And the lower-level parts stay neatly separable, so we can swap databases (or even use different databases in the same
API call).

### Latch

A `Latch` is a clearable, lazily calculated `Future`. Latches can depend on each other: clearing one clears the ones
that depend on it, and they recalculate when next asked. That makes data flow in Scala.js apps (e.g., using the
[Veautiful](https://www.wbillingsley.com/veautiful) front end library) very simple.

```scala
val user = Latch.lazily(fetchCurrentUser())
val courses = user.flatMap(u => fetchCourses(u))

courses.request   // Future[Seq[Course]], fetching the user first if need be
user.clear()      // e.g. on logging out: courses is cleared too
```
