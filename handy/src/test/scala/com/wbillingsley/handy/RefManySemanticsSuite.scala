package com.wbillingsley.handy

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{ExecutionContext, Future}

/**
  * Regression tests for the semantics described in SEMANTICS.md:
  *   - a RefMany over a stored collection gives the same result every time it is read
  *   - a RefMany over a single-use source can be read once, and fails loudly on a second read
  *   - knownReusable, memoise and toTaskMany
  *   - a RefIterator is an immutable position (next is stable)
  *   - an empty inner collection is not the end of a nested stream
  *   - a consumer sees each item exactly once, and each step uses the consumer the previous step returned
  */
class RefManySemanticsSuite extends RefFunSuite {

  given ec:ExecutionContext = ExecutionContext.global

  def async[T](t: => T):Ref[T] = RefFuture(Future(t))

  /** Collects via the iterator API (RefConsumer), rather than via RefMany.foldLeft */
  def viaIterator[T](rm:RefMany[T]):Ref[List[T]] = RefConsumer.foldLeft(rm)(List.empty[T])(_ :+ _)

  /** Every RefMany shape derived from a plain collection, so each property is checked for all of them */
  val derived:Seq[(String, RefMany[Int])] = Seq(
    "map" -> RefIterableOnce(Seq(1, 2, 3)).map(identity),
    "withFilter" -> RefIterableOnce(Seq(1, 2, 3)).withFilter(_ => true),
    "flatMapOne" -> RefIterableOnce(Seq(1, 2, 3)).flatMapOne(RefItself(_)),
    "flatMapOpt" -> RefIterableOnce(Seq(1, 2, 3)).flatMapOpt(RefSome(_)),
    "flatMapMany" -> RefIterableOnce(Seq(1, 2, 3)).flatMapMany(x => RefIterableOnce(Seq(x))),
    "flatMapOne.map" -> RefIterableOnce(Seq(1, 2, 3)).flatMapOne(RefItself(_)).map(identity),
    "flatMapOpt.map" -> RefIterableOnce(Seq(1, 2, 3)).flatMapOpt(RefSome(_)).map(identity),
    "flatMapMany.map" -> RefIterableOnce(Seq(1, 2, 3)).flatMapMany(x => RefIterableOnce(Seq(x))).map(identity),
  )

  for (name, rm) <- derived do {
    test(s"$name: collecting twice gives the same result") {
      for
        a <- rm.toSeq
        b <- rm.toSeq
      yield
        assertEquals(a, Seq(1, 2, 3))
        assertEquals(b, Seq(1, 2, 3))
    }

    test(s"$name: first does not consume the stream") {
      for
        f <- rm.first.require
        all <- rm.toSeq
      yield
        assertEquals(f, 1)
        assertEquals(all, Seq(1, 2, 3))
    }

    test(s"$name: iterating twice gives the same result") {
      for
        a <- viaIterator(rm)
        b <- viaIterator(rm)
      yield
        assertEquals(a, List(1, 2, 3))
        assertEquals(b, List(1, 2, 3))
    }

    test(s"$name: foreach visits every item") {
      // These RefManys are all synchronous, so foreach has run by the time it returns
      val seen = scala.collection.mutable.Buffer.empty[Int]
      rm.foreach(seen.append)
      assertEquals(seen.toSeq, Seq(1, 2, 3))
    }
  }

  test("Re-reading a derived RefMany re-applies its function: it holds no results") {
    val calls = AtomicInteger()
    val rm = RefIterableOnce(Seq(1, 2, 3)).map { x => calls.incrementAndGet(); x }
    for
      _ <- rm.toSeq
      _ <- rm.toSeq
    yield assertEquals(calls.get, 6)
  }

  /** The same shapes, but over a source that can only be read once (as a database cursor might be) */
  def singleUseDerived:Seq[(String, () => RefMany[Int])] = Seq(
    "source" -> (() => RefMany.singleUse(Seq(1, 2, 3))),
    "map" -> (() => RefMany.singleUse(Seq(1, 2, 3)).map(identity)),
    "withFilter" -> (() => RefMany.singleUse(Seq(1, 2, 3)).withFilter(_ => true)),
    "flatMapOne" -> (() => RefMany.singleUse(Seq(1, 2, 3)).flatMapOne(RefItself(_))),
    "flatMapOpt" -> (() => RefMany.singleUse(Seq(1, 2, 3)).flatMapOpt(RefSome(_))),
    "flatMapMany" -> (() => RefMany.singleUse(Seq(1, 2, 3)).flatMapMany(x => RefIterableOnce(Seq(x)))),
  )

  for (name, make) <- singleUseDerived do {
    test(s"single-use $name: the first read gives every item") {
      for all <- make().toSeq yield assertEquals(all, Seq(1, 2, 3))
    }

    test(s"single-use $name: a second read fails with RefManyConsumedException") {
      val rm = make()
      for
        _ <- rm.toSeq
        second <- rm.toSeq.toFuture.failed.toRef
      yield assert(second.isInstanceOf[RefManyConsumedException], second)
    }

    test(s"single-use $name: a second read via the iterator fails") {
      val rm = make()
      for
        _ <- viaIterator(rm)
        second <- viaIterator(rm).toFuture.failed.toRef
      yield assert(second.isInstanceOf[RefManyConsumedException], second)
    }

    test(s"single-use $name: memoise makes it readable twice") {
      val rm = make().memoise
      for
        a <- rm.toSeq
        b <- viaIterator(rm)
      yield
        assertEquals(a, Seq(1, 2, 3))
        assertEquals(b, List(1, 2, 3))
    }
  }

  test("Deriving from a single-use RefMany counts as reading it") {
    val rm = RefMany.singleUse(Seq(1, 2, 3))
    val mapped = rm.map(identity)
    for
      _ <- mapped.toSeq
      second <- rm.toSeq.toFuture.failed.toRef
    yield assert(second.isInstanceOf[RefManyConsumedException], second)
  }

  test("A second foreach on a single-use RefMany throws") {
    val rm = RefMany.singleUse(Seq(1, 2, 3))
    rm.foreach(_ => ())
    intercept[RefManyConsumedException](rm.foreach(_ => ()))
  }

  test("knownReusable reflects how a RefMany was built") {
    val seq = RefIterableOnce(Seq(1, 2, 3))
    assert(seq.knownReusable)
    assert(seq.map(identity).knownReusable)
    assert(seq.withFilter(_ => true).knownReusable)
    assert(seq.map(identity).withFilter(_ => true).map(identity).knownReusable)
    assert(RefEmpty.knownReusable)
    assert(RefManyFailed(IllegalStateException()).knownReusable)

    // Built directly over stored Refs: a re-read revisits the same Refs, which hold their results
    val stored = RefIterableRef(Seq(async(1), async(2)))
    assert(stored.knownReusable)
    assert(stored.map(identity).knownReusable)
    assert(stored.withFilter(_ => true).knownReusable)
    assert(RefIterableRefOpt(Seq(RefSome(1), RefNone)).knownReusable)

    // Not known: a re-read calls the function again, which may redo asynchronous work or read a single-use source
    assert(!seq.flatMapOne(RefItself(_)).knownReusable)
    assert(!seq.flatMapOpt(RefSome(_)).knownReusable)
    assert(!seq.flatMapMany(x => RefIterableOnce(Seq(x))).knownReusable)
    assert(!stored.flatMapOne(RefItself(_)).knownReusable)
    assert(!stored.flatMapOpt(RefSome(_)).knownReusable)
    // ... and that is inherited by anything derived from them
    assert(!seq.flatMapOne(RefItself(_)).map(identity).knownReusable)
    assert(!seq.flatMapOne(RefItself(_)).withFilter(_ => true).knownReusable)
    assert(!seq.flatMapOpt(RefSome(_)).map(identity).knownReusable)
    // Not known: the inner RefMany may be several Futures away
    assert(!async(Seq(1, 2)).flatMapMany(RefIterableOnce(_)).knownReusable)
    // Single-use sources
    assert(!RefMany.singleUse(Seq(1, 2, 3)).knownReusable)
    assert(!RefMany.singleUse(Seq(1, 2, 3)).map(identity).knownReusable)
  }

  test("memoise returns a known-reusable RefMany itself, without reading it") {
    val calls = AtomicInteger()
    val rm = RefIterableOnce(Seq(1, 2, 3)).map { x => calls.incrementAndGet(); x }
    assert(rm.memoise eq rm)
    assertEquals(calls.get, 0)
  }

  test("memoise holds the items of a RefMany that is not known to be reusable, reading it only once") {
    val calls = AtomicInteger()
    val rm = async(Seq(1, 2, 3)).flatMapMany(RefIterableOnce(_)).map { x => calls.incrementAndGet(); x }
    val m = rm.memoise
    assert(m.knownReusable)
    assert(m.memoise eq m)
    for
      a <- m.toSeq
      b <- viaIterator(m)
      c <- m.map(_ * 10).toSeq
    yield
      assertEquals(a, Seq(1, 2, 3))
      assertEquals(b, List(1, 2, 3))
      assertEquals(c, Seq(10, 20, 30))
      assertEquals(calls.get, 3)
  }

  test("map and withFilter of a memoised RefMany stay known reusable, without holding anything more") {
    val calls = AtomicInteger()
    val m = async(Seq(1, 2, 3)).flatMapMany(RefIterableOnce(_)).memoise
    val derived = m.map { x => calls.incrementAndGet(); x * 10 }.withFilter(_ > 10)
    assert(derived.knownReusable)
    assert(derived.memoise eq derived)
    assert(!m.flatMapOne(RefItself(_)).knownReusable)
    for
      a <- derived.toSeq
      b <- viaIterator(derived)
    yield
      assertEquals(a, Seq(20, 30))
      assertEquals(b, List(20, 30))
      // A view, not a buffer: the function is re-applied on each read
      assertEquals(calls.get, 6)
  }

  test("Re-reading a flatMapOne re-issues its lookups; memoising it does not") {
    val lookups = AtomicInteger()
    def lookUp(id:Int):Ref[String] = async { lookups.incrementAndGet(); s"item $id" }
    val rm = RefIterableOnce(Seq(1, 2, 3)).flatMapOne(lookUp)
    assert(!rm.knownReusable)
    for
      _ <- rm.toSeq
      _ <- rm.toSeq
      _ = assertEquals(lookups.get, 6)
      m = rm.memoise
      a <- m.toSeq
      b <- m.toSeq
    yield
      assertEquals(a, Seq("item 1", "item 2", "item 3"))
      assertEquals(b, a)
      assertEquals(lookups.get, 9)
  }

  test("A synchronous flatMapOne can still be single-use, so it is not known reusable") {
    // The function reads a single-use source: synchronous, but it fails if called a second time
    val cursor = RefMany.singleUse(Seq(1, 2, 3))
    val rm = RefIterableOnce(Seq("total")).flatMapOne(_ => cursor.toSeq.map(_.sum))
    assert(!rm.knownReusable)
    for
      first <- rm.toSeq
      second <- rm.toSeq.toFuture.failed.toRef
    yield
      assertEquals(first, Seq(6))
      assert(second.isInstanceOf[RefManyConsumedException], second)
  }

  test("memoise makes a RefMany whose function reads a single-use source re-readable") {
    val cursor = RefMany.singleUse(Seq(1, 2, 3))
    val m = RefIterableOnce(Seq("total")).flatMapOne(_ => cursor.toSeq.map(_.sum)).memoise
    for
      a <- m.toSeq
      b <- m.toSeq
    yield
      assertEquals(a, Seq(6))
      assertEquals(b, Seq(6))
  }

  test("memoise of a failed RefMany fails when read") {
    val m = async[Seq[Int]](throw IllegalStateException("boom")).flatMapMany(RefIterableOnce(_)).memoise
    m.toSeq.toFuture.failed.map(e => assertEquals(e.getMessage, "boom"))
  }

  test("toTaskMany replays the same items on each run, without redoing the work") {
    val calls = AtomicInteger()
    val task = RefMany.singleUse(Seq(1, 2, 3)).map { x => calls.incrementAndGet(); x }.toTaskMany
    for
      a <- task.runAsync.toSeq
      b <- task.runAsync.toSeq
    yield
      assertEquals(a, Seq(1, 2, 3))
      assertEquals(b, Seq(1, 2, 3))
      assertEquals(calls.get, 3)
  }

  test("A TaskMany built from its source re-runs it on each run") {
    val runs = AtomicInteger()
    val task:TaskMany[Int] = Task.prepareMany { runs.incrementAndGet(); RefMany.singleUse(Seq(1, 2, 3)) }
    for
      a <- task.toSeq.runAsync
      b <- task.toSeq.runAsync
    yield
      assertEquals(a, Seq(1, 2, 3))
      assertEquals(b, Seq(1, 2, 3))
      assertEquals(runs.get, 2)
  }

  test("TaskMany supports withFilter, foldLeft and first") {
    val task:TaskMany[Int] = Task.prepareMany(RefIterableOnce(Seq(1, 2, 3, 4)))
    val evens = for x <- task if x % 2 == 0 yield x
    for
      e <- evens.toSeq.runAsync
      sum <- task.foldLeft(0)(_ + _).runAsync
      f <- task.first.runAsync.require
    yield
      assertEquals(e, Seq(2, 4))
      assertEquals(sum, 10)
      assertEquals(f, 1)
  }

  test("Asking a RefIterator for next twice gives the same position") {
    for
      it <- RefIterableOnce(Seq(1, 2, 3)).iterator.require
      a <- it.next.flatMapOpt(_.item).require
      b <- it.next.flatMapOpt(_.item).require
    yield
      assertEquals(a, 2)
      assertEquals(b, 2)
  }

  test("An empty first inner collection does not end a nested stream") {
    val rm = RefIterableOnce(Seq(Seq.empty[Int], Seq(1, 2))).flatMapMany(s => RefIterableOnce(s))
    for l <- viaIterator(rm) yield assertEquals(l, List(1, 2))
  }

  test("An empty middle inner collection does not end a nested stream") {
    val rm = RefIterableOnce(Seq(Seq(1), Seq.empty[Int], Seq.empty[Int], Seq(2))).flatMapMany(s => RefIterableOnce(s))
    for l <- viaIterator(rm) yield assertEquals(l, List(1, 2))
  }

  test("An asynchronously empty inner collection does not end a nested stream") {
    val rm = RefIterableOnce(Seq(Seq(1), Seq.empty[Int], Seq(2))).flatMapMany(s => async(s).flatMapMany(RefIterableOnce(_)))
    for l <- viaIterator(rm) yield assertEquals(l, List(1, 2))
  }

  test("A nested stream with all inner collections empty is empty") {
    val rm = RefIterableOnce(Seq(Seq.empty[Int], Seq.empty[Int])).flatMapMany(s => RefIterableOnce(s))
    for l <- viaIterator(rm) yield assertEquals(l, Nil)
  }

  test("Crossing an asynchronous boundary between inner collections neither repeats nor drops items") {
    val rm = RefIterableOnce(Seq(1, 2)).flatMapMany(i => async(i).flatMapMany(j => RefIterableOnce(Seq(j, j * 10))))
    for l <- viaIterator(rm) yield assertEquals(l, List(1, 10, 2, 20))
  }

  test("Asynchronous items are each given to the fold function once") {
    val calls = AtomicInteger()
    val rm = RefIterableRef(Seq(async(1), async(2)))
    for sum <- RefConsumer.foldLeft(rm)(0) { (a, b) => calls.incrementAndGet(); a + b } yield
      assertEquals(sum, 3)
      assertEquals(calls.get, 2)
  }

  test("Each step uses the consumer that the previous step returned") {
    case class Take(n:Int) extends RefConsumer[Int, List[Int]] {
      def process(b:List[Int], a:RefOpt[Int]) =
        a.map(x => (b :+ x, if n > 1 then Some(Take(n - 1)) else None)).orElse((b, Some(this)).itself)
    }
    for
      it <- RefIterableOnce(1 to 10).iterator.require
      taken <- RefIterator.process(List.empty[Int])(it, Take(3))
    yield assertEquals(taken, List(1, 2, 3))
  }

  test("A consumer can stop early after an asynchronous step") {
    case class TakeAsync(n:Int) extends RefConsumer[Int, List[Int]] {
      def process(b:List[Int], a:RefOpt[Int]) =
        async(()).flatMapOne { _ =>
          a.map(x => (b :+ x, if n > 1 then Some(TakeAsync(n - 1)) else None)).orElse((b, Some(this)).itself)
        }
    }
    for
      it <- RefIterableOnce(1 to 10).iterator.require
      taken <- RefIterator.process(List.empty[Int])(it, TakeAsync(3))
    yield assertEquals(taken, List(1, 2, 3))
  }

  test("A long stream of asynchronous items folds without overflowing the stack") {
    val rm = RefIterableRef((1 to 50000).map(i => RefFuture(Future.successful(i))))
    for sum <- RefConsumer.foldLeft(rm)(0L)(_ + _) yield assertEquals(sum, 1250025000L)
  }

  test("A long synchronous stream folds via the iterator without overflowing the stack") {
    for sum <- RefConsumer.foldLeft(RefIterableOnce(1 to 200000))(0L)(_ + _) yield assertEquals(sum, 20000100000L)
  }

  test("A long run of empty inner collections is skipped without overflowing the stack") {
    val rm = RefIterableOnce((1 to 100000).map(i => if i == 100000 then Seq(i) else Seq.empty[Int]))
      .flatMapMany(s => RefIterableOnce(s))
    for l <- viaIterator(rm) yield assertEquals(l, List(100000))
  }

  test("A failed item fails the fold") {
    val rm = RefIterableRef(Seq(RefItself(1), RefFailed(IllegalStateException("boom")), RefItself(3)))
    RefConsumer.foldLeft(rm)(0)(_ + _).toFuture.failed.map(e => assertEquals(e.getMessage, "boom"))
  }

  test("first reads only as far as the first item, skipping empty slots") {
    val calls = AtomicInteger()
    val rm = RefIterableOnce(Seq(0, 0, 1, 2, 3)).flatMapOpt { x =>
      calls.incrementAndGet()
      if x == 0 then RefNone else RefSome(x)
    }
    for f <- rm.first.require yield
      assertEquals(f, 1)
      assertEquals(calls.get, 3)
  }

  test("first of a nested stream skips empty and asynchronously empty inner collections") {
    val rm = RefIterableOnce(Seq(Seq.empty[Int], Seq.empty[Int], Seq(7, 8)))
      .flatMapMany(s => async(s).flatMapMany(RefIterableOnce(_)))
    for f <- rm.first.require yield assertEquals(f, 7)
  }

  test("An exception thrown by the fold function becomes a failed result") {
    val rm = RefIterableOnce(Seq(1, 2, 3))
    val folded = rm.foldLeft(0) { (a, b) => if b == 2 then throw IllegalStateException("boom") else a + b }
    folded.toFuture.failed.map(e => assertEquals(e.getMessage, "boom"))
  }

  test("foreach on a synchronous RefMany throws a failed item") {
    val rm = RefIterableRef(Seq(RefItself(1), RefFailed(IllegalStateException("boom")), RefItself(3)))
    val seen = scala.collection.mutable.Buffer.empty[Int]
    val e = intercept[IllegalStateException](rm.foreach(seen.append))
    assertEquals(e.getMessage, "boom")
    assertEquals(seen.toSeq, Seq(1))
  }


  // ---- take and drop ----

  def nonZero(x:Int):RefOpt[Int] = if x == 0 then RefNone else RefSome(x)

  /** RefMany shapes that all give 1 to 5, including async items, empty slots, nesting, and the general take/drop */
  def oneToFive:Seq[(String, () => RefMany[Int])] = Seq(
    "stored" -> (() => RefIterableOnce(1 to 5)),
    "single-use" -> (() => RefMany.singleUse(1 to 5)),
    "stored async Refs" -> (() => RefIterableRef((1 to 5).map(async(_)))),
    "async flatMapOne" -> (() => RefIterableOnce(1 to 5).flatMapOne(async(_))),
    "flatMapOpt with empty slots" -> (() => RefIterableOnce(Seq(0, 1, 0, 2, 3, 0, 4, 5, 0)).flatMapOpt(nonZero)),
    "async flatMapOpt with empty slots" ->
      (() => RefIterableOnce(Seq(0, 1, 0, 2, 3, 0, 4, 5, 0)).flatMapOpt(x => async(x).flatMapOpt(nonZero))),
    "flatMapMany with empty and async inners" ->
      (() => RefIterableOnce(Seq(Seq(), Seq(1, 2), Seq(), Seq(3), Seq(4, 5), Seq()))
        .flatMapMany(s => async(s).flatMapMany(RefIterableOnce(_)))),
    "future" -> (() => async(1 to 5).flatMapMany(RefIterableOnce(_))),
    "memoised" -> (() => async(1 to 5).flatMapMany(RefIterableOnce(_)).memoise),
    "taken" -> (() => RefIterableOnce(Seq(0, 1, 0, 2, 3, 4, 5, 6, 7)).flatMapOpt(nonZero).take(5)),
    "dropped" -> (() => RefIterableOnce(Seq(9, 0, 9, 1, 2, 3, 4, 5)).flatMapOpt(nonZero).drop(2)),
    "taken.map" -> (() => RefIterableOnce(Seq(1, 2, 3, 4, 5, 6)).flatMapOpt(nonZero).take(5).map(identity)),
    "dropped.withFilter" -> (() => RefIterableOnce(0 to 5).flatMapOpt(RefSome(_)).drop(1).withFilter(_ > 0)),
    "dropped.flatMapOne" -> (() => RefIterableOnce(0 to 5).flatMapOpt(RefSome(_)).drop(1).flatMapOne(async(_))),
    "dropped.flatMapOpt" ->
      (() => RefIterableOnce(Seq(9, 1, 0, 2, 3, 4, 0, 5)).flatMapOpt(RefSome(_)).drop(1).flatMapOpt(nonZero)),
    "resource" -> (() => Counted(1 to 5).rm()),
    "async resource" -> (() => Counted(1 to 5).rm(asyncReads = true)),
    "resource.flatMapMany of resources" ->
      (() => Counted(Seq(1, 3, 0, 5)).rm().flatMapMany { i =>
        val inner = Map(1 -> Seq(1, 2), 3 -> Seq(3, 4), 0 -> Seq(), 5 -> Seq(5))(i)
        Counted(inner).rm(asyncReads = i == 3)
      }),
    "dropped.flatMapMany" -> (() => RefIterableOnce(Seq(9, 1, 2, 3, 4, 5)).flatMapOpt(RefSome(_)).drop(1)
      .flatMapMany(x => if x % 2 == 0 then async(Seq(x)).flatMapMany(RefIterableOnce(_)) else RefIterableOnce(Seq(Seq(), Seq(x)).flatten))),
  )

  for (name, make) <- oneToFive do {
    test(s"$name: reads 1 to 5") {
      for all <- make().toSeq yield assertEquals(all, Seq(1, 2, 3, 4, 5))
    }

    test(s"$name: take") {
      for
        a <- make().take(2).toSeq
        b <- make().take(0).toSeq
        c <- make().take(10).toSeq
        d <- viaIterator(make().take(3))
        e <- make().take(3).first.require
      yield
        assertEquals(a, Seq(1, 2))
        assertEquals(b, Seq())
        assertEquals(c, Seq(1, 2, 3, 4, 5))
        assertEquals(d, List(1, 2, 3))
        assertEquals(e, 1)
    }

    test(s"$name: drop") {
      for
        a <- make().drop(2).toSeq
        b <- make().drop(0).toSeq
        c <- make().drop(10).toSeq
        d <- viaIterator(make().drop(3))
        e <- make().drop(3).first.require
      yield
        assertEquals(a, Seq(3, 4, 5))
        assertEquals(b, Seq(1, 2, 3, 4, 5))
        assertEquals(c, Seq())
        assertEquals(d, List(4, 5))
        assertEquals(e, 4)
    }

    test(s"$name: take and drop combine") {
      for
        a <- make().take(4).drop(1).toSeq
        b <- make().drop(1).take(2).toSeq
        c <- make().drop(1).drop(1).take(10).take(2).toSeq
      yield
        assertEquals(a, Seq(2, 3, 4))
        assertEquals(b, Seq(2, 3))
        assertEquals(c, Seq(3, 4))
    }
  }

  test("take reads only as far as it needs to") {
    val viaRefs = AtomicInteger()
    val viaOpts = AtomicInteger()
    val viaNested = AtomicInteger()
    val a = RefIterableOnce(1 to 10).flatMapOne { x => viaRefs.incrementAndGet(); async(x) }.take(3)
    val b = RefIterableOnce(1 to 10).flatMapOpt { x => viaOpts.incrementAndGet(); async(x).flatMapOpt(RefSome(_)) }.take(3)
    val c = RefIterableOnce(1 to 10).flatMapMany { x => viaNested.incrementAndGet(); async(Seq(x)).flatMapMany(RefIterableOnce(_)) }.take(3)
    for
      x <- a.toSeq
      y <- b.toSeq
      z <- c.toSeq
    yield
      assertEquals(Seq(x, y, z), Seq(Seq(1, 2, 3), Seq(1, 2, 3), Seq(1, 2, 3)))
      assertEquals(Seq(viaRefs.get, viaOpts.get, viaNested.get), Seq(3, 3, 3))
  }

  test("The general take asks for each item once") {
    val calls = AtomicInteger()
    val rm = RefIterableOnce(1 to 5).flatMapOpt(RefSome(_)).take(5).flatMapOne { x => calls.incrementAndGet(); async(x) }.take(2)
    for all <- rm.toSeq yield
      assertEquals(all, Seq(1, 2))
      assertEquals(calls.get, 2)
  }

  test("take and drop are as re-readable as their source") {
    val stored = RefIterableOnce(1 to 5)
    val storedOpts = RefIterableRefOpt((1 to 5).map(RefSome(_)))
    assert(stored.take(2).knownReusable)
    assert(stored.drop(2).knownReusable)
    assert(storedOpts.take(2).knownReusable)
    assert(storedOpts.drop(2).map(identity).knownReusable)
    assert(!storedOpts.take(2).flatMapOne(RefItself(_)).knownReusable)
    assert(!RefIterableOnce(1 to 5).flatMapOpt(RefSome(_)).take(2).knownReusable)
    assert(!RefMany.singleUse(1 to 5).take(2).knownReusable)
    val t = storedOpts.drop(1).take(2)
    for
      a <- t.toSeq
      b <- t.toSeq
    yield
      assertEquals(a, Seq(2, 3))
      assertEquals(b, Seq(2, 3))
  }

  test("take of a single-use source counts as reading it") {
    val rm = RefMany.singleUse(1 to 5).flatMapOpt(RefSome(_)).take(2)
    for
      a <- rm.toSeq
      second <- rm.toSeq.toFuture.failed.toRef
    yield
      assertEquals(a, Seq(1, 2))
      assert(second.isInstanceOf[RefManyConsumedException], second)
  }

  test("A dropped item that fails fails the read") {
    val rm = RefIterableRef(Seq(RefItself(1), RefFailed(IllegalStateException("boom")), RefItself(3))).drop(2)
    rm.toSeq.toFuture.failed.map(e => assertEquals(e.getMessage, "boom"))
  }

  test("A long drop does not overflow the stack") {
    for all <- RefIterableOnce(1 to 100001).flatMapOpt(RefSome(_)).drop(100000).toSeq yield assertEquals(all, Seq(100001))
  }

  test("A long take of asynchronous items does not overflow the stack") {
    val rm = RefIterableOnce(1 to 30000).flatMapOpt(x => RefFuture(Future.successful(x)).flatMapOpt(RefSome(_))).take(20000)
    for sum <- rm.foldLeft(0L)(_ + _) yield assertEquals(sum, 200010000L)
  }

  test("TaskMany supports take and drop") {
    val task:TaskMany[Int] = Task.prepareMany(RefIterableOnce(1 to 5))
    for
      a <- task.take(2).toSeq.runAsync
      b <- task.drop(3).toSeq.runAsync
    yield
      assertEquals(a, Seq(1, 2))
      assertEquals(b, Seq(4, 5))
  }


  // ---- close ----

  /** A resource that counts how often it is opened, read and closed */
  class Counted(items:Seq[Int], failAt:Option[Int] = None) {
    val opens = AtomicInteger()
    val reads = AtomicInteger()
    val closes = AtomicInteger()

    def rm(asyncReads:Boolean = false):RefMany[Int] = RefMany.fromResource {
      opens.incrementAndGet()
      RefItself(items.iterator)
    } { it =>
      val n = reads.incrementAndGet()
      if failAt.contains(n) then throw IllegalStateException("read failed")
      val o = it.nextOption()
      if asyncReads then async(o).flatMapOpt(RefOpt(_)) else RefOpt(o)
    } { _ => closes.incrementAndGet() }
  }

  test("A resource is not opened until it is read, and each read opens and closes it once") {
    val c = Counted(1 to 3)
    val rm = c.rm().map(identity).take(2)
    assertEquals(c.opens.get, 0)
    assert(!rm.knownReusable)
    for
      a <- rm.toSeq
      b <- rm.toSeq
    yield
      assertEquals(a, Seq(1, 2))
      assertEquals(b, Seq(1, 2))
      assertEquals(c.opens.get, 2)
      assertEquals(c.closes.get, 2)
  }

  /** Each way a read can end, with the result it should give */
  def endings:Seq[(String, RefMany[Int] => Ref[Any], Any)] = Seq(
    ("reading to the end", _.toSeq, Seq(1, 2, 3, 4, 5)),
    ("take", _.take(2).toSeq, Seq(1, 2)),
    ("first", _.first.require, 1),
    ("drop then take", _.drop(2).take(1).toSeq, Seq(3)),
    ("drop past the end", _.drop(10).toSeq, Seq()),
    ("map then take", _.map(_ * 10).take(1).toSeq, Seq(10)),
    ("withFilter then first", _.withFilter(_ > 3).first.require, 4),
    ("flatMapOne then take", _.flatMapOne(async(_)).take(2).toSeq, Seq(1, 2)),
    ("flatMapMany then take", _.flatMapMany(x => RefIterableOnce(Seq(x, x))).take(3).toSeq, Seq(1, 1, 2)),
    ("a consumer that stops early", rm => rm.iterator.require.flatMapOne { it =>
      case class Take(n:Int) extends RefConsumer[Int, List[Int]] {
        def process(b:List[Int], a:RefOpt[Int]) =
          a.map(x => (b :+ x, if n > 1 then Some(Take(n - 1)) else None)).orElse((b, Some(this)).itself)
      }
      RefIterator.process(List.empty[Int])(it, Take(2))
    }, List(1, 2)),
  )

  for
    (name, read, expected) <- endings
    asyncReads <- Seq(false, true)
  do test(s"A resource is closed once after ${if asyncReads then "async " else ""}reads ending by $name") {
    val c = Counted(1 to 5)
    for result <- read(c.rm(asyncReads)) yield
      assertEquals(result, expected)
      assertEquals(c.opens.get, 1)
      assertEquals(c.closes.get, 1)
  }

  test("take does not read a resource further than it needs to") {
    val c = Counted(1 to 5)
    for a <- c.rm().take(2).toSeq yield
      assertEquals(a, Seq(1, 2))
      assertEquals(c.reads.get, 2)
  }

  for asyncReads <- Seq(false, true) do {
    test(s"A resource is closed once when ${if asyncReads then "an async" else "a"} read fails") {
      val c = Counted(1 to 5, failAt = Some(3))
      for e <- c.rm(asyncReads).toSeq.toFuture.failed.toRef yield
        assertEquals(e.getMessage, "read failed")
        assertEquals(c.closes.get, 1)
    }

    test(s"A resource is closed once when the fold function throws${if asyncReads then " (async reads)" else ""}") {
      val c = Counted(1 to 5)
      val folded = c.rm(asyncReads).foldLeft(0) { (a, b) => if b == 2 then throw IllegalStateException("boom") else a + b }
      for e <- folded.toFuture.failed.toRef yield
        assertEquals(e.getMessage, "boom")
        assertEquals(c.closes.get, 1)
    }

    test(s"A failed dropped item closes the resource${if asyncReads then " (async reads)" else ""}") {
      val c = Counted(1 to 5, failAt = Some(2))
      for e <- c.rm(asyncReads).drop(3).toSeq.toFuture.failed.toRef yield
        assertEquals(e.getMessage, "read failed")
        assertEquals(c.closes.get, 1)
    }
  }

  test("Stopping part-way through nested resources closes each one that was opened") {
    val inners = (1 to 3).map(i => Counted(Seq(i, i * 10, i * 100)))
    val outer = Counted(Seq(0, 1, 2))
    val rm = outer.rm().flatMapMany(i => inners(i).rm(asyncReads = i == 1)).take(4)
    for all <- rm.toSeq yield
      assertEquals(all, Seq(1, 10, 100, 2))
      assertEquals(inners.map(_.opens.get), Seq(1, 1, 0))
      assertEquals(inners.map(_.closes.get), Seq(1, 1, 0))
      assertEquals(outer.closes.get, 1)
  }

  test("Stopping part-way through resources nested in a collection closes each one that was opened") {
    val inners = (1 to 3).map(i => Counted(Seq(i, i * 10, i * 100)))
    val rm = RefIterableOnce(0 to 2).flatMapMany(i => inners(i).rm(asyncReads = i == 1)).take(4)
    for all <- rm.toSeq yield
      assertEquals(all, Seq(1, 10, 100, 2))
      assertEquals(inners.map(_.opens.get), Seq(1, 1, 0))
      assertEquals(inners.map(_.closes.get), Seq(1, 1, 0))
  }

  test("A failure to close fails an otherwise successful read") {
    val rm = RefMany.fromResource(RefItself(Iterator(1, 2)))(it => RefOpt(it.nextOption()))(_ => throw IllegalStateException("close failed"))
    for e <- rm.first.toFutureOpt.failed.toRef yield assertEquals(e.getMessage, "close failed")
  }

  test("A failure to close is suppressed in a failed read") {
    val rm = RefMany.fromResource(RefItself(Iterator(1, 2))) { it =>
      if it.hasNext then RefOpt(it.nextOption()) else throw IllegalStateException("read failed")
    }(_ => throw IllegalStateException("close failed"))
    for e <- rm.toSeq.toFuture.failed.toRef yield
      assertEquals(e.getMessage, "read failed")
      assertEquals(e.getSuppressed.toSeq.map(_.getMessage), Seq("close failed"))
  }

}
