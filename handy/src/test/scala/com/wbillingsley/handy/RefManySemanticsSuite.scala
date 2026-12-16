package com.wbillingsley.handy

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{ExecutionContext, Future}

/**
  * Regression tests for the semantics described in SEMANTICS.md:
  *   - a RefIterator is an immutable position (next is stable)
  *   - an empty inner collection is not the end of a nested stream
  *   - a consumer sees each item exactly once, and each step uses the consumer the previous step returned
  */
class RefManySemanticsSuite extends RefFunSuite {

  given ec:ExecutionContext = ExecutionContext.global

  def async[T](t: => T):Ref[T] = RefFuture(Future(t))

  /** Collects via the iterator API (RefConsumer), rather than via RefMany.foldLeft */
  def viaIterator[T](rm:RefMany[T]):Ref[List[T]] = RefConsumer.foldLeft(rm)(List.empty[T])(_ :+ _)

  /** Every RefMany shape derived from a plain collection */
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
    test(s"$name: foreach visits every item") {
      // These RefManys are all synchronous, so foreach has run by the time it returns
      val seen = scala.collection.mutable.Buffer.empty[Int]
      rm.foreach(seen.append)
      assertEquals(seen.toSeq, Seq(1, 2, 3))
    }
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
        a.map(x => (b :+ x, if n > 1 then Some(Take(n - 1)) else None)) orElse (b, Some(this)).itself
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
          a.map(x => (b :+ x, if n > 1 then Some(TakeAsync(n - 1)) else None)) orElse (b, Some(this)).itself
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

}
