package com.wbillingsley.handy

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.language.higherKinds

/**
 * A reference that is expected to contain several items
 */
trait RefMany[+T] extends RSuper[T] {

  /** map, as in functors */
  def map[B](func: T => B):RefMany[B]

  /** bind, as in monads */
  def bind[B](f: T => RefMany[B]):RefMany[B] = flatMapMany(f)

  /**
   * Calls func on each item. On an asynchronous RefMany this starts the work and returns without waiting.
   * Reading stops at the first failure; if that failure is known synchronously (for instance, a second read of a
   * single-use source, or an exception thrown by func on a synchronous RefMany), it is thrown.
   */
  def foreach[U](func: T => U):Unit = foldLeft(())((_, t) => { func(t); () }) match {
    case RefFailed(e) => throw e
    case _ => ()
  }

  def flatMap[B, R[_], Result[_]](func: T => R[B])(implicit imp: RCFMT[RefMany, R, Result]):Result[B] = imp.flatMap(this, func)

  def flatMapOne[B](func: T => Ref[B]):RefMany[B]

  def flatMapOpt[B](func: T => RefOpt[B]):RefMany[B]

  def flatMapMany[B](func: T => RefMany[B]):RefMany[B]

  def withFilter(func: T => Boolean):RefMany[T]

  /**
   * The first n items. Reading it reads this RefMany only as far as the nth item. Empty slots (from flatMapOpt or a
   * filter) are not counted. As re-readable as this RefMany.
   */
  def take(n:Int):RefMany[T] =
    if n <= 0 then RefEmpty
    else RefManyFromIterator(() => iterator.map(RefIterators.Take(_, n)), knownReusable)

  /**
   * All but the first n items. The dropped items are still read, so a dropped item that fails fails the read.
   * As re-readable as this RefMany.
   */
  def drop(n:Int):RefMany[T] =
    if n <= 0 then this
    else RefManyFromIterator(() => iterator.flatMapOpt(RefIterators.drop(_, n)), knownReusable)

  /** The first item, if any. Reads only as far as the first item. */
  def first:RefOpt[T] = {
    given ExecutionContext = RefFuture.executionContext
    iterator.flatMapOpt { it => RefIterator.process(Option.empty[T])(it, RefConsumer.firstItem[T]).flatMapOpt(RefOpt(_)) }
  }

  /**
   * A fold across this (possibly asynchronous) collection
   * initial will only be evaluated in the success case.
   * An exception thrown by each becomes a failed result.
   */
  def foldLeft[B](initial: =>B)(each:(B, T) => B):Ref[B] = {
    given ExecutionContext = RefFuture.executionContext
    iterator.option.flatMapOne {
      case Some(it) => RefIterator.process(initial)(it, RefConsumer.folding(each))
      case None => RefItself(initial)
    }
  }

  /**
   * Recovers from failures producing the list -- for instance if this is a RefFailed, or a RefFutureRefMany that fails.
   * Note that it does not recover from individual elements within the list failing.
   */
  def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[B]

  /**
   * Called when the RefMany is "ready". This is equivalent to
   * fold(initial){ (_,_) => initial } but without calling the empty folder for each value
   */
  def whenReady[B](f: RefMany[T] => B):Ref[B]

  /**
   * Reads all the items into a sequence.
   */
  def toSeq:Ref[Seq[T]] = {
    foldLeft(mutable.Buffer.empty[T]) {
      (buf, item) => buf.append(item)
      buf
    }.map(_.toSeq)
  }

  @deprecated("Use toSeq to read the items into a sequence, memoise to keep a RefMany that can be read again, or toTaskMany for something re-runnable", "0.11")
  def collect:Ref[Seq[T]] = toSeq

  /**
   * The streaming primitive: every read (foldLeft, first, foreach, toSeq) is built on it, so an implementation need
   * only provide this and the derivations. RefNone only if this RefMany is empty.
   */
  def iterator:RefOpt[RefIterator[T]]

  /**
   * True only if reading this RefMany again is known to be safe and cheap: a re-read cannot fail on a source that has
   * already been consumed, and does not redo asynchronous work (such as re-issuing lookups). Re-applying a pure
   * function, as map and withFilter do, is allowed.
   *
   * False means "not known", not "not reusable": a RefMany that says false may still turn out to be re-readable, but a
   * caller that needs to read it more than once should memoise it.
   *
   * This is decided by how the RefMany was built, without reading it. A RefMany over a stored collection is known
   * reusable, and so are its map and withFilter (assuming their functions are pure). flatMapOne, flatMapOpt and
   * flatMapMany are not, because a re-read calls their function again, and it may do asynchronous work or read a
   * single-use source. Nor is anything that waits on a Future (the inner RefMany may be several Futures away).
   */
  def knownReusable:Boolean = false

  /**
   * A RefMany that can be read any number of times.
   *
   * If this is knownReusable, that is this RefMany itself, at no cost. Otherwise this RefMany is read now, and its items
   * are held in memory for later reads.
   */
  def memoise:RefMany[T] = if knownReusable then this else RefMemoised(toSeq)

  /**
   * A TaskMany that can be run any number of times, each run giving this RefMany's items.
   *
   * Note that running it replays these items; it does not re-fetch them. A RefMany is a result and does not know how to
   * redo the work that produced it. For a TaskMany that re-runs a query each time, build it from the query instead
   * (for example `Task.prepareMany(dao.findMany(query))`).
   */
  def toTaskMany:TaskMany[T] = {
    val m = memoise
    (_:ExecutionContext) => m
  }

}

trait RefManySync[+T] extends RefMany[T]

/**
 * Thrown (or failed with) when a RefMany whose source can only be read once is read a second time.
 */
class RefManyConsumedException extends IllegalStateException(
  "This RefMany has already been read, and its source can only be read once. Call memoise (or toTaskMany) before " +
  "reading it more than once, or build a TaskMany from the source if each read should re-fetch."
)

/**
 * A RefMany over items that have been (or are being) read into memory. Always reusable.
 *
 * Its map and withFilter are also memoised RefManys: lazy views over the same held items, so they stay reusable
 * without holding anything more. Its flatMapOne, flatMapOpt and flatMapMany follow the usual rules.
 */
case class RefMemoised[+T](items:Ref[Iterable[T]]) extends RefMany[T] {

  private def inner:RefMany[T] = items.flatMapMany(it => RefIterableOnce(it))

  override def knownReusable:Boolean = true

  override def memoise:RefMany[T] = this

  override def toSeq:Ref[Seq[T]] = items.map(_.toSeq)

  override def map[B](func: T => B):RefMany[B] = RefMemoised(items.map(_.view.map(func)))

  override def flatMapOne[B](func: T => Ref[B]):RefMany[B] = inner.flatMapOne(func)

  override def flatMapOpt[B](func: T => RefOpt[B]):RefMany[B] = inner.flatMapOpt(func)

  override def flatMapMany[B](func: T => RefMany[B]):RefMany[B] = inner.flatMapMany(func)

  override def withFilter(func: T => Boolean):RefMany[T] = RefMemoised(items.map(_.view.filter(func)))

  override def take(n:Int):RefMany[T] = RefMemoised(items.map(_.view.take(n)))

  override def drop(n:Int):RefMany[T] = RefMemoised(items.map(_.view.drop(n)))

  override def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[B] = inner.recoverManyWith(pf)

  override def whenReady[B](f: RefMany[T] => B):Ref[B] = items.map(_ => f(this))

  override def iterator:RefOpt[RefIterator[T]] = inner.iterator
}

object RefMany {

  /**
   * A RefMany over these items that can only be read once, as a database cursor or network stream might be.
   * Useful in tests, to check that code does not read a RefMany twice when its real source would not allow it.
   */
  def singleUse[T](items:IterableOnce[T]):RefMany[T] = RefIterableOnce(items.iterator)

  /**
   * A RefMany over a resource that must be released, such as a database cursor.
   *
   * `open` is called when a read starts, not when this RefMany is created, so a RefMany that is never read holds
   * nothing. `read` gives the next item, or RefNone at the end. `close` is called exactly once per read: when the items
   * run out, when reading fails, or when the reader stops early (take, first, or a consumer that stops).
   *
   * Each read opens the resource again (re-running the query, say), so it can be read more than once, but it is not
   * knownReusable: memoise it to hold the items instead.
   */
  def fromResource[R, T](open: => Ref[R])(read: R => RefOpt[T])(close: R => Unit):RefMany[T] =
    RefManyFromIterator(() => RefIterators.openResource(open, read, close), false)

  implicit object FMOne
  implicit object FMOpt
  implicit object FMMany

  /**
   * FlatMap from many to many returns a RefMany.
   */
  implicit object ManyToMany extends RCFMT[RefMany, RefMany, RefMany] {
    def flatMap[A, B](from: RefMany[A], f: A => RefMany[B]):RefMany[B] = {
      from.flatMapMany(f)
    }
  }

  /**
    * FlatMap from many to many returns a RefMany.
    */
  implicit object ManyToOpt extends RCFMT[RefMany, RefOpt, RefMany] {
    def flatMap[A, B](from: RefMany[A], f: A => RefOpt[B]):RefMany[B] = {
      from.flatMapOpt(f)
    }
  }

  /**
   * FlatMap from many to one returns a RefMany.
   */
  implicit object ManyToOne extends RCFMT[RefMany, Ref, RefMany] {
    def flatMap[A, B](from: RefMany[A], f: A => Ref[B]):RefMany[B] = {
      from.flatMapOne(f)
    }
  }


}

/**
  * A ref which has failed before it has even begun to stream
  * @param throwable the failure
  */
case class RefManyFailed(throwable: Throwable) extends RefMany[Nothing] with RefManySync[Nothing] {

  override def map[B](func: Nothing => B): RefMany[B] = this

  override def foreach[U](func: Nothing => U): Unit = {}

  override def flatMapOne[B](func: Nothing => Ref[B]): RefMany[B] = this

  override def flatMapOpt[B](func: Nothing => RefOpt[B]): RefMany[B] = this

  override def flatMapMany[B](func: Nothing => RefMany[B]): RefMany[B] = this

  override def withFilter(func: Nothing => Boolean): RefMany[Nothing] = this

  override def take(n:Int): RefMany[Nothing] = this

  override def drop(n:Int): RefMany[Nothing] = this

  override def first: RefOpt[Nothing] = RefOptFailed(throwable)

  /**
    * A fold across this (possibly asynchronous) collection
    * initial will only be evaluated in the success case.
    */
  override def foldLeft[B](initial: => B)(each: (B, Nothing) => B): Ref[B] = RefFailed(throwable)

  /**
    * Recovers from failures producing the list -- for instance if this is a RefFailed, or a RefFutureRefMany that fails.
    * Note that it does not recover from individual elements within the list failing.
    */
  override def recoverManyWith[B >: Nothing](pf: PartialFunction[Throwable, RefMany[B]]): RefMany[B] = {
    pf.applyOrElse(throwable, { (_:Throwable) => this })
  }

  /**
    * Called when the RefMany is "ready". This is equivalent to
    * fold(initial){ (_,_) => initial } but without calling the empty folder for each value
    */
  override def whenReady[B](f: RefMany[Nothing] => B): Ref[B] = RefFailed(throwable)

  override def toSeq: Ref[Seq[Nothing]] = RefFailed(throwable)

  override def iterator: RefOpt[RefIterator[Nothing]] = RefOptFailed(throwable)

  override def knownReusable: Boolean = true

}

object RefEmpty extends RefManySync[Nothing] {

  override def toSeq: Ref[Seq[Nothing]] = RefItself(Seq.empty)

  override def map[B](func: Nothing => B): RefMany[B] = this

  override def foreach[U](func: Nothing => U): Unit = {}

  override def flatMapOne[B](func: Nothing => Ref[B]): RefMany[B] = this

  override def flatMapOpt[B](func: Nothing => RefOpt[B]): RefMany[B] = this

  override def flatMapMany[B](func: Nothing => RefMany[B]): RefMany[B] = this

  override def withFilter(func: Nothing => Boolean): RefMany[Nothing] = this

  override def take(n:Int): RefMany[Nothing] = this

  override def drop(n:Int): RefMany[Nothing] = this

  override def first: RefOpt[Nothing] = RefNone

  /**
    * A fold across this (possibly asynchronous) collection
    * initial will only be evaluated in the success case.
    */
  override def foldLeft[B](initial: => B)(each: (B, Nothing) => B): Ref[B] = RefItself(initial)

  /**
    * Recovers from failures producing the list -- for instance if this is a RefFailed, or a RefFutureRefMany that fails.
    * Note that it does not recover from individual elements within the list failing.
    */
  override def recoverManyWith[B >: Nothing](pf: PartialFunction[Throwable, RefMany[B]]): RefMany[B] = this

  /**
    * Called when the RefMany is "ready". This is equivalent to
    * fold(initial){ (_,_) => initial } but without calling the empty folder for each value
    */
  override def whenReady[B](f: RefMany[Nothing] => B): Ref[B] = RefItself(f(this))

  override def iterator: RefOpt[RefIterator[Nothing]] = RefNone

  override def knownReusable: Boolean = true
}
