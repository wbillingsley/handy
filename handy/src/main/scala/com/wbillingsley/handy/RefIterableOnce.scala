package com.wbillingsley.handy

import java.util.concurrent.atomic.AtomicBoolean
import scala.annotation.tailrec
import scala.collection.View
import scala.language.{higherKinds, postfixOps}

/*
 * A note on reading these collections more than once:
 *
 * A RefMany is a thin layer over its source, and is exactly as re-readable as that source.
 *
 *   - Over an Iterable (a stored collection), it can be read any number of times. Derived RefManys (map, flatMap*,
 *     withFilter) are views: they hold the parent and the function, and each read goes back to the parent and applies
 *     the function again. Nothing is held in memory beyond the source.
 *
 *   - knownReusable additionally records how a RefMany was built: map and withFilter keep their parent's answer, but
 *     flatMapOne, flatMapOpt and flatMapMany are not known reusable, because a re-read calls their function again,
 *     which may redo asynchronous work or read a single-use source. See DerivationFlag.
 *
 *   - Over anything else (an Iterator, a cursor), it can be read once. A second read fails with
 *     RefManyConsumedException rather than silently giving no items. Deriving from it counts as reading it.
 *
 * Within one read, each RefIterator memoises its `next`, so a RefIterator is an immutable position in the stream.
 */

/**
 * Guards a source that may only be readable once. An Iterable can be read repeatedly; anything else only once.
 */
private[handy] final class ReadOnce[T](source:IterableOnce[T]) {

  private val read = AtomicBoolean(false)

  def reusable:Boolean = source.isInstanceOf[Iterable[?]]

  /** The source, to read. Throws RefManyConsumedException if it can only be read once and already has been. */
  def take():IterableOnce[T] = source match {
    case _:Iterable[?] => source
    case _ => if read.getAndSet(true) then throw RefManyConsumedException() else source
  }

  /** A derived source: a view (re-read on each traversal) over an Iterable, otherwise a one-shot iterator. */
  def derive[B](viewOp: View[T] => View[B], iteratorOp: Iterator[T] => Iterator[B]):IterableOnce[B] = source match {
    case it:Iterable[T] @unchecked => viewOp(it.view)
    case _ => iteratorOp(take().iterator)
  }

}

/**
 * Records, for a RefMany built by a derivation, that re-reading it is not known to be safe. The flag is set
 * immediately after construction, inside handy, before the RefMany is returned. A directly constructed RefMany is
 * unaffected (the flag stays clear), so its reusability depends only on its source.
 */
private[handy] trait DerivationFlag {
  @volatile private var notKnownReusable = false

  /** Marks this RefMany as not known to be reusable, and returns it */
  private[handy] def markNotKnownReusable():this.type = { notKnownReusable = true; this }

  /** False if a derivation has marked this RefMany as not known to be reusable */
  protected def constructionReusable:Boolean = !notKnownReusable
}

private[handy] object ReadOnce {
  /** Runs body, turning a second read of a single-use source into a failed result rather than a thrown exception. */
  inline def orFail[R](onConsumed: Throwable => R)(body: => R):R =
    try body catch { case e:RefManyConsumedException => onConsumed(e) }
}

import ReadOnce.orFail

/**
 * A reference to a collection of items.
 */
case class RefIterableOnce[T, C <: IterableOnce[T]](items: C) extends RefManySync[T] with DerivationFlag {

  private val source = ReadOnce[T](items)

  override def knownReusable:Boolean = source.reusable && constructionReusable

  /** A derivation that keeps this RefMany's reusability (map, withFilter: re-reading only re-applies a pure function) */
  private def inherit[R <: DerivationFlag](r:R):R = if knownReusable then r else r.markNotKnownReusable()

  override def first:RefOpt[T] = orFail(RefOptFailed(_)) { RefOpt(headOption) }

  def headOption:Option[T] = source.take().iterator.nextOption()

  override def map[B](f: T => B):RefManySync[B] = orFail(RefManyFailed(_)) {
    inherit(RefIterableOnce(source.derive(_.map(f), _.map(f))))
  }

  override def flatMapMany[B](f: T => RefMany[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(f), _.map(f)))
  }

  override def flatMapOpt[B](f: T => RefOpt[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefOpt(source.derive(_.map(f), _.map(f))).markNotKnownReusable()
  }

  override def flatMapOne[B](f: T => Ref[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRef(source.derive(_.map(f), _.map(f))).markNotKnownReusable()
  }

  override def foreach[U](f: T => U):Unit = { source.take().iterator.foreach(f) }

  override def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[B] = this

  override def withFilter(p: T => Boolean):RefMany[T] = orFail(RefManyFailed(_)) {
    inherit(RefIterableOnce(source.derive(_.filter(p), _.filter(p))))
  }

  override def foldLeft[B](initial: =>B)(each:(B, T) => B):Ref[B] = orFail(RefFailed(_)) {
    RefItself(source.take().iterator.foldLeft(initial)(each))
  }

  override def whenReady[B](block: RefMany[T] => B):Ref[B] = RefItself(block(this))

  override def toSeq:Ref[Seq[T]] = orFail(RefFailed(_)) { RefItself(source.take().iterator.toSeq) }

  class RIterator(it:Iterator[T], thisItem:T) extends RefIterator[T] {
    override def item: RefOpt[T] = RefSome(thisItem)
    override lazy val next: RefOpt[RefIterator[T]] = for item <- it.nextOption().toRefOpt yield RIterator(it, item)
  }

  override def iterator: RefOpt[RefIterator[T]] = orFail(RefOptFailed(_)) {
    val it = source.take().iterator
    for
      item <- it.nextOption().toRefOpt
    yield RIterator(it, item)
  }
}

case class RefIterableRef[T, C <: IterableOnce[Ref[T]]](refs: C) extends RefMany[T] with DerivationFlag {

  private val source = ReadOnce[Ref[T]](refs)

  /**
   * Built directly over stored Refs, re-reading revisits the same Ref objects, each of which holds its result. Built by
   * flatMapOne, re-reading calls the function again, creating new Refs (for instance, re-issuing lookups).
   */
  override def knownReusable:Boolean = source.reusable && constructionReusable

  /** A derivation that keeps this RefMany's reusability (map, withFilter: re-reading only re-applies a pure function) */
  private def inherit[R <: DerivationFlag](r:R):R = if knownReusable then r else r.markNotKnownReusable()

  override def first:RefOpt[T] = orFail(RefOptFailed(_)) {
    RefOpt(source.take().iterator.nextOption()).flatMapOne(identity)
  }

  override def map[B](f: T => B):RefMany[B] = orFail(RefManyFailed(_)) {
    inherit(RefIterableRef(source.derive(_.map(_.map(f)), _.map(_.map(f)))))
  }

  override def flatMapOne[B](f: T => Ref[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRef(source.derive(_.map(_.flatMapOne(f)), _.map(_.flatMapOne(f)))).markNotKnownReusable()
  }

  override def flatMapOpt[B](func: T => RefOpt[B]): RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefOpt(source.derive(_.map(_.flatMapOpt(func)), _.map(_.flatMapOpt(func)))).markNotKnownReusable()
  }

  override def flatMapMany[B](f: T => RefMany[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.flatMapMany(f)), _.map(_.flatMapMany(f))))
  }

  override def foreach[U](f: T => U):Unit = { source.take().iterator.foreach(_.foreach(f)) }

  override def withFilter(p: T => Boolean):RefMany[T] = orFail(RefManyFailed(_)) {
    val keep = (x:T) => if (p(x)) RefSome(x) else RefNone
    inherit(RefIterableRefOpt(source.derive(_.map(_.flatMapOpt(keep)), _.map(_.flatMapOpt(keep)))))
  }

  override def foldLeft[B](initial: =>B)(each:(B, T) => B):Ref[B] = orFail(RefFailed(_)) {
    source.take().iterator.foldLeft[Ref[B]](RefItself(initial)){(ar, br) =>
      for (a <- ar; ob <- br) yield each(a, ob)
    }
  }

  override def whenReady[B](block: RefMany[T] => B):Ref[B] = RefItself(block(this))

  override def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[T] = this


  class RIterator(it:Iterator[Ref[T]], thisItem:Ref[T]) extends RefIterator[T] {
    override def item: RefOpt[T] = thisItem.toRefOpt
    override lazy val next: RefOpt[RefIterator[T]] = for item <- it.nextOption().toRefOpt yield RIterator(it, item)
  }

  override def iterator: RefOpt[RefIterator[T]] = orFail(RefOptFailed(_)) {
    val it = source.take().iterator
    for
      item <- it.nextOption().toRefOpt
    yield RIterator(it, item)
  }

}

case class RefIterableRefOpt[T, C <: IterableOnce[RefOpt[T]]](refs: C) extends RefMany[T] with DerivationFlag {

  private val source = ReadOnce[RefOpt[T]](refs)

  /** As for RefIterableRef: reusable if built directly over stored RefOpts, but not if built by flatMapOne or flatMapOpt */
  override def knownReusable:Boolean = source.reusable && constructionReusable

  /** A derivation that keeps this RefMany's reusability (map, withFilter: re-reading only re-applies a pure function) */
  private def inherit[R <: DerivationFlag](r:R):R = if knownReusable then r else r.markNotKnownReusable()

  /** map, as in functors */
  override def map[B](func: T => B): RefMany[B] = orFail(RefManyFailed(_)) {
    inherit(RefIterableRefOpt(source.derive(_.map(_.map(func)), _.map(_.map(func)))))
  }

  override def foreach[U](func: T => U): Unit = source.take().iterator.foreach(_.foreach { t => func(t); () })

  override def flatMapOne[B](func: T => Ref[B]): RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefOpt(source.derive(_.map(_.flatMapOne(func)), _.map(_.flatMapOne(func)))).markNotKnownReusable()
  }

  override def flatMapOpt[B](func: T => RefOpt[B]): RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefOpt(source.derive(_.map(_.flatMapOpt(func)), _.map(_.flatMapOpt(func)))).markNotKnownReusable()
  }

  override def flatMapMany[B](func: T => RefMany[B]): RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.flatMapMany(func)), _.map(_.flatMapMany(func))))
  }

  override def withFilter(func: T => Boolean): RefMany[T] = orFail(RefManyFailed(_)) {
    inherit(RefIterableRefOpt(source.derive(_.map(_.withFilter(func)), _.map(_.withFilter(func)))))
  }

  /** TODO: this consumes the whole stream */
  override def first: RefOpt[T] = orFail(RefOptFailed(_)) {
    source.take().iterator.foldLeft[RefOpt[T]](RefNone) { (opt, ro) => opt orElse ro }
  }

  /**
    * A fold across this (possibly asynchronous) collection
    * initial will only be evaluated in the success case.
    */
  override def foldLeft[B](initial: => B)(each: (B, T) => B): Ref[B] = orFail(RefFailed(_)) {
    source.take().iterator.foldLeft[Ref[B]](RefItself(initial)) { (soFar, ro) =>
      soFar.flatMapOne { b =>
        ro.map({ t =>
          each(b, t)
        }) orElse RefItself(b)
      }
    }
  }

  /**
    * Recovers from failures producing the list -- for instance if this is a RefFailed, or a RefFutureRefMany that fails.
    * Note that it does not recover from individual elements within the list failing.
    */
  override def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]): RefMany[B] = this

  /**
    * Called when the RefMany is "ready". This is equivalent to
    * fold(initial){ (_,_) => initial } but without calling the empty folder for each value
    */
  override def whenReady[B](f: RefMany[T] => B): Ref[B] = RefItself(f(this))


  class RIterator(inner:Iterator[RefOpt[T]]) extends RefIterator[T] {
    private val no = inner.nextOption()
    override def item: RefOpt[T] = no.toRefOpt.flatMapOpt(identity)
    override lazy val next: RefOpt[RefIterator[T]] = (no.map(_ => new RIterator(inner))).toRefOpt
  }

  override def iterator: RefOpt[RefIterator[T]] = orFail(RefOptFailed(_)) {
    RefSome(new RIterator(source.take().iterator))
  }
}

case class RefIterableRefMany[T, C <: IterableOnce[RefMany[T]]](refs: C) extends RefMany[T] {

  private val source = ReadOnce[RefMany[T]](refs)

  // knownReusable is left as false: whether the inner RefManys can be re-read is not known without reading them

  def first:RefOpt[T] = orFail(RefOptFailed(_)) {
    source.take().iterator.foldLeft[RefOpt[T]](RefNone) { (opt, rm) => opt orElse rm.first }
  }

  def map[B](f: T => B):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.map(f)), _.map(_.map(f))))
  }

  def flatMapOne[B](f: T => Ref[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.flatMapOne(f)), _.map(_.flatMapOne(f))))
  }

  override def flatMapOpt[B](func: T => RefOpt[B]): RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.flatMapOpt(func)), _.map(_.flatMapOpt(func))))
  }

  def flatMapMany[B](f: T => RefMany[B]):RefMany[B] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_.flatMapMany(f)), _.map(_.flatMapMany(f))))
  }

  def foreach[U](f: T => U):Unit = { source.take().iterator.foreach(_.foreach(f)) }

  def withFilter(p: T => Boolean):RefMany[T] = orFail(RefManyFailed(_)) {
    RefIterableRefMany(source.derive(_.map(_ withFilter p), _.map(_ withFilter p)))
  }

  override def foldLeft[B](initial: =>B)(each:(B, T) => B):Ref[B] = orFail(RefFailed(_)) {
    source.take().iterator.foldLeft[Ref[B]](RefItself(initial)){(ar, refMany) =>
      ar.flatMapOne(a => refMany.foldLeft(a)(each))
    }
  }

  def whenReady[B](block: RefMany[T] => B):Ref[B] = RefItself(block(this))

  def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[B] = this

  /**
    * Finds the first non-empty inner RefMany and returns an iterator positioned at its first element.
    * Empty inner RefManys are skipped: an empty child is not the end of the stream.
    */
  @tailrec
  private def advance(rms:Iterator[RefMany[T]]):RefOpt[RefIterator[T]] = rms.nextOption() match {
    case None => RefNone
    case Some(rm) => rm.iterator match {
      // Synchronously empty: skip it without growing the stack
      case RefNone => advance(rms)
      case other => other.map(del => RIterator(rms, del)).orElse(advanceLater(rms))
    }
  }

  /** Non-tail-recursive entry to advance, for use after an asynchronous inner iterator turns out to be empty */
  private def advanceLater(rms:Iterator[RefMany[T]]):RefOpt[RefIterator[T]] = advance(rms)

  class RIterator(rms:Iterator[RefMany[T]], delegate:RefIterator[T]) extends RefIterator[T] {
    override def item: RefOpt[T] = delegate.item

    override lazy val next: RefOpt[RefIterator[T]] =
      delegate.next.map(nextDel => RIterator(rms, nextDel)).orElse(advance(rms))
  }

  override def iterator: RefOpt[RefIterator[T]] = orFail(RefOptFailed(_)) { advance(source.take().iterator) }
}
