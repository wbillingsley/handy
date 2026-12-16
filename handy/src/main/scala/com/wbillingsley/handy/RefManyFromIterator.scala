package com.wbillingsley.handy

import scala.annotation.tailrec
import scala.util.control.NonFatal

/**
 * A RefMany defined only by how to start iterating it. Each read calls `open` again, so it is exactly as re-readable as
 * whatever `open` reads.
 *
 * Its derivations transform the iterator position by position: nothing is read until the result is read. This is how
 * take and drop work on any RefMany, and it is a way to build a RefMany over a source that is not a collection.
 *
 * @param open starts a read, giving the first position (RefNone if there are no items)
 * @param knownReusable see RefMany.knownReusable: whether re-reading (calling open again) is known to be safe and cheap
 */
final class RefManyFromIterator[+T](open: () => RefOpt[RefIterator[T]], override val knownReusable:Boolean)
  extends RefMany[T] {

  override def iterator:RefOpt[RefIterator[T]] = try open() catch { case NonFatal(e) => RefOptFailed(e) }

  /** A RefMany whose reads start by reading this one, then transforming its first position */
  private def derived[B](keepsReusability:Boolean)(f: RefIterator[T] => RefOpt[RefIterator[B]]):RefMany[B] =
    RefManyFromIterator(() => iterator.flatMapOpt(f), keepsReusability && knownReusable)

  override def map[B](func: T => B):RefMany[B] =
    derived(true)(it => RefSome(RefIterators.Mapped(it, _.map(func))))

  override def withFilter(func: T => Boolean):RefMany[T] =
    derived(true)(it => RefSome(RefIterators.Mapped(it, _.withFilter(func))))

  override def flatMapOne[B](func: T => Ref[B]):RefMany[B] =
    derived(false)(it => RefSome(RefIterators.Mapped(it, _.flatMapOne(func))))

  override def flatMapOpt[B](func: T => RefOpt[B]):RefMany[B] =
    derived(false)(it => RefSome(RefIterators.Mapped(it, _.flatMapOpt(func))))

  override def flatMapMany[B](func: T => RefMany[B]):RefMany[B] =
    derived(false)(it => RefIterators.flatten(it, _.flatMapMany(func)))

  /** Recovers if starting a read fails; as for other RefManys, not from individual items failing */
  override def recoverManyWith[B >: T](pf: PartialFunction[Throwable, RefMany[B]]):RefMany[B] =
    RefManyFromIterator(() => iterator.recoverWith { case e if pf.isDefinedAt(e) => pf(e).iterator }, false)

  override def whenReady[B](f: RefMany[T] => B):Ref[B] = RefItself(f(this))

}

/**
 * Transformations of RefIterators, from which RefManyFromIterator's derivations, take and drop are built.
 */
private[handy] object RefIterators {

  /**
   * Applies f to each position's item. The result is memoised, so a function that does work (a lookup) is called once
   * per position, however many times the item is asked for.
   */
  final class Mapped[A, B](under:RefIterator[A], f: RefOpt[A] => RefOpt[B]) extends RefIterator[B] {
    override lazy val item:RefOpt[B] = f(under.item)
    override lazy val next:RefOpt[RefIterator[B]] = under.next.map(Mapped(_, f))
  }

  /**
   * The positions of the inner RefManys of successive outer positions, starting from `outer`. Empty inner RefManys
   * (whether known synchronously or only later) are skipped: an empty child is not the end of the stream.
   */
  @tailrec
  def flatten[A, B](outer:RefIterator[A], inner: RefOpt[A] => RefMany[B]):RefOpt[RefIterator[B]] =
    inner(outer.item).iterator match {
      case RefNone => outer.next match {
        // Synchronously empty: move on without growing the stack
        case RefSome(o) => flatten(o, inner)
        case RefNone => RefNone
        case failed:RefOptFailed => failed
        case asyncNext => asyncNext.flatMapOpt(flattenLater(_, inner))
      }
      case failed:RefOptFailed => failed
      case other => other.map(Flat(outer, _, inner)).orElse(outer.next.flatMapOpt(flattenLater(_, inner)))
    }

  /** Non-tail-recursive entry to flatten, for use once an asynchronous value arrives */
  private def flattenLater[A, B](outer:RefIterator[A], inner: RefOpt[A] => RefMany[B]):RefOpt[RefIterator[B]] =
    flatten(outer, inner)

  final class Flat[A, B](outer:RefIterator[A], current:RefIterator[B], inner: RefOpt[A] => RefMany[B])
    extends RefIterator[B] {
    override def item:RefOpt[B] = current.item
    override lazy val next:RefOpt[RefIterator[B]] =
      current.next.map(Flat(outer, _, inner)).orElse(outer.next.flatMapOpt(flattenLater(_, inner)))
  }

  /**
   * The first `remaining` items from this position. Empty slots are not counted. Once the last item is reached, it
   * does not ask the source for anything more.
   */
  final class Take[A](under:RefIterator[A], remaining:Int) extends RefIterator[A] {
    override lazy val item:RefOpt[A] = under.item

    override lazy val next:RefOpt[RefIterator[A]] =
      item.map(_ => remaining - 1).orElse(RefSome(remaining)).flatMapOpt { left =>
        if left <= 0 then RefNone else under.next.map(Take(_, left))
      }
  }

  /**
   * The position after skipping `n` items from this one (empty slots are not counted), or RefNone if there are no
   * more items. Dropped items are still read, and a dropped item that fails fails the result.
   */
  @tailrec
  def drop[A](it:RefIterator[A], n:Int):RefOpt[RefIterator[A]] =
    if n <= 0 then RefSome(it)
    else {
      val afterThis:Either[RefOpt[RefIterator[A]], Int] = it.item match {
        case RefSome(_) => Right(n - 1)
        case RefNone => Right(n)
        case failed:RefOptFailed => Left(failed)
        case asyncItem => Left(asyncItem.map(_ => n - 1).orElse(RefSome(n)).flatMapOpt(m => it.next.flatMapOpt(dropLater(_, m))))
      }
      afterThis match {
        case Left(result) => result
        case Right(m) => it.next match {
          case RefSome(nextIt) => drop(nextIt, m)
          case RefNone => RefNone
          case failed:RefOptFailed => failed
          case asyncNext => asyncNext.flatMapOpt(dropLater(_, m))
        }
      }
    }

  /** Non-tail-recursive entry to drop, for use once an asynchronous value arrives */
  private def dropLater[A](it:RefIterator[A], n:Int):RefOpt[RefIterator[A]] = drop(it, n)

}
