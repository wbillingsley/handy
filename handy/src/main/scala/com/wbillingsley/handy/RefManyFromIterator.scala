package com.wbillingsley.handy

import java.util.concurrent.atomic.AtomicBoolean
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
   * Runs `ended` if the result turns out not to be a value: RefNone (the end) or a failure. Used to close an
   * iterator (or release a resource) when there is no next position to hand over to. As in RefIterator.process, if
   * `ended` throws, that fails a successful end, or is added to a failure as a suppressed exception.
   */
  def onEnd[T](result:RefOpt[T])(ended: => Unit):RefOpt[T] = result match {
    case RefSome(_) => result
    case RefNone => try { ended; result } catch { case NonFatal(e) => RefOptFailed(e) }
    case failed:RefOptFailed =>
      try ended catch { case NonFatal(e) => if e ne failed.t then failed.t.addSuppressed(e) }
      failed
    case async =>
      async.option.flatMapOpt {
        case Some(v) => RefSome(v)
        case None => onEnd(RefNone)(ended)
      }.recoverWith { case e => onEnd(RefOptFailed(e))(ended) }
  }

  /** The next position from `from`, closing `from` if there is none (the end, or a failure) */
  def handOver[T](from:RefIterator[?], next:RefOpt[RefIterator[T]]):RefOpt[RefIterator[T]] =
    onEnd(next)(from.close())

  /**
   * Applies f to each position's item. The result is memoised, so a function that does work (a lookup) is called once
   * per position, however many times the item is asked for.
   */
  final class Mapped[A, B](under:RefIterator[A], f: RefOpt[A] => RefOpt[B]) extends RefIterator[B] {
    override lazy val item:RefOpt[B] = f(under.item)
    override lazy val next:RefOpt[RefIterator[B]] = under.next.map(Mapped(_, f))
    override def close():Unit = under.close()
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
        case RefNone => outer.close(); RefNone
        case failed:RefOptFailed => outer.close(); failed
        case asyncNext => handOver(outer, asyncNext).flatMapOpt(flattenLater(_, inner))
      }
      case failed:RefOptFailed => outer.close(); failed
      case other =>
        onEnd(other.map(Flat(outer, _, inner)).orElse(handOver(outer, outer.next).flatMapOpt(flattenLater(_, inner))))(outer.close())
    }

  /** Non-tail-recursive entry to flatten, for use once an asynchronous value arrives */
  private def flattenLater[A, B](outer:RefIterator[A], inner: RefOpt[A] => RefMany[B]):RefOpt[RefIterator[B]] =
    flatten(outer, inner)

  final class Flat[A, B](outer:RefIterator[A], current:RefIterator[B], inner: RefOpt[A] => RefMany[B])
    extends RefIterator[B] {
    override def item:RefOpt[B] = current.item
    override lazy val next:RefOpt[RefIterator[B]] =
      handOver(current, current.next).map(Flat(outer, _, inner))
        .orElse(handOver(outer, outer.next).flatMapOpt(flattenLater(_, inner)))
    override def close():Unit = { current.close(); outer.close() }
  }

  /**
   * The first `remaining` items from this position. Empty slots are not counted. Once the last item is reached, it
   * does not ask the source for anything more.
   */
  final class Take[A](under:RefIterator[A], remaining:Int) extends RefIterator[A] {
    override lazy val item:RefOpt[A] = under.item

    override lazy val next:RefOpt[RefIterator[A]] =
      item.map(_ => remaining - 1).orElse(RefSome(remaining)).flatMapOpt { left =>
        // Done: release the source now, rather than leaving it to whoever is reading
        if left <= 0 then { under.close(); RefNone } else under.next.map(Take(_, left))
      }

    override def close():Unit = under.close()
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
        case failed:RefOptFailed => it.close(); Left(failed)
        case asyncItem => Left(
          onEnd(asyncItem.map(_ => n - 1).orElse(RefSome(n)))(it.close())
            .flatMapOpt(m => handOver(it, it.next).flatMapOpt(dropLater(_, m)))
        )
      }
      afterThis match {
        case Left(result) => result
        case Right(m) => it.next match {
          case RefSome(nextIt) => drop(nextIt, m)
          case RefNone => it.close(); RefNone
          case failed:RefOptFailed => it.close(); failed
          case asyncNext => handOver(it, asyncNext).flatMapOpt(dropLater(_, m))
        }
      }
    }

  /** Non-tail-recursive entry to drop, for use once an asynchronous value arrives */
  private def dropLater[A](it:RefIterator[A], n:Int):RefOpt[RefIterator[A]] = drop(it, n)

  /** One open resource, shared by the positions of one read. Released at most once. */
  private final class Resource[R, T](r:R, read: R => RefOpt[T], release: R => Unit) {
    private val released = AtomicBoolean(false)

    def close():Unit = if released.compareAndSet(false, true) then release(r)

    /** The next position, releasing the resource if there is none (the end, or a failure) */
    def pull():RefOpt[RefIterator[T]] = {
      val got =
        if released.get then RefOptFailed(IllegalStateException("This resource has been closed"))
        else try read(r) catch { case NonFatal(e) => RefOptFailed(e) }
      onEnd(got.map(ResourcePosition(this, _)))(close())
    }
  }

  private final class ResourcePosition[R, T](resource:Resource[R, T], value:T) extends RefIterator[T] {
    override def item:RefOpt[T] = RefSome(value)
    override lazy val next:RefOpt[RefIterator[T]] = resource.pull()
    override def close():Unit = resource.close()
  }

  /** Starts a read of a resource: opens it, and gives the first position */
  def openResource[R, T](open: => Ref[R], read: R => RefOpt[T], release: R => Unit):RefOpt[RefIterator[T]] =
    open.flatMapOpt(r => Resource(r, read, release).pull())

}
