package com.wbillingsley.handy

import com.wbillingsley.handy.Trampolines._

import scala.annotation.tailrec
import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

/**
  * A possibly-asynchronous immutable iterator across a RefMany[T].
  * 
  * Note the similarity to a List. `item` is analagous to `head`, except that it is permitted to be absent (or to fail).
  * `next` is analagous to tail
  *
  * @tparam T
  */
trait RefIterator[+T] {

  /**
    * The item pointed to.
    * To allow for some implementations to iterate across empty elements, and for some implementations to return the
    * iterator immediately but the item asynchronously, this is a RefOpt.
     * @return
    */
  def item:RefOpt[T]

  /**
    * The next item. Possibly asynchronous, and it's possible we've come to the end of the stream (in which case there
    * would be none)
    * @return
    */
  def next:RefOpt[RefIterator[T]]

  /**
    * Releases whatever this read holds (a database cursor, say). It applies to the whole read, not just this position,
    * so closing any position closes them all, and it must be safe to call more than once.
    *
    * Whoever drives the iteration calls it when they stop, however they stop: RefIterator.process does, so every
    * read built on it (foldLeft, first, foreach, toSeq, take...) does too. A source should also release itself when
    * it reaches its end. Code that walks an iterator by hand, and stops before the end, must call it.
    *
    * Wrappers pass it on to the iterator they wrap. The default does nothing, for sources that hold nothing.
    */
  def close():Unit = ()

}

object RefIterator {

  import scala.annotation.tailrec

  /**
    * Feeds the items of an iterator to a consumer, starting from the state `start`.
    *
    * While the items, the consumer's results, and the iterator's `next` are all synchronously available, this runs as
    * a loop (so it does not grow the stack). As soon as any of them is asynchronous, it continues once that value
    * arrives, hopping onto `ec` first so that long asynchronous chains do not grow the stack either.
    *
    * Each item is given to the consumer exactly once, and each step uses the consumer returned by the previous step.
    * An exception thrown by the consumer (or by the iterator) becomes a failed result rather than being thrown.
    *
    * When it stops, for whatever reason (the end of the stream, the consumer stopping early, or a failure), it closes
    * the last position it reached, so it takes ownership of the iterator it is given. A failure to close fails a
    * successful result, or is added to a failed one as a suppressed exception.
    *
    * @param ec An execution context to use if it goes async.
    */
  def process[A, B](start:B)(iterator:RefIterator[A], processor:RefConsumer[A, B])(using ec:ExecutionContext):Ref[B] = {

    @tailrec
    def loop(res:B, current:RefIterator[A], proc:RefConsumer[A, B]):Ref[B] = {
      val step = try proc.process(res, current.item) catch { case NonFatal(e) => RefFailed(e) }
      step match {
        case RefItself((outcome, Some(nextProc))) =>
          nextOf(current) match {
            case RefSome(nextIt) => loop(outcome, nextIt, nextProc)
            case RefNone => closing(current, Success(outcome))
            case RefOptFailed(x) => closing(current, Failure(x))
            case asyncNext => continueFrom(outcome, current, asyncNext, nextProc)
          }
        case RefItself((outcome, None)) => closing(current, Success(outcome))
        case RefFailed(x) => closing(current, Failure(x))
        case asyncStep =>
          // The current item has been (or is being) processed. Never hand `current` back to be processed again:
          // continue from its `next`.
          RefFuture(asyncStep.toFuture.transformWith {
            case Success((outcome, Some(nextProc))) => continueFrom(outcome, current, nextOf(current), nextProc).toFuture
            case Success((outcome, None)) => closing(current, Success(outcome)).toFuture
            case Failure(x) => closing(current, Failure(x)).toFuture
          })
      }
    }

    loop(start, iterator, processor)
  }

  /** The next position, with an exception thrown while finding it turned into a failure */
  private def nextOf[A](it:RefIterator[A]):RefOpt[RefIterator[A]] =
    try it.next catch { case NonFatal(e) => RefOptFailed(e) }

  /**
    * Continues processing from a (possibly asynchronous) next position. The continuation is scheduled on `ec`, which
    * acts as a trampoline: the stack is unwound between asynchronous steps.
    */
  private def continueFrom[A, B](res:B, current:RefIterator[A], next:RefOpt[RefIterator[A]], proc:RefConsumer[A, B])
                                (using ec:ExecutionContext):Ref[B] = {
    RefFuture(next.toFutureOpt.transformWith {
      case Success(Some(nextIt)) => process(res)(nextIt, proc).toFuture
      case Success(None) => closing(current, Success(res)).toFuture
      case Failure(x) => closing(current, Failure(x)).toFuture
    })
  }

  /** Closes the iterator, then gives the result. A failure to close fails a success, or is suppressed in a failure. */
  private def closing[B](it:RefIterator[?], result:Try[B]):Ref[B] = {
    val closed = try { it.close(); result } catch {
      case NonFatal(e) => result match {
        case Failure(x) => if x ne e then x.addSuppressed(e); result
        case Success(_) => Failure(e)
      }
    }
    closed match {
      case Success(b) => RefItself(b)
      case Failure(x) => RefFailed(x)
    }
  }

}

/**
  * Consumes a RefIterator[T].
  * @tparam T
  */
trait RefConsumer[-T, R] {

  def process(b: R, a: RefOpt[T]): Ref[(R, Option[RefConsumer[T, R]])]

}

object RefConsumer {

  /** A consumer that folds across the items, skipping empty slots. Stateless, so safe to reuse. */
  def folding[T, R](f: (R, T) => R):RefConsumer[T, R] = new RefConsumer[T, R] {
    private val continue:Option[RefConsumer[T, R]] = Some(this)

    override def process(b: R, a: RefOpt[T]): Ref[(R, Option[RefConsumer[T, R]])] =
      a.map(aa => (f(b, aa), continue)).orElse((b, continue).itself)
  }

  /** A consumer that stops at the first item (skipping empty slots) */
  def firstItem[T]:RefConsumer[T, Option[T]] = new RefConsumer[T, Option[T]] {
    private val continue:Option[RefConsumer[T, Option[T]]] = Some(this)

    override def process(b: Option[T], a: RefOpt[T]): Ref[(Option[T], Option[RefConsumer[T, Option[T]]])] =
      a.map(aa => (Option(aa), Option.empty[RefConsumer[T, Option[T]]])).orElse((b, continue).itself)
  }

  def foldLeft[T, R](rm:RefMany[T])(start:R)(f: (R, T) => R)(using ec:ExecutionContext):Ref[R] =
    rm.iterator.option.flatMapOne {
      case Some(it) => RefIterator.process(start)(it, folding(f))
      case None => RefItself(start)
    }

}

/*
enum Iteratee[T, R] {
  case Done(item: R) extends Iteratee[T, R]
  case Continue(item: R, f: RefOpt[T] => Ref[Iteratee[T, R]]) extends Iteratee[T, R]
}

object Iteratee {
  object EOF
  type Input[T] = RefOpt[T] | EOF.type
}
*/
