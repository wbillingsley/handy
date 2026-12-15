package com.wbillingsley.handy

import com.wbillingsley.handy.Trampolines._

import scala.annotation.tailrec
import scala.concurrent.{ExecutionContext, Future}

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
    *
    * @param ec An execution context to use if it goes async.
    */
  def process[A, B](start:B)(iterator:RefIterator[A], processor:RefConsumer[A, B])(using ec:ExecutionContext):Ref[B] = {

    @tailrec
    def loop(res:B, current:RefIterator[A], proc:RefConsumer[A, B]):Ref[B] = {
      proc.process(res, current.item) match {
        case RefItself((outcome, Some(nextProc))) =>
          current.next match {
            case RefSome(nextIt) => loop(outcome, nextIt, nextProc)
            case RefNone => RefItself(outcome)
            case RefOptFailed(x) => RefFailed(x)
            case asyncNext => continueFrom(outcome, asyncNext, nextProc)
          }
        case RefItself((outcome, None)) => RefItself(outcome)
        case RefFailed(x) => RefFailed(x)
        case asyncStep =>
          // The current item has been (or is being) processed. Never hand `current` back to be processed again:
          // continue from its `next`.
          asyncStep.flatMapOne {
            case (outcome, Some(nextProc)) => continueFrom(outcome, current.next, nextProc)
            case (outcome, None) => RefItself(outcome)
          }
      }
    }

    loop(start, iterator, processor)
  }

  /**
    * Continues processing from a (possibly asynchronous) next position. Hops through a Future on `ec` before
    * resuming, which acts as a trampoline: the stack is unwound between asynchronous steps.
    */
  private def continueFrom[A, B](res:B, next:RefOpt[RefIterator[A]], proc:RefConsumer[A, B])
                                (using ec:ExecutionContext):Ref[B] = {
    RefFuture(Future.unit).flatMapOne { _ =>
      next.option.flatMapOne {
        case Some(nextIt) => process(res)(nextIt, proc)
        case None => RefItself(res)
      }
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

  def foldLeft[T, R](rm:RefMany[T])(start:R)(f: (R, T) => R)(using ec:ExecutionContext):Ref[R] = rm.iterator.flatMap({ it =>
    val consumer = new RefConsumer[T, R] {
      private val continue:Option[RefConsumer[T, R]] = Some(this)

      // Stateless: the accumulated value is passed in as b, so the consumer is safe to reuse and to call concurrently
      override def process(b: R, a: RefOpt[T]): Ref[(R, Option[RefConsumer[T, R]])] =
        a.map(aa => (f(b, aa), continue)).orElse((b, continue).itself)
    }

    RefIterator.process(start)(it, consumer)
  }) orElse start.itself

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
