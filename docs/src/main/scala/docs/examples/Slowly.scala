package docs.examples

import com.wbillingsley.handy.*

import scala.concurrent.Promise
import scala.scalajs.js.timers.setTimeout

/** Pretends to be a database: gives the answer after a delay */
def slowly[T](ms:Double)(answer: => T):Ref[T] = {
  val p = Promise[T]()
  setTimeout(ms) { p.success(answer) }
  RefFuture(p.future)(using RefFuture.executionContext)
}
