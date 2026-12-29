package com.wbillingsley.handy

import java.util.concurrent.ConcurrentHashMap
import scala.concurrent.Promise
import scala.util.{Failure, Success}
import scala.util.control.{NoStackTrace, NonFatal}

/**
 * A wallet of permissions for one user, `who`.
 *
 * An Approval remembers its answer to every permission it is asked, so a rule that is reached several ways (for
 * instance, every task in a course asking whether the user may view the course) is worked out once. Permissions that
 * are equal share an answer. The answer is remembered as soon as the work starts, so asks that overlap in time share
 * it too. Approvals and refusals are remembered. Other failures, such as a database being unavailable, are not: the
 * next ask tries again.
 *
 * The remembered answers are a snapshot. Nothing invalidates them, so if the facts a rule depends on may have changed
 * (the user's roles, or the time, for a rule about deadlines), ask a new Approval, or use askAfresh.
 *
 * A rule must not depend on itself. If it does, asking it never completes.
 *
 * Approvals also have a LookUpCache, which rules can use to avoid fetching the same item more than once.
 */
class Approval[U](
    val who: RefOpt[U]
) {

  private val answers = new ConcurrentHashMap[Perm[U], Ref[Approved]]()

  val cache:LookUpCache = new LookUpCache

  /** The remembered approval for a permission, if it has been asked and approved */
  def get(permission:Perm[U]):Option[Approved] = answers.get(permission) match {
    case RefItself(approved) => Some(approved)
    case _ => None
  }

  /** Remembers an approval for a permission, as if it had been asked */
  def add(permission:Perm[U], approved:Approved):Approved = {
    answers.put(permission, RefItself(approved))
    approved
  }

  /** Works out a permission without consulting or changing the remembered answers. */
  def askAfresh(permission:Perm[U]):Ref[Approved] =
    try permission.resolve(using this) catch { case NonFatal(e) => RefFailed(e) }

  /** Asks for a permission, using the remembered answer if there is one. */
  def askOne(permission:Perm[U]):Ref[Approved] = {
    val known = answers.get(permission)
    if known != null then known else {
      given scala.concurrent.ExecutionContext = RefFuture.executionContext
      val promise = Promise[Approved]()
      val pending = RefFuture(promise.future)
      val raced = answers.putIfAbsent(permission, pending)
      if raced != null then raced else {
        val result = askAfresh(permission)

        def settle(outcome:scala.util.Try[Approved]):Unit = {
          outcome match {
            case Success(a) => answers.replace(permission, pending, RefItself(a))
            case Failure(r:Refused) => answers.replace(permission, pending, RefFailed(r))
            case Failure(_) => answers.remove(permission, pending)
          }
          promise.complete(outcome)
        }

        result match {
          case RefItself(a) => settle(Success(a))
          case RefFailed(e) => settle(Failure(e))
          case _ => result.toFuture.onComplete(settle)
        }
        result
      }
    }
  }

  /**
   * Asks for every permission, in order, stopping at the first that is not approved. Approves with the last
   * permission's approval, or "Nothing to approve" if there are none.
   */
  def ask(rps: Ref[Perm[U]]*):Ref[Approved] = {
    rps.foldLeft[Ref[Approved]](Approved("Nothing to approve").itself) { (soFar, rp) =>
      for {
        _ <- soFar
        p <- rp
        approved <- askOne(p)
      } yield approved
    }
  }

  /**
   * Asks for each permission, in order, until one is approved. If none is, fails with the first failure that was
   * not a refusal (so that, for instance, a database being unavailable is not reported as a refusal), or otherwise
   * with a Refused that gives each different reason.
   */
  def askAny(rps: Ref[Perm[U]]*):Ref[Approved] = {
    def loop(remaining:List[Ref[Perm[U]]], refusals:List[Refused], error:Option[Throwable]):Ref[Approved] = remaining match {
      case Nil => error match {
        case Some(e) => RefFailed(e)
        case None if refusals.isEmpty => RefFailed(Refused("Nothing to approve"))
        case None => RefFailed(Refused(refusals.reverse.map(_.msg).distinct.mkString("; ")))
      }
      case rp :: rest =>
        rp.flatMap((p:Perm[U]) => askOne(p)).recoverWith {
          case r:Refused => loop(rest, r :: refusals, error)
          case NonFatal(e) => loop(rest, refusals, error.orElse(Some(e)))
        }
    }

    loop(rps.toList, Nil, None)
  }

  /** Whether a permission is approved. A refusal is false; any other failure remains a failure. */
  def askBoolean(permission: Perm[U]):Ref[Boolean] = {
    askOne(permission).map(_ => true).recoverWith { case _:Refused => false.itself }
  }

  /** Whether a permission is approved. A refusal is false; any other failure remains a failure. */
  def askBoolean(refPerm: Ref[Perm[U]]):Ref[Boolean] = refPerm.flatMap((p:Perm[U]) => askBoolean(p))

}

/** A permission was not approved. */
case class Refused(msg: String) extends Exception(msg) with NoStackTrace {
  def toRef = RefFailed(this)
}

/**
  * A value indicating that something has been approved.
  *
  * The message is useful for debugging, as it can indicate what gave the approval.
  */
case class Approved(msg: String = "Approved")

/**
 * A permission that can be approved or denied
 * @tparam U the user class that this is approved for
 */
trait Perm[U] {
  def resolve(using prior: Approval[U]):Ref[Approved]

  def resolveTask(using prior: Approval[U]):Task[Approved] = Task.prepare(resolve)
}

object Perm {

  /**
   * Creates a unique permission object
   */
  def unique[U](block: (Approval[U]) => Ref[Approved]):Perm[U] = new Perm[U] {
    def resolve(using prior: Approval[U]) = block(prior)
  }

  /** Approved if every permission is approved. See Approval.ask. */
  case class AllOf[U](perms: Seq[Perm[U]]) extends Perm[U] {
    def resolve(using prior: Approval[U]) = prior.ask(perms.map(RefItself(_))*)
  }

  /** Approved if any of the permissions is approved. See Approval.askAny. */
  case class AnyOf[U](perms: Seq[Perm[U]]) extends Perm[U] {
    def resolve(using prior: Approval[U]) = prior.askAny(perms.map(RefItself(_))*)
  }

  def allOf[U](perms: Perm[U]*):Perm[U] = AllOf(perms)

  def anyOf[U](perms: Perm[U]*):Perm[U] = AnyOf(perms)

  /**
   * Allows permissions that will cache approvals according to an item's id. For example
   *
   * <pre>{
   *   val createPage = Perm.cacheOnId[User, Page] { case (prior, refPage) =>
   *     ...
   *   }
   *
   *   approval ask createPage(page1.itself)
   *
   *   // This would find the remembered approval
   *   approval ask createPage(LazyId(1).of[Page])
   * }</pre>
   *
   */
  def onId[U, T, K <: Id[T, _]](block: (Approval[U], Ref[T]) => Ref[Approved])(using g:GetsId[T, K]) = {
    PermissionGenerator(block)(using g)
  }

  /**
   * Allows Perm[U,T].onId {  } notation with an inferred key type
   */
  def of[U,T] = new Typed[U,T]
  def apply[U,T] = of[U,T]
  class Typed[U,T] {
    def onId[K <: Id[T, _]](block: (Approval[U], Ref[T]) => Ref[Approved])(using g:GetsId[T, K]) = Perm.onId[U,T,K](block)(using g)
  }


  class PermissionGenerator[U, T, K <: Id[T, _]](resolve: (Approval[U], Ref[T]) => Ref[Approved])(using g:GetsId[T, K]) {

    import Id._

    /**
     * Two generated permissions are considered the same if they came from the same generator and have the same ID.
     * This case class provides an easy way to ensure that.
     */
    case class InnerEquality[K](id:K)

    class POI(id:K, r:Ref[T]) extends Perm[U] {
      val eq = InnerEquality(id)

      override def equals(o:Any) = o match {
        case p:PermissionGenerator.this.POI => eq == p.eq
        case _ => false
      }

      override def hashCode = eq.hashCode

      def resolve(using prior: Approval[U]): Ref[Approved] = PermissionGenerator.this.resolve(prior, r)
    }

    def apply(r:Ref[T]):Ref[Perm[U]] = for { k <- r.refId(using g).require } yield new POI(k, r)

    /** The item is only looked up if the permission has to be worked out, not if its answer is remembered. */
    def apply(id:K)(using lu:EagerLookUpOne[K, T]):Ref[Perm[U]] = POI(id, LazyId(id)(using lu)).itself

    def apply(oid:Option[K])(using lu:EagerLookUpOne[K, T]):RefOpt[Perm[U]] = {
      RefOpt(oid).flatMap((x) => apply(x))
    }
  }

}


object Approval {

  /** Asking a Ref[Approval], once it is ready. */
  extension [U](ra: Ref[Approval[U]]) {

    def askOne(permission: Perm[U]):Ref[Approved] = ra.flatMap((a:Approval[U]) => a.askOne(permission))

    def ask(rps: Ref[Perm[U]]*):Ref[Approved] = ra.flatMap((a:Approval[U]) => a.ask(rps*))

    def askAny(rps: Ref[Perm[U]]*):Ref[Approved] = ra.flatMap((a:Approval[U]) => a.askAny(rps*))

    def askBoolean(permission: Perm[U]):Ref[Boolean] = ra.flatMap((a:Approval[U]) => a.askBoolean(permission))

    def askBoolean(refPerm: Ref[Perm[U]]):Ref[Boolean] = ra.flatMap((a:Approval[U]) => a.askBoolean(refPerm))
  }

}
