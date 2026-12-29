package com.wbillingsley.handy

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.{Failure, Success, Try}

class ApprovalSuite extends RefFunSuite {

  /*
   * Set up some classes for this test suite.
   * In this case, we'll use classes that have typed Ids
   */
  
  case class User(id:UserId, name:String) extends HasId[UserId]
  case class UserId(id:Int) extends Id[User, Int]
  val users = Map(
    1 -> User(UserId(1), "Algernon"),
    2 -> User(UserId(2), "Bertie"),
    3 -> User(UserId(3), "Cedric"),
  )
  
  case class Apple(id:AppleId, name:String) extends HasId[AppleId]
  case class AppleId(id:Int) extends Id[Apple, Int]
  given getAppleId:GetsId[Apple, AppleId] = autoGetsId[Apple, AppleId]
  val apples = Map(
    1 -> Apple(AppleId(1), "Royal Gala"),
    2 -> Apple(AppleId(2), "Cox's Orange Pippin"),
    3 -> Apple(AppleId(3), "Bramley"),
    4 -> Apple(AppleId(4), "Pink Lady"),
    5 -> Apple(AppleId(5), "Granny Smith")
  )

  case class Orange(id:OrangeId, name:String) extends HasId[OrangeId]
  case class OrangeId(id:Int) extends Id[Orange, Int]
  given getOrangeId:GetsId[Orange, OrangeId] = autoGetsId[Orange, OrangeId]
  val oranges = Map(
    1 -> Orange(OrangeId(1), "Navel"),
    2 -> Orange(OrangeId(2), "Valencia")
  )


  /*
   * Set up some permissions.
   */

  /** Define a permission manually as a Case Class */
  case class CanEatOrange(id:OrangeId) extends Perm[User] {
    def resolve(using a:Approval[User]):Ref[Approved] = {
      for
        u <- a.who orFail Refused("Not logged in")
        even <- RefItself(u).requiring(_.id.id % 2 == 0, Refused("Odd users may not eat oranges").toRef)
      yield Approved("Even users may eat oranges")
    }
  }

  /** Define the same permission in "permission generator" style */
  val canEatOrange = Perm.onId[User, Orange, OrangeId] { (approval, rOrange) =>
    for
      u <- approval.who orFail Refused("Not logged in")
      even <- RefItself(u).requiring(_.id.id % 2 == 0, Refused("Odd users may not eat oranges").toRef)
    yield Approved("Even users may eat oranges")
  }

  /** Define a different permission using another permission generator */
  val canEatApple = Perm.onId[User, Apple, AppleId] { (approval, rApple) =>
    for
      u <- approval.who orFail Refused("Not logged in")
      a <- rApple.requiring(_.id.id % 2 != 0, Refused("Only odd apples may be eaten").toRef)
    yield Approved("Users may eat odd apples")
  }

  test("Synchronous approvals should succeed for permitted users") {
    given lookUpUser:EagerLookUpOne[UserId, User] = (uId) => RefOpt(users.get(uId.id)).require
    given a:Approval[User] = Approval(LazyId(UserId(2)).toRefOpt)

    assertEquals(a askOne CanEatOrange(OrangeId(1)), RefItself(Approved("Even users may eat oranges")))
  }

  test("Synchronous approvals should fail for non-permitted users") {
    given lookUpUser: EagerLookUpOne[UserId, User] = (uId) => RefOpt(users.get(uId.id)).require
    given a: Approval[User] = Approval(LazyId(UserId(1)).toRefOpt)

    assertEquals(a askOne CanEatOrange(OrangeId(1)), RefFailed(Refused("Odd users may not eat oranges")))
  }

  test("Synchronous approvals using permission generators should be considered equal if they have the same id and generator") {
    given lookUpUser: EagerLookUpOne[UserId, User] = (uId) => RefOpt(users.get(uId.id)).require
    given lookUpApple: EagerLookUpOne[AppleId, Apple] = (aId) => RefOpt(apples.get(aId.id)).require

    given a: Approval[User] = Approval(LazyId(UserId(1)).toRefOpt)

    // Check that the two permissions are equal. Note that we have not looked up the apple or resolved either permission.
    // We have to "for" inside the Refs, but it is synchronous in this case
    var checked = false
    for
      perm1 <- canEatApple(RefItself(apples(1)))
      perm2 <- canEatApple(LazyId(AppleId(1)))
    do {
      assertEquals(perm1, perm2)
      checked = true
    }

    assert(checked, "The equality check did not occur")
  }

  test("Synchronous approvals using permission generators should not be considered equal if they have different ids but the same generator") {
    given lookUpUser: EagerLookUpOne[UserId, User] = (uId) => RefOpt(users.get(uId.id)).require
    given lookUpApple: EagerLookUpOne[AppleId, Apple] = (aId) => RefOpt(apples.get(aId.id)).require

    given a: Approval[User] = Approval(LazyId(UserId(1)).toRefOpt)

    // Check that the two permissions are equal. Note that we have not looked up the apple or resolved either permission.
    // We have to "for" inside the Refs, but it is synchronous in this case
    var checked = false
    for
    perm1 <- canEatApple(RefItself(apples(1)))
    perm2 <- canEatApple(LazyId(AppleId(2)))
    do {
      assertNotEquals(perm1, perm2)
      checked = true
    }

    assert(checked, "The equality check did not occur")
  }

  test("Synchronous approvals using permission generators should not be considered equal if they have the same id but different generators") {
    given lookUpUser: EagerLookUpOne[UserId, User] = (uId) => RefOpt(users.get(uId.id)).require
    given lookUpApple: EagerLookUpOne[AppleId, Apple] = (aId) => RefOpt(apples.get(aId.id)).require
    given lookUpOrange: EagerLookUpOne[OrangeId, Orange] = (oId) => RefOpt(oranges.get(oId.id)).require

    given a: Approval[User] = Approval(LazyId(UserId(1)).toRefOpt)

    // Check that the two permissions are equal. Note that we have not looked up the apple or resolved either permission.
    var checked = false
    for
    perm1 <- canEatApple(RefItself(apples(1)))
    perm2 <- canEatOrange(LazyId(OrangeId(1)))
    do {
      assertNotEquals(perm1, perm2)
      checked = true
    }

    assert(checked, "The equality check did not occur")
  }


  /*
   * Asking for several permissions, and the remembered answers
   */

  given ExecutionContext = RefFuture.executionContext

  /** The outcome of a Ref, as a Future that succeeds either way */
  def outcome[T](r:Ref[T]):Future[Try[T]] = r.toFuture.transform(Success(_))

  /** A permission that counts how often it is worked out */
  class Counted(result: => Ref[Approved]) extends Perm[User] {
    var resolves = 0
    def resolve(using a:Approval[User]) = { resolves += 1; result }
  }

  def allow(msg:String = "yes") = Counted(RefItself(Approved(msg)))
  def deny(msg:String = "no") = Counted(RefFailed(Refused(msg)))

  def nobody = Approval[User](RefNone)

  test("ask stops at the first refusal") {
    val (d, al) = (deny(), allow())
    val a = nobody
    assertEquals(a.ask(RefItself(d), RefItself(al)), RefFailed(Refused("no")))
    assertEquals(al.resolves, 0)
    assertEquals(a.ask(RefItself(al), RefItself(d)), RefFailed(Refused("no")))
  }

  test("ask fails if a permission cannot be produced, even if a later one is approved") {
    val e = new Exception("could not look it up")
    assertEquals(nobody.ask(RefFailed(e), RefItself(allow())), RefFailed(e))
  }

  test("ask approves with the last approval, or with nothing to approve") {
    assertEquals(nobody.ask(RefItself(allow("a")), RefItself(allow("b"))), RefItself(Approved("b")))
    assertEquals(nobody.ask(), RefItself(Approved("Nothing to approve")))
  }

  test("askAny stops at the first approval") {
    val (d, al, later) = (deny(), allow(), allow("later"))
    assertEquals(nobody.askAny(RefItself(d), RefItself(al), RefItself(later)), RefItself(Approved("yes")))
    assertEquals(later.resolves, 0)
  }

  test("askAny gives each different reason if all are refused") {
    assertEquals(nobody.askAny(RefItself(deny("no 1")), RefItself(deny("no 2"))), RefFailed(Refused("no 1; no 2")))
    assertEquals(nobody.askAny(RefItself(deny("no 1")), RefItself(deny("no 1"))), RefFailed(Refused("no 1")))
    assertEquals(nobody.askAny(), RefFailed(Refused("Nothing to approve")))
  }

  test("askAny reports an error rather than a refusal, unless something is approved") {
    val e = new Exception("database unavailable")
    val broken = Counted(RefFailed(e))
    assertEquals(nobody.askAny(RefItself(deny()), RefItself(broken)), RefFailed(e))
    assertEquals(nobody.askAny(RefItself(broken), RefItself(allow())), RefItself(Approved("yes")))
  }

  test("asking a Ref[Approval] works without an import") {
    val ra:Ref[Approval[User]] = RefFuture(Future.successful(nobody))
    for
      b <- ra.askBoolean(deny())
      c <- ra.askBoolean(RefItself(allow()))
      d <- ra.ask(RefItself(allow("x")))
      e <- ra.askAny(RefItself(deny()), RefItself(allow("y")))
    yield assertEquals((b, c, d, e), (false, true, Approved("x"), Approved("y")))
  }

  test("Perm.allOf and Perm.anyOf combine permissions, and are remembered like any other") {
    val (d, al) = (deny(), allow())
    val a = nobody
    assertEquals(a.askOne(Perm.allOf(al, d)), RefFailed(Refused("no")))
    assertEquals(a.askOne(Perm.anyOf(d, al)), RefItself(Approved("yes")))
    assertEquals(Perm.anyOf(d, al), Perm.anyOf(d, al))
    a.askOne(Perm.anyOf(d, al))
    assertEquals((d.resolves, al.resolves), (1, 1))
  }

  test("Approvals and refusals are remembered") {
    val (d, al) = (deny(), allow())
    val a = nobody
    for _ <- 1 to 3 do { a.askOne(d); a.askOne(al) }
    assertEquals((d.resolves, al.resolves), (1, 1))
    assertEquals(a.askOne(d), RefFailed(Refused("no")))
    assertEquals(a.askOne(al), RefItself(Approved("yes")))
    assertEquals(a.get(al), Some(Approved("yes")))
  }

  test("Failures other than refusals are not remembered") {
    var calls = 0
    val flaky = Counted({ calls += 1; if calls == 1 then RefFailed(new Exception("timeout")) else RefItself(Approved("yes")) })
    val a = nobody
    assert(a.askOne(flaky).isInstanceOf[RefFailed])
    assertEquals(a.askOne(flaky), RefItself(Approved("yes")))
    assertEquals(flaky.resolves, 2)
  }

  test("Asks that overlap in time share one resolution") {
    val p = Promise[Approved]()
    val slow = Counted(RefFuture(p.future))
    val a = nobody
    val first = a.askOne(slow)
    val second = a.askOne(slow)
    val third = a.askBoolean(slow)
    assertEquals(slow.resolves, 1)
    p.success(Approved("eventually"))
    for
      f <- first
      s <- second
      t <- third
    yield
      assertEquals((f, s, t), (Approved("eventually"), Approved("eventually"), true))
      assertEquals(a.askOne(slow), RefItself(Approved("eventually")))
      assertEquals(slow.resolves, 1)
  }

  test("Overlapping asks all see a failure, and the next ask tries again") {
    val p = Promise[Approved]()
    var calls = 0
    val slow = Counted({ calls += 1; if calls == 1 then RefFuture(p.future) else RefItself(Approved("second time")) })
    val a = nobody
    val (first, second) = (a.askOne(slow), a.askOne(slow))
    val e = new Exception("timeout")
    p.failure(e)
    for
      f <- outcome(first)
      s <- outcome(second)
    yield
      assertEquals((f, s), (Failure(e), Failure(e)))
      assertEquals(a.askOne(slow), RefItself(Approved("second time")))
  }

  test("A rule that throws fails the ask instead of throwing") {
    val e = new Exception("boom")
    val throws = Perm.unique[User](_ => throw e)
    assertEquals(nobody.askOne(throws), RefFailed(e))
    assertEquals(nobody.askBoolean(throws), RefFailed(e))
  }

  test("askBoolean is false for a refusal, and a failure for anything else") {
    val e = new Exception("database unavailable")
    assertEquals(nobody.askBoolean(deny()), RefItself(false))
    assertEquals(nobody.askBoolean(allow()), RefItself(true))
    assertEquals(nobody.askBoolean(Counted(RefFailed(e))), RefFailed(e))
  }

  /*
   * Permission generators
   */

  val canReadApple = Perm.onId[User, Apple, AppleId] { (_, _) => RefItself(Approved("Anyone may read apples")) }
  val canDeleteApple = Perm.onId[User, Apple, AppleId] { (_, _) => RefFailed(Refused("Nobody may delete apples")) }

  test("Generators over the same type do not share answers") {
    given EagerLookUpOne[AppleId, Apple] = (aId) => RefOpt(apples.get(aId.id)).require
    val a = nobody
    for
      read <- canReadApple(AppleId(1))
      delete <- canDeleteApple(AppleId(1))
    do assertNotEquals[Perm[User], Perm[User]](read, delete)

    assertEquals(a.ask(canReadApple(AppleId(1))), RefItself(Approved("Anyone may read apples")))
    assertEquals(a.ask(canDeleteApple(AppleId(1))), RefFailed(Refused("Nobody may delete apples")))
  }

  test("A permission asked by id looks the item up only if it has to be worked out") {
    var lookUps = 0
    given EagerLookUpOne[AppleId, Apple] = (aId) => { lookUps += 1; RefOpt(apples.get(aId.id)).require }
    val a = Approval[User](RefSome(users(1)))

    for _ <- 1 to 3 do a.ask(canEatApple(AppleId(1)))
    assertEquals(a.ask(canEatApple(AppleId(1))), RefItself(Approved("Users may eat odd apples")))
    assertEquals(lookUps, 1)

    a.ask(canReadApple(AppleId(1)))
    assertEquals(lookUps, 1, "canReadApple does not use the apple")
  }

}
