package docs.examples

import com.wbillingsley.handy.*
import com.wbillingsley.handy.refOps

case class UserId(id:String) extends Id[User, String]
case class User(id:UserId, name:String, staff:Boolean) extends HasId[UserId]

case class EssayId(id:String) extends Id[Essay, String]
case class Essay(id:EssayId, title:String, author:UserId, open:Boolean) extends HasId[EssayId]

given GetsId[Essay, EssayId] = autoGetsId[Essay, EssayId]

val essays = Seq(
  Essay(EssayId("e1"), "Alice's essay", UserId("alice"), open = true),
  Essay(EssayId("e2"), "Bob's essay", UserId("bob"), open = true),
  Essay(EssayId("e3"), "Alice's late essay", UserId("alice"), open = false),
)

// Counts how often an essay is fetched, to show the Approval saving work
var essayLookUps = 0
given EagerLookUpOne[EssayId, Essay] = id => { essayLookUps += 1; slowly(200)(essays.find(_.id == id).get) }

def loggedIn(prior:Approval[User]):Ref[User] = prior.who orFail Refused("You are not logged in")

def approveIf(ok:Boolean, yes:String, no:String):Ref[Approved] =
  if ok then RefItself(Approved(yes)) else RefFailed(Refused(no))

val IsStaff = Perm.unique[User] { prior =>
  for
    u <- loggedIn(prior)
    a <- approveIf(u.staff, s"${u.name} is staff", s"${u.name} is not staff")
  yield a
}

val IsAuthor = Perm.onId[User, Essay, EssayId] { (prior, rEssay) =>
  for
    u <- loggedIn(prior)
    e <- rEssay
    a <- approveIf(e.author == u.id, s"${u.name} wrote it", s"${u.name} didn't write it")
  yield a
}

// Staff can read any essay; students can read their own
val ReadEssay = Perm.onId[User, Essay, EssayId] { (prior, rEssay) =>
  prior.askAny(IsStaff.itself, IsAuthor(rEssay))
}

// Only the author can edit, and only before the deadline
val EditEssay = Perm.onId[User, Essay, EssayId] { (prior, rEssay) =>
  for
    _ <- prior.ask(IsAuthor(rEssay))
    e <- rEssay
    a <- approveIf(e.open, "It is before the deadline", "The deadline has passed")
  yield a
}
