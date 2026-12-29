package docs

import com.wbillingsley.handy.*
import com.wbillingsley.veautiful.html.{<, DHtmlComponent, ^}
import docs.examples.{*, given}

import scala.util.{Failure, Success}

object EssaysPage {

  val people:Seq[(String, Option[User])] = Seq(
    "Nobody" -> None,
    "Alice" -> Some(User(UserId("alice"), "Alice", staff = false)),
    "Bob" -> Some(User(UserId("bob"), "Bob", staff = false)),
    "Carol (staff)" -> Some(User(UserId("carol"), "Carol", staff = true)),
  )

  val perms = Seq("Read" -> ReadEssay, "Edit" -> EditEssay)

  object Table extends DHtmlComponent {
    private var who:Option[User] = None
    private var approval = Approval[User](RefNone)
    private var answers = Map.empty[(EssayId, String), String]
    private var lookUpsBefore = 0

    /** A new user gets a new Approval, which starts with nothing remembered */
    def choose(u:Option[User]):Unit = {
      who = u
      approval = Approval[User](RefOpt(u))
      askAll()
    }

    def askAll():Unit = {
      answers = Map.empty
      lookUpsBefore = essayLookUps
      for
        e <- essays
        (name, perm) <- perms
      do approval.ask(perm(e.id)).toFuture.onComplete { result =>
        answers += (e.id, name) -> (result match {
          case Success(a) => s"✅ ${a.msg}"
          case Failure(r) => s"❌ ${r.getMessage}"
        })
        rerender()
      }(using RefFuture.executionContext)
      rerender()
    }

    override def render = <.div(
      <.div(^.cls := "btn-group mb-3",
        for (label, u) <- people yield
          <.button(^.cls := (if who == u then "btn btn-primary" else "btn btn-outline-primary"), label, ^.onClick --> choose(u))
      ),
      <.table(^.cls := "table",
        <.thead(<.tr(<.th("Essay"), for (name, _) <- perms yield <.th(name))),
        <.tbody(
          for e <- essays yield <.tr(
            <.td(e.title, if e.open then "" else " (closed)"),
            for (name, _) <- perms yield <.td(answers.getOrElse((e.id, name), "..."))
          )
        )
      ),
      <.p(s"Essays looked up for these answers: ${essayLookUps - lookUpsBefore}. ",
        <.button(^.cls := "btn btn-sm btn-secondary", "Ask the same Approval again", ^.onClick --> askAll())
      )
    )
  }

  def page = <.div(
    markdown(
      """# Example: permissions
        |
        |Permission rules are ordinary code. Each rule is a `Perm`, and asks other rules through the `Approval` it is
        |given. The `Approval` is a wallet for one user: it remembers each answer, so a rule that several others depend
        |on is worked out once. Asking by id only fetches the essay if a rule actually needs it.
        |
        |Choose a user to ask every permission for every essay. Asking the same Approval again uses the remembered
        |answers, so no essays are fetched.
        |""".stripMargin),
    Table,
    markdown("These are the rules:"),
    scalaSource(Sources.essaysExample),
  )

}
