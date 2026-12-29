package docs

import com.wbillingsley.handy.*
import com.wbillingsley.veautiful.html.{<, DHtmlComponent, ^}
import docs.examples.*

import scala.collection.mutable
import scala.scalajs.js
import scala.util.{Failure, Success}

object CoursesPage {

  /** Runs a RefMany and shows each item as it arrives */
  object Runner extends DHtmlComponent {
    private val lines = mutable.Buffer.empty[String]
    private var status = "Press a button to run it."

    /** Counts runs, so that a run that has been superseded stops updating the display */
    private var runs = 0

    def run(label:String, rm: => RefMany[String]):Unit = {
      runs += 1
      val thisRun = runs
      def current = thisRun == runs
      lines.clear()
      status = s"Running $label..."
      rerender()
      val start = js.Date.now()
      rm.foldLeft(0) { (n, line) =>
        if current then
          lines += f"${(js.Date.now() - start) / 1000}%.1fs  $line"
          rerender()
        n + 1
      }.toFuture.onComplete { result =>
        if current then status = result match {
          case Success(n) => f"$label finished after ${(js.Date.now() - start) / 1000}%.1fs, with $n items."
          case Failure(e) => s"$label failed: ${e.getMessage}"
        }
        rerender()
      }(using RefFuture.executionContext)
    }

    override def render = <.div(
      <.button(^.cls := "btn btn-primary mr-2", "Run submissions", ^.onClick --> run("submissions", submissions)),
      <.button(^.cls := "btn btn-secondary", "Run firstTwo", ^.onClick --> run("firstTwo", firstTwo)),
      <.pre(^.style := "margin-top: 1rem; min-height: 6rem; background: #f6f8fa; padding: 10px;", lines.mkString("\n")),
      <.p(status)
    )
  }

  def page = <.div(
    markdown(
      """# Example: one, optional and many
        |
        |This example looks up one course (a `Ref`), then each of its students (a `RefMany`), then each student's
        |submission, if they have one (a `RefOpt`). The answers come back after a delay, as they would from a database.
        |
        |The for-comprehension's result is a `RefMany`, because there were many students. Students who haven't
        |submitted drop out. `take(2)` stops reading once it has two submissions.
        |
        |This is the code the buttons below run:
        |""".stripMargin),
    scalaSource(Sources.coursesExample),
    Runner
  )

}
