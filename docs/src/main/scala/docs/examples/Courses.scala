package docs.examples

import com.wbillingsley.handy.*
import com.wbillingsley.handy.refOps

case class Course(code:String, students:Seq[String])

// One course, fetched slowly
def course(code:String):Ref[Course] =
  slowly(300)(Course(code, Seq("Algernon", "Bertie", "Cedric", "Daphne", "Edwina")))

// Each student may or may not have submitted
def submission(student:String):RefOpt[String] =
  slowly(400)(Map("Algernon" -> "a sonnet", "Cedric" -> "a limerick", "Daphne" -> "an ode").get(student))
    .flatMapOpt(_.toRefOpt)

// One course, many students, each with zero or one submission: so many results.
// Students who haven't submitted drop out.
def submissions:RefMany[String] = for
  c <- course("POET101")             // Ref[Course]
  student <- c.students.toRefMany    // RefMany[String]
  poem <- submission(student)        // RefOpt[String]
yield s"$student submitted $poem"

// Reads only as far as the second submission
def firstTwo:RefMany[String] = submissions.take(2)
