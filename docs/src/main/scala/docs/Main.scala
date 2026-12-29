package docs

import com.wbillingsley.veautiful.html.{<, ^, StyleSuite}
import com.wbillingsley.veautiful.doctacular.*
import org.scalajs.dom

given siteStyles:StyleSuite = StyleSuite()
val site = Site()

object Main {

  def main(args:Array[String]):Unit = {
    import site.given

    site.pageLayout.contentStyle.addRules(
      " pre" -> "background: #f6f8fa; padding: 10px; border-radius: 6px;",
    )

    site.toc = site.Toc(
      site.TocNodeLink(logoWithTitle(150, 150), site.HomeRoute),
      site.TocLine,
      "Handy" -> site.HomeRoute,
      "Semantics" -> site.addPage("semantics", markdown(Sources.semantics)),
      "Examples" -> site.Toc(
        "One, optional and many" -> site.addPage("one-optional-many", CoursesPage.page),
        "Permissions" -> site.addPage("permissions", EssaysPage.page),
      ),
      "Changelog" -> site.addPage("changelog", markdown(Sources.changelog)),
    )

    // The README starts with its title and tagline, which the logo block already shows
    val readmeBody = Sources.readme.linesIterator.dropWhile { l =>
      l.trim.isEmpty || l.trim == "## Handy" || l.contains("logo-slogan")
    }.mkString("\n")

    site.home = () => site.renderPage(<.div(
      <.div(^.cls := logoStyling,
        logoWithTitle(200, 200),
        <.p(^.cls := "logo-slogan", tagline)
      ),
      markdown(readmeBody)
    ))

    siteStyles.install()
    site.attachTo(dom.document.body)
  }

}
