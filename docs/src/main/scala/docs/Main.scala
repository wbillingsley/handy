package docs

import com.wbillingsley.veautiful.html.StyleSuite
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
      "Handy" -> site.HomeRoute,
      "Semantics" -> site.addPage("semantics", markdown(Sources.semantics)),
      "Examples" -> site.Toc(
        "One, optional and many" -> site.addPage("one-optional-many", CoursesPage.page),
        "Permissions" -> site.addPage("permissions", EssaysPage.page),
      ),
      "Changelog" -> site.addPage("changelog", markdown(Sources.changelog)),
    )

    site.home = () => site.renderPage(markdown(Sources.readme))

    siteStyles.install()
    site.attachTo(dom.document.body)
  }

}
