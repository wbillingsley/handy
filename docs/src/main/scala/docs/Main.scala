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
      site.TocNodeLink(<.div(^.style := "text-align: center; margin: 1rem 0;", logo(120)), site.HomeRoute),
      site.TocLine,
      "Handy" -> site.HomeRoute,
      "Semantics" -> site.addPage("semantics", markdown(Sources.semantics)),
      "Examples" -> site.Toc(
        "One, optional and many" -> site.addPage("one-optional-many", CoursesPage.page),
        "Permissions" -> site.addPage("permissions", EssaysPage.page),
      ),
      "Changelog" -> site.addPage("changelog", markdown(Sources.changelog)),
    )

    site.home = () => site.renderPage(<.div(
      <.div(^.style := "text-align: center; margin-top: 2rem;", logo(200)),
      markdown(Sources.readme)
    ))

    siteStyles.install()
    site.attachTo(dom.document.body)
  }

}
