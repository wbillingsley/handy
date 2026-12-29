package docs

import com.wbillingsley.veautiful.html.{<, Markup, VDomNode, ^}

import scala.scalajs.js
import scala.scalajs.js.annotation._

@js.native
@JSImport("highlight.js", JSImport.Default)
object HLJS extends js.Object:
  def highlight(code:String, d:js.Dictionary[String]):js.Dynamic = js.native
  def getLanguage(lang:String):js.Dynamic = js.native

/** A marked instance. (Since marked 8, code highlighting is an extension rather than an option to parse.) */
@js.native
@JSImport("marked", "Marked")
class Marked(extensions:js.Any*) extends js.Object:
  def parse(s:String):String = js.native

@js.native
@JSImport("marked-highlight", "markedHighlight")
def markedHighlight(options:js.Dictionary[js.Any]):js.Any = js.native

val markdownParser = new Marked(markedHighlight(js.Dictionary(
  "highlight" -> { (code:String, lang:String) =>
    import scalajs.js.DynamicImplicits.truthValue
    val l = if HLJS.getLanguage(lang) then lang else "plaintext"
    HLJS.highlight(code, js.Dictionary("language" -> l)).value
  }
)))

given marked:Markup = Markup({ (s:String) => markdownParser.parse(s) })

def markdown(s:String):VDomNode = marked.div(s)

/** The logo, as a data URL bundled by webpack from branding/ (see docs/webpack.config.js) */
@js.native @JSImport("handy-branding/handy-logo.svg", JSImport.Namespace)
private val logoUrl:String = js.native

def logo(size:Int) = <.img(^.src := logoUrl, ^.alt := "Handy logo", ^.attr("width") := size, ^.attr("height") := size)

/** Shows a source file as highlighted Scala */
def scalaSource(s:String):VDomNode = markdown(s"```scala\n${s.trim}\n```")

/**
 * Text bundled into the site by webpack (see webpack.config.js), so that the site shows the repository's own
 * documents, and each example shows the code it runs.
 */
object Sources {
  @js.native @JSImport("handy-root/README.md", JSImport.Namespace)
  val readme:String = js.native

  @js.native @JSImport("handy-root/SEMANTICS.md", JSImport.Namespace)
  val semantics:String = js.native

  @js.native @JSImport("handy-root/CHANGELOG.md", JSImport.Namespace)
  val changelog:String = js.native

  @js.native @JSImport("handy-docs-src/docs/examples/Courses.scala", JSImport.Namespace)
  val coursesExample:String = js.native

  @js.native @JSImport("handy-docs-src/docs/examples/Essays.scala", JSImport.Namespace)
  val essaysExample:String = js.native
}
