package sjsonnet

import scala.annotation.{StaticAnnotation, unused}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSExportTopLevel

private[sjsonnet] object MainExport {

  /** Exports nothing: [[SjsonnetMainExports]] takes the place of the annotated object. */
  final class topLevel(@unused name: String) extends StaticAnnotation
}

/**
 * What JavaScript sees as `SjsonnetMain`. The WebAssembly backend ignores `@JSExport`, so
 * JavaScript can only call the methods of a JavaScript object like this one, not those of the Scala
 * object.
 *
 * The JavaScript build does not use this. Closure would assign the export through an alias of
 * `exports`, where Node.js does not find it for `import { SjsonnetMain } from "./sjsonnet.js"`.
 */
@JSExportTopLevel("SjsonnetMain")
object SjsonnetMainExports extends js.Object {
  def interpret(
      text: String,
      extVars: js.Any,
      tlaVars: js.Any,
      wd0: String,
      importResolver: js.Function2[String, String, String],
      importLoader: js.Function2[String, Boolean, Any],
      preserveOrder: Boolean = false): js.Any =
    SjsonnetMain.interpret(
      text,
      extVars,
      tlaVars,
      wd0,
      importResolver,
      importLoader,
      preserveOrder
    )

  def interpretAsync(
      text: String,
      extVars: js.Any,
      tlaVars: js.Any,
      wd0: String,
      importResolver: js.Function2[String, String, String],
      importLoader: js.Function2[String, Boolean, js.Promise[Any]],
      preserveOrder: Boolean = false): js.Promise[js.Any] =
    SjsonnetMain.interpretAsync(
      text,
      extVars,
      tlaVars,
      wd0,
      importResolver,
      importLoader,
      preserveOrder
    )
}
