package sjsonnet

import utest._

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** Calls the exported object the way JavaScript does, without its Scala types. */
object SjsonnetMainExportsTests extends TestSuite {
  private val main = SjsonnetMainExports.asInstanceOf[js.Dynamic]
  private val resolver: js.Function2[String, String, String] = (_, name) => s"$name.libsonnet"
  private val code = "{ b: [import 'lib', std.extVar('x')], a: 1 }"
  private val extVars = js.Dictionary[js.Any]("x" -> "2")
  private val noVars = js.Dictionary[js.Any]()

  def tests: Tests = Tests {
    test("interpret") {
      val loader: js.Function2[String, Boolean, Any] = (path, _) => s"'$path'"
      val sorted = main.interpret(code, extVars, noVars, "", resolver, loader)
      assert(js.JSON.stringify(sorted) == """{"a":1,"b":["lib.libsonnet",2]}""")

      val ordered = main.interpret(code, extVars, noVars, "", resolver, loader, true)
      assert(js.JSON.stringify(ordered) == """{"b":["lib.libsonnet",2],"a":1}""")
    }

    test("interpret throws the error message") {
      val e = assertThrows[js.JavaScriptException] {
        main.interpret("error 'oops'", noVars, noVars, "", resolver, null)
      }
      assert(e.exception.toString.contains("oops"))
    }

    test("interpretAsync") {
      val loader: js.Function2[String, Boolean, js.Promise[Any]] =
        (path, _) => js.Promise.resolve[Any](s"'$path'")
      val result = main.interpretAsync(code, extVars, noVars, "", resolver, loader)
      result.asInstanceOf[js.Promise[js.Any]].toFuture.map { v =>
        assert(js.JSON.stringify(v) == """{"a":1,"b":["lib.libsonnet",2]}""")
      }
    }
  }
}
