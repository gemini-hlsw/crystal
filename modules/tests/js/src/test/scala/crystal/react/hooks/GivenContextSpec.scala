// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package crystal.react.hooks

import cats.effect.IO
import japgolly.scalajs.react.*
import japgolly.scalajs.react.feature.Context
import japgolly.scalajs.react.test.ReactTestUtils
import japgolly.scalajs.react.vdom.html_<^.*
import munit.CatsEffectSuite

object GivenContextSpec:
  case class Greeter(greeting: String)
  case class Punctuation(mark: String)

  case class TestContext(name: String, greeter: Greeter, punctuation: Punctuation)

  object TestContext extends GivenContext[TestContext]:
    val Default: TestContext = TestContext("default", Greeter("Hello"), Punctuation("!"))

    val ctx: Context[TestContext] = React.createContext(Default)

    type Givens = (Greeter, Punctuation)

    def givens(c: TestContext): Givens = (c.greeter, c.punctuation)

  // A helper that asks only for the givens it uses.
  def useGreeting(times: Int)(using g: Greeter): HookResult[String] =
    useMemo(times)(n => List.fill(n)(g.greeting).mkString(" ")).map(_.value)

  case class BareContext(name: String)

  object BareContext extends GivenContext[BareContext]:
    val ctx: Context[BareContext] = React.createContext(BareContext("bare"))

    type Givens = EmptyTuple

    def givens(c: BareContext): Givens = EmptyTuple

  def bareName(using c: BareContext): String = c.name

  // Needs every given the context provides, and the context itself.
  def greet(using c: TestContext, g: Greeter, p: Punctuation): String =
    s"${g.greeting} ${c.name}${p.mark}"

class GivenContextSpec extends CatsEffectSuite:
  import GivenContextSpec.*
  import ReactTestUtils.*

  test("useGivenContext - returns the context value"):
    val comp = ScalaFnComponent[Unit]: _ =>
      for ctx <- useGivenContext(TestContext)
      yield <.div(ctx.name)

    withRendered(comp()): d =>
      IO(d.innerHTML.assert("default"))

  test("useGivenContext - givens are visible in later hooks, nested functions and yield"):
    val comp = ScalaFnComponent[Unit]: _ =>
      for
        _      <- useGivenContext(TestContext)
        inHook <- useMemo(())(_ => greet)
        inFn   <- useState(() => greet)
      yield <.div(s"${inHook.value}|${inFn.value()}|$greet")

    withRendered(comp()): d =>
      IO(d.innerHTML.assert("Hello default!|Hello default!|Hello default!"))

  test("useGivenContext - givens are visible when it is the only generator"):
    val comp = ScalaFnComponent[Unit]: _ =>
      for _ <- useGivenContext(TestContext)
      yield <.div(greet)

    withRendered(comp()): d =>
      IO(d.innerHTML.assert("Hello default!"))

  test("useGivenContext - a helper with a using clause gets its givens from the caller"):
    val comp = ScalaFnComponent[Unit]: _ =>
      for
        _        <- useGivenContext(TestContext)
        greeting <- useGreeting(2)
      yield <.div(greeting)

    withRendered(comp()): d =>
      IO(d.innerHTML.assert("Hello Hello"))

  test("useGivenContext - with no extra givens, still provides the context itself"):
    val comp = ScalaFnComponent[Unit]: _ =>
      for _ <- useGivenContext(BareContext)
      yield <.div(bareName)

    withRendered(comp()): d =>
      IO(d.innerHTML.assert("bare"))

  test("withGivens - provides the givens of a context value outside a hook"):
    val c: TestContext = TestContext("block", Greeter("Hey"), Punctuation("."))
    assertEquals(TestContext.withGivens(c)(greet), "Hey block.")
