// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package crystal.react.hooks

import japgolly.scalajs.react.*
import japgolly.scalajs.react.feature.Context

/**
 * A React context whose value carries services that should be available as givens.
 *
 * Extend it in the companion object of the context class `C`, listing the types to provide in
 * `Givens` and their values, in the same order, in `givens`. A value of `C` itself is always
 * provided and must not be listed.
 *
 * {{{
 * object AppContext extends GivenContext[AppContext]:
 *   val ctx: Context[AppContext] = React.createContext("AppContext", null)
 *
 *   type Givens = (Logger[IO], HttpClient[IO])
 *
 *   def givens(c: AppContext): Givens = (c.logger, c.httpClient)
 * }}}
 *
 * In a component, everything after the hook sees the givens, with no import:
 *
 * {{{
 * for
 *   ctx <- useGivenContext(AppContext)
 *   _   <- useEffectOnMount(Logger[IO].info("mounted")) // Logger[IO] comes from the context
 * yield ...
 * }}}
 */
trait GivenContext[C]:
  /** Types to provide as givens, besides `C` itself. At most 22, each type only once. */
  type Givens <: Tuple

  def ctx: Context[C]

  /** Values for `Givens`, in the same order, read from a context value. */
  def givens(c: C): Givens

  /** Runs `f` with the givens of a context value. For code outside a hook's for comprehension. */
  final def withGivens[A](c: C)(using givensOf: GivensOf[Givens])(f: C ?=> givensOf.Out[A]): A =
    givensOf(givens(c))(f(using c))

/**
 * Reads the context, like `useContext(context.ctx)`, and provides its givens to the rest of the for
 * comprehension. Must be bound in a generator (`ctx <- useGivenContext(AppContext)` or `_ <- ...`).
 */
def useGivenContext[C](context: GivenContext[C])(using
  givensOf: GivensOf[context.Givens]
): GivenContextHook[C, [A] =>> C ?=> givensOf.Out[A]] =
  GivenContextHook(
    useContext(context.ctx),
    [A] => (c: C, f: C ?=> givensOf.Out[A]) => context.withGivens(c)(f)
  )

/**
 * Result of `useGivenContext`. Its `flatMap` and `map` take context functions, which is what makes
 * the givens visible in the rest of a for comprehension.
 */
final class GivenContextHook[C, G[_]](hook: HookResult[C], run: [A] => (C, G[A]) => A):
  def flatMap[B](f: G[C => HookResult[B]]): HookResult[B] =
    hook.flatMap(c => run(c, f)(c))

  def map[B](f: G[C => B]): HookResult[B] =
    hook.map(c => run(c, f)(c))

/**
 * The context function type taking every element of the tuple `T`.
 *
 * It is a plain alias per tuple size and not a match type because the compiler does not see through
 * a match type while the result type of a for comprehension step is still being inferred.
 */
trait GivensOf[T <: Tuple]:
  type Out[A]
  def apply[A](t: T)(f: Out[A]): A

object GivensOf:
  given GivensOf[EmptyTuple] with
    type Out[A] = A
    def apply[A](t: EmptyTuple)(f: Out[A]): A = f

  given [T1]: GivensOf[Tuple1[T1]] with
    type Out[A] = T1 ?=> A
    def apply[A](t: Tuple1[T1])(f: Out[A]): A = f(using t._1)

  given [T1, T2]: GivensOf[(T1, T2)] with
    type Out[A] = (T1, T2) ?=> A
    def apply[A](t: (T1, T2))(f: Out[A]): A = f(using t._1, t._2)

  given [T1, T2, T3]: GivensOf[(T1, T2, T3)] with
    type Out[A] = (T1, T2, T3) ?=> A
    def apply[A](t: (T1, T2, T3))(f: Out[A]): A = f(using t._1, t._2, t._3)

  given [T1, T2, T3, T4]: GivensOf[(T1, T2, T3, T4)] with
    type Out[A] = (T1, T2, T3, T4) ?=> A
    def apply[A](t: (T1, T2, T3, T4))(f: Out[A]): A = f(using t._1, t._2, t._3, t._4)

  given [T1, T2, T3, T4, T5]: GivensOf[(T1, T2, T3, T4, T5)] with
    type Out[A] = (T1, T2, T3, T4, T5) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5))(f: Out[A]): A = f(using t._1, t._2, t._3, t._4, t._5)

  given [T1, T2, T3, T4, T5, T6]: GivensOf[(T1, T2, T3, T4, T5, T6)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6)

  given [T1, T2, T3, T4, T5, T6, T7]: GivensOf[(T1, T2, T3, T4, T5, T6, T7)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7)

  given [T1, T2, T3, T4, T5, T6, T7, T8]: GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9]: GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8, t._9)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8, t._9, t._10)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8, t._9, t._10, t._11)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8, t._9, t._10, t._11, t._12)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13))(f: Out[A]): A =
      f(using t._1, t._2, t._3, t._4, t._5, t._6, t._7, t._8, t._9, t._10, t._11, t._12, t._13)

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14) ?=> A
    def apply[A](t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14))(f: Out[A]): A =
      f(using
        t._1,
        t._2,
        t._3,
        t._4,
        t._5,
        t._6,
        t._7,
        t._8,
        t._9,
        t._10,
        t._11,
        t._12,
        t._13,
        t._14
      )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15
    )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16
    )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)] with
    type Out[A] = (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17
    )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18]
    : GivensOf[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)]
  with
    type Out[A] =
      (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17,
      t._18
    )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19]
    : GivensOf[
      (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)
    ] with
    type Out[A] =
      (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17,
      t._18,
      t._19
    )

  given [T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20]
    : GivensOf[
      (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)
    ] with
    type Out[A] = (
      T1,
      T2,
      T3,
      T4,
      T5,
      T6,
      T7,
      T8,
      T9,
      T10,
      T11,
      T12,
      T13,
      T14,
      T15,
      T16,
      T17,
      T18,
      T19,
      T20
    ) ?=> A
    def apply[A](
      t: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17,
      t._18,
      t._19,
      t._20
    )

  given [
    T1,
    T2,
    T3,
    T4,
    T5,
    T6,
    T7,
    T8,
    T9,
    T10,
    T11,
    T12,
    T13,
    T14,
    T15,
    T16,
    T17,
    T18,
    T19,
    T20,
    T21
  ]: GivensOf[
    (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)
  ] with
    type Out[A] = (
      T1,
      T2,
      T3,
      T4,
      T5,
      T6,
      T7,
      T8,
      T9,
      T10,
      T11,
      T12,
      T13,
      T14,
      T15,
      T16,
      T17,
      T18,
      T19,
      T20,
      T21
    ) ?=> A
    def apply[A](
      t: (T1,
          T2,
          T3,
          T4,
          T5,
          T6,
          T7,
          T8,
          T9,
          T10,
          T11,
          T12,
          T13,
          T14,
          T15,
          T16,
          T17,
          T18,
          T19,
          T20,
          T21
      )
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17,
      t._18,
      t._19,
      t._20,
      t._21
    )

  given [
    T1,
    T2,
    T3,
    T4,
    T5,
    T6,
    T7,
    T8,
    T9,
    T10,
    T11,
    T12,
    T13,
    T14,
    T15,
    T16,
    T17,
    T18,
    T19,
    T20,
    T21,
    T22
  ]: GivensOf[
    (T1,
     T2,
     T3,
     T4,
     T5,
     T6,
     T7,
     T8,
     T9,
     T10,
     T11,
     T12,
     T13,
     T14,
     T15,
     T16,
     T17,
     T18,
     T19,
     T20,
     T21,
     T22
    )
  ] with
    type Out[A] = (
      T1,
      T2,
      T3,
      T4,
      T5,
      T6,
      T7,
      T8,
      T9,
      T10,
      T11,
      T12,
      T13,
      T14,
      T15,
      T16,
      T17,
      T18,
      T19,
      T20,
      T21,
      T22
    ) ?=> A
    def apply[A](
      t: (T1,
          T2,
          T3,
          T4,
          T5,
          T6,
          T7,
          T8,
          T9,
          T10,
          T11,
          T12,
          T13,
          T14,
          T15,
          T16,
          T17,
          T18,
          T19,
          T20,
          T21,
          T22
      )
    )(f: Out[A]): A = f(using
      t._1,
      t._2,
      t._3,
      t._4,
      t._5,
      t._6,
      t._7,
      t._8,
      t._9,
      t._10,
      t._11,
      t._12,
      t._13,
      t._14,
      t._15,
      t._16,
      t._17,
      t._18,
      t._19,
      t._20,
      t._21,
      t._22
    )
