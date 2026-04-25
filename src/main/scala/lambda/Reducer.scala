package lambda

import Substitution.*

object Reducer:

  def betaStep(term: Term): Option[Term] = term match

    case App(Abs(param, body), arg) =>
      Some(substitute(body, param, arg))

    case App(func, arg) =>
      betaStep(func).map(App(_, arg))
        .orElse(betaStep(arg).map(App(func, _)))

    case Abs(param, body) =>
      betaStep(body).map(Abs(param, _))

    case Var(_) => None

  sealed trait ReduceResult
  case class NormalForm(term: Term) extends ReduceResult
  case class StepLimitReached(term: Term, steps: Int) extends ReduceResult

  def normalize(term: Term, maxSteps: Int = 1000): ReduceResult =
    def loop(current: Term, stepsLeft: Int): ReduceResult =
      if stepsLeft <= 0 then StepLimitReached(current, maxSteps)
      else betaStep(current) match
        case None       => NormalForm(current)
        case Some(next) => loop(next, stepsLeft - 1)
    loop(term, maxSteps)