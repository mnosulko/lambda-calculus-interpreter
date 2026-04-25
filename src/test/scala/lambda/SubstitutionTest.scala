package lambda

import org.scalatest.funsuite.AnyFunSuite
import Substitution.*
import Reducer.*

class SubstitutionTest extends AnyFunSuite:

  test("Var equality"):
    assert(Var("x") == Var("x"))

  test("Abs equality"):
    assert(Abs("x", Var("x")) == Abs("x", Var("x")))

  test("App equality"):
    assert(App(Var("f"), Var("x")) == App(Var("f"), Var("x")))


  test("freeVars of variable"):
    assert(freeVars(Var("x")) == Set("x"))

  test("freeVars of abstraction binds param"):
    assert(freeVars(Abs("x", Var("x"))) == Set.empty)

  test("freeVars of abstraction leaves other vars free"):
    assert(freeVars(Abs("x", Var("y"))) == Set("y"))

  test("freeVars of application"):
    assert(freeVars(App(Var("f"), Var("x"))) == Set("f", "x"))


  test("Rule 1: [N/x]x = N"):
    assert(substitute(Var("x"), "x", Var("y")) == Var("y"))

  test("Rule 2: [N/x]a = a when a != x"):
    assert(substitute(Var("z"), "x", Var("y")) == Var("z"))

  test("Rule 3: [N/x](P Q) = ([N/x]P [N/x]Q)"):
    assert(
      substitute(App(Var("x"), Var("z")), "x", Var("y")) ==
        App(Var("y"), Var("z"))
    )

  test("Rule 4: [N/x](λx.P) = λx.P"):
    assert(
      substitute(Abs("x", Var("x")), "x", Var("y")) ==
        Abs("x", Var("x"))
    )

  test("Rule 5: [N/x](λy.P) = λy.P when x not free in P"):
    assert(
      substitute(Abs("z", Var("z")), "x", Var("y")) ==
        Abs("z", Var("z"))
    )

  test("Rule 6: [N/x](λy.P) = λy.[N/x]P when y not free in N"):
    assert(
      substitute(Abs("z", Var("x")), "x", Var("y")) ==
        Abs("z", Var("y"))
    )

  test("Rule 7: alpha-conversion avoids capture"):
    val result = substitute(Abs("y", Var("x")), "x", Var("y"))
    result match
      case Abs(param, body) =>
        assert(param != "y")
        assert(freeVars(result) == Set("y"))
      case _ => fail("Expected abstraction")


  test("betaStep: (λx.x) y reduces to y"):
    assert(betaStep(App(Abs("x", Var("x")), Var("y"))) == Some(Var("y")))

  test("betaStep: variable does not reduce"):
    assert(betaStep(Var("x")) == None)

  test("betaStep: abstraction with no redex"):
    assert(betaStep(Abs("x", Var("x"))) == None)


  test("normalize: identity applied to y"):
    assert(normalize(App(Abs("x", Var("x")), Var("y"))) == NormalForm(Var("y")))

  test("normalize: K combinator"):
    val term = App(App(Abs("x", Abs("y", Var("x"))), Var("a")), Var("b"))
    assert(normalize(term) == NormalForm(Var("a")))


  test("normalize: Omega hits step limit"):
    val omega = App(
      Abs("x", App(Var("x"), Var("x"))),
      Abs("x", App(Var("x"), Var("x")))
    )
    normalize(omega, maxSteps = 10) match
      case StepLimitReached(_, steps) => assert(steps == 10)
      case NormalForm(_) => fail("Omega should not normalize")