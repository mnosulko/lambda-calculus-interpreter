package lambda

object Substitution:

  def freeVars(term: Term): Set[String] = term match
    case Var(name) => Set(name)
    case Abs(param, body) => freeVars(body) - param
    case App(func, arg) => freeVars(func) ++ freeVars(arg)

  def freshVar(used: Set[String]): String =
    def loop(i: Int): String =
      val candidate = s"z$i"
      if !used.contains(candidate) then candidate
      else loop(i + 1)

    val letters = ('a' to 'z').map(_.toString)
    letters.find(v => !used.contains(v)).getOrElse(loop(0))

  def substitute(term: Term, x: String, n: Term): Term = term match

    case Var(name) if name == x => n

    case Var(name) => Var(name)

    case App(func, arg) => App(substitute(func, x, n), substitute(arg, x, n))

    case Abs(param, body) if param == x => Abs(param, body)

    case Abs(param, body) if !freeVars(body).contains(x) => Abs(param, body)

    case Abs(param, body) if !freeVars(n).contains(param) => Abs(param, substitute(body, x, n))

    case Abs(param, body) =>
      val z = freshVar(freeVars(n) ++ freeVars(body))
      val renamedBody = substitute(body, param, Var(z))
      Abs(z, substitute(renamedBody, x, n))