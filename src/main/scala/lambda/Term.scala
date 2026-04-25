package lambda

sealed trait Term
case class Var(name: String) extends Term
case class Abs(param: String, body: Term) extends Term
case class App(func: Term, arg: Term) extends Term