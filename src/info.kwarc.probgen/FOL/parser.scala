package info.kwarc.probgen

import scala.collection.mutable.ListBuffer

/** Student formula syntax, resolved against a signature rather than arithmetic.
  * Precedence: -> (right associative), or, and, not, equality/applications.
  * A quantifier's body extends to the end of the enclosing parentheses or input.
  */
object FOLParser {
  private case class ParseError(message: String) extends Exception(message)
  private val tokenPattern = """\\[A-Za-z]+|[A-Za-z][A-Za-z0-9_']*|[0-9]+|->|=>|!=|[().,=&|!~∀∃∧∨¬→⇒≠⊤⊥]""".r
  private val aliases = Map(
    "∀" -> "forall", "\\forall" -> "forall",
    "∃" -> "exists", "\\exists" -> "exists",
    "∧" -> "and", "&" -> "and", "\\land" -> "and",
    "∨" -> "or", "|" -> "or", "\\lor" -> "or",
    "¬" -> "not", "!" -> "not", "~" -> "not", "\\neg" -> "not",
    "→" -> "->", "⇒" -> "->", "=>" -> "->", "implies" -> "->",
    "≠" -> "!=", "⊤" -> "true", "⊥" -> "false"
  )
  private val keywords = Set("forall", "exists", "and", "or", "not", "true", "false")
  private def isName(s: String): Boolean =
    s.matches("[A-Za-z][A-Za-z0-9_']*") && !keywords.contains(s)

  def parseFormula(input: String, sig: FOLSignature): Either[String, Expr] = {
    try {
      val tokens = ListBuffer[String]()
      var offset = 0
      while (offset < input.length) {
        if (input(offset).isWhitespace) offset += 1
        else tokenPattern.findPrefixOf(input.substring(offset)) match {
          case Some(raw) =>
            val lower = raw.toLowerCase
            tokens += aliases.getOrElse(lower, if (keywords.contains(lower)) lower else raw)
            offset += raw.length
          case None => throw ParseError("Use names, parentheses, equality, and FOL connectives or quantifiers. An unsupported character occurs at position " + (offset + 1) + ".")
        }
      }
      if (tokens.isEmpty) Left("Please enter a formula.")
      else Right(new Parser(tokens.toVector, sig).parse())
    } catch { case ParseError(message) => Left(message) }
  }

  private class Parser(tokens: Vector[String], sig: FOLSignature) {
    private var position = 0
    private def peek: String = tokens.lift(position).getOrElse("")
    private def accept(token: String): Boolean =
      if (peek == token) { position += 1; true } else false
    private def fail(message: String): Nothing =
      throw ParseError(message + (if (peek.isEmpty) ", but the answer ends there." else s", but found '$peek'."))
    private def expect(token: String): Unit =
      if (!accept(token)) fail(s"Expected '$token'")
    private def name(): String = {
      if (!isName(peek)) fail("Expected a variable name")
      val result = peek
      position += 1
      result
    }

    def parse(): Expr = {
      val result = implies()
      if (position != tokens.length) fail("Unexpected text")
      result
    }
    private def implies(): Expr = {
      val left = or()
      if (accept("->")) Implies(left, implies()) else left
    }
    private def or(): Expr = {
      var result = and()
      while (accept("or")) result = Or(result, and())
      result
    }
    private def and(): Expr = {
      var result = unary()
      while (accept("and")) result = And(result, unary())
      result
    }
    private def unary(): Expr = {
      if (accept("not")) Neg(unary())
      else if (peek == "forall" || peek == "exists") {
        val universal = accept("forall")
        if (!universal) expect("exists")
        val variables = ListBuffer(name())
        while (accept(",")) variables += name()
        variables.foreach { v =>
          if (sig.names.contains(v)) throw ParseError(s"'$v' is a signature symbol; choose a different bound variable name.")
        }
        expect(".")
        variables.toList.foldRight(implies()) { (v, body) =>
          QuantifiedForm(universal, v, AbstractDomain, body)
        }
      } else {
        val left = primary()
        if (accept("=")) Equals(left, primary())
        else if (accept("!=")) Neg(Equals(left, primary()))
        else left
      }
    }
    private def primary(): Expr = {
      if (accept("(")) {
        val result = implies()
        expect(")")
        result
      } else if (accept("true")) DBool(true)
      else if (accept("false")) DBool(false)
      else if (isName(peek)) {
        val n = name()
        val applied = accept("(")
        val args = ListBuffer[Expr]()
        if (applied && !accept(")")) {
          args += implies()
          while (accept(",")) args += implies()
          expect(")")
        }
        sig.syms.find(_.name == n) match {
          case Some(sym) =>
            val op: Oper = if (sym.predicate) AbstractPredSym(n) else AbstractFunSym(n)
            OperApply(op, args.toList)
          case None if !applied => Var(n)
          case None => throw ParseError(s"No symbol '$n' is declared in the signature.")
        }
      } else fail("Expected a symbol, variable, truth value, or parenthesized expression")
    }
  }
}
