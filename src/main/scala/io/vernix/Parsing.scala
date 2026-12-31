package io.vernix

import fastparse.*
import fastparse.ScalaWhitespace.*
import io.vernix.Prog.prog
import scala.util.Try

object Parsing {

	case class NamedFunction(f: Char => Boolean)(using name: sourcecode.Name) extends (Char => Boolean):
		def apply(t: Char) = f(t)
		override def toString() = name.value

	val isOpChar = NamedFunction(c => "+-*/|&".contains(c))
	val LetterDollarUnderscore = NamedFunction(c => isLetter(c) | c == '$' | c == '_')
	val LetterDigitDollarUnderscore = NamedFunction(c => isLetter(c) | isDigit(c) | c == '$' | c == '_')
	val LowerChar = NamedFunction(c => isLower(c) || c == '$' | c == '_')
	val UpperChar = NamedFunction(isUpper)

	private def isLetter(c: Char) = Character.isLetter(c)
	private def isDigit(c: Char) = Character.isDigit(c)
	private def isLower(c: Char) = Character.isLowerCase((c))
	private def isUpper(c: Char) = Character.isUpperCase(c)

	private def Lower[$: P] = P(CharPred(LowerChar))
	private def Upper[$: P] = P(CharPred(UpperChar))

	// repX (not rep) so the identifier does not swallow whitespace between characters.
	private def validName[$: P] = P(CharPred(LetterDollarUnderscore) ~~ CharPred(LetterDigitDollarUnderscore).repX).!

	private def W[$: P](s: String) = P(s ~~ !CharPred(LetterDigitDollarUnderscore)) //(using s"`$s`", summon)

	private def Digit[$: P]    = P(CharIn("0-9"))
	private def HexDigit[$: P] = P(CharIn("0-9a-fA-F"))
	private def HexNum[$: P]   = P("0x" ~ CharsWhileIn("0-9a-fA-F"))
	private def DecNum[$: P]   = P(CharsWhileIn("0-9"))

	private def WSChars[$: P] = P(NoTrace(CharsWhileIn("\u0020\u0009")))
	private def Newline[$: P] = P(NoTrace(StringIn("\r\n", "\n")))
	private def Semi[$: P] = P(";" | Newline.rep(1))
	private def OpChar[$: P] = P(CharPred(isOpChar))

	def parseUnknown(s: String): Either[String, Program[?]] = parseUnknown(s, Map.empty)

	/** Parses a program that uses names from outside of it. `predefined` gives the type of each: `"Double"`
	  * for a variable, `"(Double, Int) => Double"` for a function. The interpreter must know the same names.
	  */
	def parseUnknown(s: String, predefined: Map[String, String]): Either[String, Program[?]] =
		parseProg(s, predefined).map(_.program)

	/** Like `parseUnknown`, keeping the type of the program. */
	def parseProg(s: String, predefined: Map[String, String] = Map.empty): Either[String, Prog] = {
		// Nested, so that the program may use a predefined name for something else.
		var ctx: VarCtx = VarCtx.of(predefined).nest()
		var tmpCounter: Int = 0
		def resolveType(name: String): Option[Type[?]] = Type.resolve(name)

		def Fail(msg: String)(implicit ctx: P[?]): Nothing =
			throw new Exception(s"Parsing failure at index ${ctx.index}: $msg")

		def `let`   [$: P] = W("var")
		def `def`   [$: P] = W("def")
		def `if`    [$: P] = W("if")
		def `then`  [$: P] = W("then")
		def `else`  [$: P] = W("else")
		def `while` [$: P] = W("while")
		def `do`    [$: P] = W("do")
		def `repeat`[$: P] = W("repeat")
		def `until` [$: P] = W("until")


		def `int`[$: P]: P[Prog.Aux[Int]] = P(CharIn("+\\-").?.! ~~ DecNum ~~ !("d" | "." ~~ Digit)).!.map(s => Program.value(s.toInt).prog)
		def `double`[$: P]: P[Prog.Aux[Double]] =
			P(CharIn("+\\-").?.! ~~ DecNum ~~ ((("." ~~ DecNum) ~~ "d".?) | (("." ~~ DecNum).? ~~ "d"))).!
				.map(s => Program.value(s.toDouble).prog)
		def `true` [$: P]: P[Prog.Aux[Boolean]] = P(W("true")).map(_ => Program.value(true).prog)
		def `false`[$: P]: P[Prog.Aux[Boolean]] = P(W("false")).map(_ => Program.value(false).prog)
		def boolean[$: P]: P[Prog.Aux[Boolean]] = P(`true` | `false`)
		def variableName[$: P, T: Type]: P[Prog.Aux[T]] = P(validName).map(name => Program.variable[T](name).prog)

		import ParsingOps.*

		def stringLit[$: P]: P[Prog.Aux[String]] = P("\"" ~~ CharsWhile(_ != '"', 0).! ~~ "\"").map(str => Program.value(str).prog)
		// A parenthesised group of one element is just grouping; two or more makes a tuple.
		def parens[$: P]: P[Prog] = P("(" ~/ andOr ~ ("," ~/ andOr).rep ~ ")").map {
			case (first, rest) => if rest.isEmpty then first else ParsingOps.tuple(first +: rest.toList)
		}
		def neg[$: P]: P[Prog] = P("-" ~ accessor).map(op_neg)
		def not[$: P]: P[Prog] = P("!" ~ accessor).map(op_not)
		def factor[$: P]: P[Prog] = P(`int` | `double` | boolean | stringLit | parens | block | neg | not | variable | funCall)
		// Postfix access: `expr._1`, `expr._2`, ..., `expr.toDouble`, `expr.len`
		def accessor[$: P]: P[Prog] = P(factor ~~ ("." ~~ ("_" ~~ DecNum | W("toDouble") | W("len")).!).rep).map {
			case (base, names) => names.foldLeft(base):
				case (acc, "toDouble") => op_toDouble(acc)
				case (acc, "len")      => op_len(acc)
				case (acc, n)          => ParsingOps.tupleAccess(acc, n.drop(1).toInt - 1)
		}
		// The parenthesis of a call is on the same line as the name. On the next line it starts another statement.
		def openCall[$: P]: P[Unit] = P(CharsWhileIn(" \t", 0) ~~ "(")
		// Reject a name that begins a call `f(` or an assignment `x =`, but allow `==` comparison.
		def variable[$: P]: P[Prog] = P(validName ~~ !openCall ~ !("=" ~~ !"=")).flatMapX:
			name =>
				ctx.getVariableType(name) match
					case Some(tpe) =>
						resolveType(tpe) match
							case Some(t) => Pass(Program.variable[t.TypeOf](name)(using t).prog(using t))
							case None    => Fail(s"Unsupported variable type: $tpe")
					case None        => Fail(s"Undefined variable: $name")

		def divMul[$: P, T]: P[Prog] =
			P(accessor ~ (CharIn("*/%").! ~/ accessor).rep).map {
				case (left: Prog, ops: Seq[(String, Prog)]) =>
					ops.foldLeft(left):
						case (acc, ("*", r)) => op_*(acc, r)
						case (acc, ("/", r)) => op_/(acc, r)
						case (acc, ("%", r)) => op_%(acc, r)
						case _ => throw new Exception("unreachable")
			}

		def additionSubtraction[$: P]: P[Prog] =
			P(divMul ~ (CharIn("+\\-").! ~/ divMul).rep).map {
				case (left: Prog, ops: Seq[(String, Prog)]) =>
					ops.foldLeft(left):
						case (acc, ("+", r)) => op_+(acc, r)
						case (acc, ("-", r)) => op_-(acc, r)
						case _ => throw new Exception("unreachable")
			}

		def comparison[$: P]: P[Prog] =
			P(additionSubtraction ~ (("<=" | "<" | ">=" | ">" | "==" | "!=").! ~/ additionSubtraction).rep).map {
				case (left: Prog, ops: Seq[(String, Prog)]) =>
					ops.foldLeft(left):
						case (acc, ("<", r))  => op_<(acc, r)
						case (acc, ("<=", r)) => op_<=(acc, r)
						case (acc, (">", r))  => op_>(acc, r)
						case (acc, (">=", r)) => op_>=(acc, r)
						case (acc, ("==", r)) => op_===(acc, r)
						case (acc, ("!=", r)) => op_!==(acc, r)
						case _ => throw new Exception("unreachable")
			}

		def andOr[$: P]: P[Prog] =
			P(comparison ~ (("&&" | "||" | "&" | "|").! ~/ comparison).rep).map {
				case (left: Prog, ops: Seq[(String, Prog)]) =>
					ops.foldLeft(left):
						case (acc, ("&" | "&&", r)) => op_&(acc, r)
						case (acc, ("|" | "||", r)) => op_|(acc, r)
						case _ => throw new Exception("unreachable")
			}

		def typeName[$: P]: P[String] = P(validName | "(" ~ typeName ~ ("," ~ typeName).rep ~ ")").!
		def typeAnnotation[$: P]: P[Option[String]] = P((":" ~ typeName).?)
		def checkAnnotation(annotation: Option[String], tpe: Type[?])(using P[?]): Unit =
			annotation.filterNot(a => resolveType(a).exists(_.name == tpe.name)).foreach: a =>
				Fail(s"Expected type $a, got ${tpe.name}")

		def letStmt[$: P]: P[Prog] =
			P(`let` ~ validName ~ typeAnnotation ~ "=" ~ statement).flatMap:
				case (name, annotation, value) =>
					checkAnnotation(annotation, value.`type`)
					given Type[value.T] = value.`type`
					Try(ctx.addVariable(name, value.`type`.name)) match
						case scala.util.Success(_) => Pass(Program.addVar(name, value.program).prog)
						case scala.util.Failure(ex) => Fail(ex.getMessage)

		// Destructuring binding: `var (a, b, c) = <tuple-expr>`. The tuple is stored in a fresh
		// temp variable and each name is bound to the corresponding element.
		def letTupleStmt[$: P]: P[Prog] =
			P(`let` ~ "(" ~/ validName ~ ("," ~ validName).rep(1) ~ ")" ~ "=" ~ statement).flatMap:
				case (n1, ns, value) =>
					val names = n1 +: ns.toList
					Type.elementTypes(value.`type`) match
						case Some(types) if types.size == names.size =>
							val tmpName = s"$$tup$tmpCounter"
							tmpCounter += 1
							Try {
								ctx.addVariable(tmpName, value.`type`.name)
								names.zip(types).foreach((nm, t) => ctx.addVariable(nm, t.name))
							} match
								case scala.util.Success(_) =>
									given Type[value.T] = value.`type`
									val readTmp: Program[value.T] = Program.variable[value.T](tmpName)
									val binds = names.zip(types).zipWithIndex.map:
										case ((nm, t), idx) => Program.addVar(nm, Program.tupleAt(readTmp, idx, t))(using t)
									val full = binds.foldLeft[Program[Unit]](Program.addVar(tmpName, value.program))(_ *> _)
									Pass(Prog(full))
								case scala.util.Failure(ex) => Fail(ex.getMessage)
						case Some(types) => Fail(s"Pattern binds ${names.size} names but value is a ${types.size}-tuple")
						case None        => Fail(s"Cannot destructure non-tuple type ${value.`type`.name}")

		def assignStmt[$: P]: P[Prog] =
			P(validName ~ "=" ~ statement).flatMap:
				case (name, value) =>
					given Type[value.T] = value.`type`
					ctx.getVariableType(name) match
						case Some(tpe) =>
							resolveType(tpe) match
								case Some(t) if t.name == value.`type`.name =>
									Pass(Program.setVar(name, value.program).prog)
								case Some(_) => Fail(s"Type mismatch in assignment to $name: expected $tpe, got ${value.`type`.name}")
								case None    => Fail(s"Unsupported variable type: $tpe")
						case None    => Fail(s"Undefined variable: $name")

		def funInterface[$: P]: P[(String, String, String)] =
			P(`def` ~ validName ~ "(" ~ validName ~ ":" ~ typeName ~ ")").flatMap:
				case (funName, argName, argType) =>
					ctx = ctx.nest()
					Try(ctx.addVariable(argName, argType)) match
						case scala.util.Success(_) => Pass((funName, argName, argType))
						case scala.util.Failure(ex) => Fail(ex.getMessage)


		def funDef[$: P]: P[Prog] =
			P(funInterface ~ typeAnnotation ~ "=" ~ statement).flatMap:
				case (funName, argName, argType, annotation, body) =>
					checkAnnotation(annotation, body.`type`)
					// The body has been parsed with the argument in scope; pop that scope so the
					// function name is registered in the enclosing scope (and stays callable later).
					ctx = ctx.unNest()
					resolveType(argType) match
						case Some(t) =>
							given Type[body.T] = body.`type`
							given Type[t.TypeOf] = t
							Try(ctx.addVariable(funName, s"${argType} => ${body.`type`.name}")) match
								case scala.util.Success(_) =>
									Pass(Program.addFunction[t.TypeOf, body.T](funName, argName, body.program).prog)
								case scala.util.Failure(ex) => Fail(ex.getMessage)
						case None => Fail(s"Unsupported function argument type: $argType")

		def funCall[$: P]: P[Prog] =
			P(validName ~~ openCall ~ statement ~ ("," ~ statement).rep ~ ")").flatMap:
				case (funName, first, rest) =>
					val args = first +: rest.toList
					ctx.getVariableType(funName) match
						case Some(tpe) if tpe.contains("=>") =>
							val Array(argType, returnType) = tpe.split("=>").map(_.trim)
							resolveType(argType).map(at => (at, ParsingOps.argument(args, at))) match
								case Some((at, arg)) if at.name == arg.`type`.name =>
									resolveType(returnType) match
										case Some(rt) =>
											val a = arg.program.asInstanceOf[Program[at.TypeOf]] // safe due to the type check above
											P.current.map(_ => Program.callFunction[at.TypeOf, rt.TypeOf](funName, a)(using at, rt).prog(using rt))
										case None => Fail(s"Unsupported function return type: $returnType")
								case Some((_, arg)) => Fail(s"Function $funName expects argument of type $argType, got ${arg.`type`.name}")
								case None => Fail(s"Unsupported function argument type: $argType")
						case Some(_) => Fail(s"$funName is not a function")
						case None if funName == "abs" && rest.isEmpty => Pass(op_abs(first))
						case None    => Fail(s"Undefined function: $funName")

		def ifStmt[$: P]: P[Prog] =
			P(`if` ~ statement ~ `then`.? ~ statement ~ `else` ~ statement).map:
				case (cond, thenp, elsep) => opIf(cond, thenp, elsep)

		def repeatUntil[$: P]: P[Prog] =
			P(`repeat` ~ statement ~ `until` ~ statement).map:
				case (action, condition) =>
					Program.repeatUntil(action.program)(condition.unsafe[Boolean]).prog(using action.`type`)

		def whileDo[$: P]: P[Prog] =
			P(`while` ~ statement ~ `do`.? ~ statement).map:
				case (condition, action) => Program.whileDo(condition.unsafe[Boolean])(action.program).prog

		def statement[$: P]: P[Prog] = P(ifStmt | repeatUntil | whileDo | letTupleStmt | letStmt | assignStmt | funDef | andOr)

		def doNesting[A](b: => A): A =
			ctx = ctx.nest()
			val result = b
			ctx = ctx.unNest()
			result

		def block[$: P]: P[Prog] = doNesting(
			P("{" ~ statement ~ (Semi.? ~ statement).rep ~ "}").map:
				case (first: Prog, rest: Seq[Prog]) =>
					rest.foldLeft(first)((acc, p) => acc.program.*>(p.program).prog(using p.`type`)).nest
		)

		def prog[$: P]: P[Prog] = P(Semi.? ~ statement ~ (Semi.? ~ statement).rep ~ End).map:
			case (first: Prog, rest: Seq[Prog]) =>
				rest.foldLeft(first)((acc, p) => acc.program.*>(p.program).prog(using p.`type`))

		Try(parse(s, prog(using _), verboseFailures = true) match
			case f: Parsed.Failure => Left(f.longMsg)
			case s @ Parsed.Success(value, index) => Right(value)
		).toEither.left.map(_.getMessage).flatten
	}
}
