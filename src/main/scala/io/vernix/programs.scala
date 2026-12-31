package io.vernix

import cats.data.EitherT
import cats.{Defer, Eval, MonadThrow}
import io.circe.{Decoder, Encoder}
import io.circe.Codec as CirceCodec
import scala.util.Try

trait Program[A]:
	self =>
	def apply[F[_]: {Ops, Statements}]: F[A]
	def execute[F[_]: {Ops, MonadThrow, Defer}](initHeap: VarHeap = VarHeap.empty): F[A] =
		given Statements[F] = Statements.getStatement(initHeap)
		apply
	def evaluate(initHeap: VarHeap = VarHeap.empty): Either[Throwable, A] =
		Try(execute[[a] =>> EitherT[Eval, Throwable, a]](initHeap).value.value).toEither.flatten

	def len(using e: A =:= String): Program[Int] = new Program[Int]:
		def apply[F[_]: {Ops, Statements}]: F[Int] = Ops[F].len(e.substituteCo(self[F]))
	def toDouble(using e: A =:= Int): Program[Double] = new Program[Double]:
		def apply[F[_]: {Ops, Statements}]: F[Double] = Ops[F].toDouble(e.substituteCo(self[F]))
	def +(that: Program[A])(using Type[A], Numeric[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].add(self[F], that[F])
	def -(that: Program[A])(using Type[A], Numeric[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].sub(self[F], that[F])
	def *(that: Program[A])(using Type[A], Numeric[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].mul(self[F], that[F])
	def /(that: Program[A])(using Type[A], Fractional[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].div(self[F], that[F])
	def quot(that: Program[A])(using Type[A], Integral[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].quot(self[F], that[F])
	def %(that: Program[A])(using Type[A], Integral[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].mod(self[F], that[F])
	def neg(using Type[A], Numeric[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].neg(self[F])
	def abs(using Type[A], Numeric[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].abs(self[F])
	def ++(that: Program[String])(using e: A =:= String): Program[String] = new Program[String]:
		def apply[F[_]: {Ops, Statements}]: F[String] = Ops[F].concat(e.substituteCo(self[F]), that[F])
	def repeatUntil(condition: Program[Boolean]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].repeatUntil(self[F])(condition[F])
	def ifElse[B](ifTrue: Program[B], ifFalse: Program[B])(using e: A =:= Boolean): Program[B] = new Program[B]:
		def apply[F[_]: {Ops, Statements}]: F[B] = Ops[F].ifElse(e.substituteCo(self[F]))(ifTrue[F], ifFalse[F])
	def &&(that: Program[Boolean])(using e: A =:= Boolean): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].and(e.substituteCo(self[F]), that[F])
	def ||(that: Program[Boolean])(using e: A =:= Boolean): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].or(e.substituteCo(self[F]), that[F])
	def unary_!(using e: A =:= Boolean): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].not(e.substituteCo(self[F]))
	def ===(that: Program[A])(using Type[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].equals(self[F], that[F])
	def !==(that: Program[A])(using Type[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].notEquals(self[F], that[F])
	def <(that: Program[A])(using Type[A], Ordering[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].`<`(self[F], that[F])
	def <=(that: Program[A])(using Type[A], Ordering[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].`<=`(self[F], that[F])
	def >(that: Program[A])(using Type[A], Ordering[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].`>`(self[F], that[F])
	def >=(that: Program[A])(using Type[A], Ordering[A]): Program[Boolean] = new Program[Boolean]:
		def apply[F[_]: {Ops, Statements}]: F[Boolean] = Ops[F].`>=`(self[F], that[F])
	def leftEntuple[T <: Tuple](t: Program[T]): Program[A *: T] = new Program[A *: T]:
		def apply[F[_]: {Ops, Statements}]: F[A *: T] = Ops[F].leftEntuple(self[F], t[F])
	def rightEntuple[T <: NonEmptyTuple](t: Program[T]): Program[Tuple.Append[T, A]] = new Program[Tuple.Append[T, A]]:
		def apply[F[_]: {Ops, Statements}]: F[Tuple.Append[T, A]] = Ops[F].rightEntuple(t[F], self[F])
	def at[N <: Int & Singleton](n: N)(using A <:< NonEmptyTuple, Type[Tuple.Elem[A & NonEmptyTuple, N]]): Program[Tuple.Elem[A & NonEmptyTuple, N]] =
		new Program[Tuple.Elem[A & NonEmptyTuple, N]]:
			def apply[F[_]: {Ops, Statements}]: F[Tuple.Elem[A & NonEmptyTuple, N]] =
				Ops[F].tupleAt[A & NonEmptyTuple, Tuple.Elem[A & NonEmptyTuple, N]](self[F].asInstanceOf[F[A & NonEmptyTuple]], n)
	def nest: Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Statements[F].nest(self[F])
	def *>[B](that: Program[B]): Program[B] = new Program[B]:
		def apply[F[_]: {Ops, Statements}]: F[B] = Ops[F].*>(self[F], that[F])
object Program:
	def value[A: Type](v: A): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].value(v)
	// VarOps specific
	def variable[A: Type](name: String): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Statements[F].variable[A](name)
	def addVar[A: Type](name: String, value: Program[A]): Program[Unit] = new Program[Unit]:
		def apply[F[_]: {Ops, Statements}]: F[Unit] = Statements[F].addVar[A](name, value[F])
	def setVar[A: Type](name: String, value: Program[A]): Program[Unit] = new Program[Unit]:
		def apply[F[_]: {Ops, Statements}]: F[Unit] = Statements[F].setVar[A](name, value[F])
	def addFunction[A: Type, B: Type](name: String, argName: String, body: Program[B]): Program[Unit] = new Program[Unit]:
		def apply[F[_]: {Ops, Statements}]: F[Unit] = Statements[F].addFunction[A, B](name, argName, body[F])
	def callFunction[A: Type, B: Type](name: String, arg: Program[A]): Program[B] = new Program[B]:
		def apply[F[_]: {Ops, Statements}]: F[B] = Statements[F].callFunction[A, B](name, arg[F])
	def whileDo[A](condition: Program[Boolean])(action: Program[A]): Program[Unit] = new Program[Unit]:
		def apply[F[_]: {Ops, Statements}]: F[Unit] = Ops[F].whileDo(condition[F])(action[F])
	def repeatUntil[A](action: Program[A])(condition: Program[Boolean]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].repeatUntil(action[F])(condition[F])
	def ifElse[A](cond: Program[Boolean])(ifTrue: Program[A], ifFalse: Program[A]): Program[A] = new Program[A]:
		def apply[F[_]: {Ops, Statements}]: F[A] = Ops[F].ifElse(cond[F])(ifTrue[F], ifFalse[F])
	def emptyTuple: Program[EmptyTuple] = new Program[EmptyTuple]:
		def apply[F[_]: {Ops, Statements}]: F[EmptyTuple] = Ops[F].emptyTuple
	// Builds a tuple program from its element programs. Typed as `Program[Tuple]`; the caller
	// supplies the precise tuple `Type` (the elements' types are only known dynamically here).
	def tuple(parts: List[Program[?]]): Program[Tuple] = new Program[Tuple]:
		def apply[F[_]: {Ops, Statements}]: F[Tuple] =
			parts.foldRight[F[Tuple]](Ops[F].emptyTuple.asInstanceOf[F[Tuple]]) { (h, acc) =>
				Ops[F].leftEntuple[Any, Tuple](h.asInstanceOf[Program[Any]].apply[F], acc).asInstanceOf[F[Tuple]]
			}
	// Reads element `index` of a tuple program, typed by the supplied element `Type`.
	def tupleAt(t: Program[?], index: Int, elemType: Type[?]): Program[elemType.TypeOf] = new Program[elemType.TypeOf]:
		def apply[F[_]: {Ops, Statements}]: F[elemType.TypeOf] =
			Ops[F].tupleAt[NonEmptyTuple, elemType.TypeOf](t.asInstanceOf[Program[NonEmptyTuple]].apply[F], index)(using elemType)

	given [A](using Encoder[A], Decoder[A], Type[A]): CirceCodec[Program[A]] = ProgramCodec.programCodec
end Program

trait Prog:
	self =>
	type T
	def `type`: Type[T]
	def program: Program[T]
	def get[A](using eq: T =:= A): Program[A] = eq.substituteCo(program)
	def unsafe[A: Type]: Program[A] =
		if (Type[A].name == `type`.name) program.asInstanceOf[Program[A]]
		else throw new ClassCastException(s"Program is of type ${`type`.name}, not ${Type[A].name}")
	def nest: Prog = new Prog:
		type T = self.T
		val `type`: Type[T] = self.`type`
		val program: Program[T] = self.program.nest
object Prog:
	type Aux[A] = Prog { type T = A }
	def apply[A: Type](p: Program[A]): Prog.Aux[A] = new Prog:
		type T = A
		val `type`: Type[A] = summon
		val program: Program[A] = p
	/** Build a `Prog` from an existentially-typed program and its runtime `Type`. */
	def make(p: Program[?], t: Type[?]): Prog.Aux[t.TypeOf] = Prog(p.asInstanceOf[Program[t.TypeOf]])(using t)
	extension[T] (p: Program[T])
		def prog(using Type[T]): Prog.Aux[T] = Prog(p)

end Prog
