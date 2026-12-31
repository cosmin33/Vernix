package io.vernix

import Prog.prog

object ParsingOps:
	def op_+(l: Prog, r: Prog): Prog =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] + r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] + r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble + r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] + r.unsafe[Int].toDouble).prog
			case (Type.StringType, Type.StringType) => (l.unsafe[String] ++ r.unsafe[String]).prog
			case _ => throw new Exception(s"Cannot add types ${l.`type`.name} and ${r.`type`.name}")

	def op_-(l: Prog, r: Prog): Prog =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] - r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] - r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble - r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] - r.unsafe[Int].toDouble).prog
			case _ => throw new Exception(s"Cannot subtract types ${l.`type`.name} and ${r.`type`.name}")

	def op_*(l: Prog, r: Prog): Prog =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] * r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] * r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble * r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] * r.unsafe[Int].toDouble).prog
			case _ => throw new Exception(s"Cannot multiply types ${l.`type`.name} and ${r.`type`.name}")

	def op_/(l: Prog, r: Prog): Prog =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => l.unsafe[Int].quot(r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] / r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble / r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] / r.unsafe[Int].toDouble).prog
			case _ => throw new Exception(s"Cannot divide types ${l.`type`.name} and ${r.`type`.name}")

	def op_%(l: Prog, r: Prog): Prog =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] % r.unsafe[Int]).prog
			case _ => throw new Exception(s"Cannot compute remainder for types ${l.`type`.name} and ${r.`type`.name}")

	def op_<(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] < r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] < r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble < r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] < r.unsafe[Int].toDouble).prog
			case (Type.StringType, Type.StringType) => (l.unsafe[String] < r.unsafe[String]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_<=(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] <= r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] <= r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble <= r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] <= r.unsafe[Int].toDouble).prog
			case (Type.StringType, Type.StringType) => (l.unsafe[String] <= r.unsafe[String]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_>(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] > r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] > r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble > r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] > r.unsafe[Int].toDouble).prog
			case (Type.StringType, Type.StringType) => (l.unsafe[String] > r.unsafe[String]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_>=(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.IntType) => (l.unsafe[Int] >= r.unsafe[Int]).prog
			case (Type.DoubleType, Type.DoubleType) => (l.unsafe[Double] >= r.unsafe[Double]).prog
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble >= r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] >= r.unsafe[Int].toDouble).prog
			case (Type.StringType, Type.StringType) => (l.unsafe[String] >= r.unsafe[String]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_===(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble === r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] === r.unsafe[Int].toDouble).prog
			case _ if (l.`type`.name == r.`type`.name) =>
				given Type[l.T] = l.`type`
				(l.unsafe[l.T] === r.unsafe[l.T]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_!==(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.IntType, Type.DoubleType) => (l.unsafe[Int].toDouble !== r.unsafe[Double]).prog
			case (Type.DoubleType, Type.IntType) => (l.unsafe[Double] !== r.unsafe[Int].toDouble).prog
			case _ if (l.`type`.name == r.`type`.name) =>
				given Type[l.T] = l.`type`
				(l.unsafe[l.T] !== r.unsafe[l.T]).prog
			case _ => throw new Exception(s"Cannot compare types ${l.`type`.name} and ${r.`type`.name}")

	def op_&(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.BooleanType, Type.BooleanType) => (l.unsafe[Boolean] && r.unsafe[Boolean]).prog
			case _ => throw new Exception(s"Cannot apply & boolean operator on types ${l.`type`.name} and ${r.`type`.name}")

	def op_|(l: Prog, r: Prog): Prog.Aux[Boolean] =
		(l.`type`, r.`type`) match
			case (Type.BooleanType, Type.BooleanType) => (l.unsafe[Boolean] || r.unsafe[Boolean]).prog
			case _ => throw new Exception(s"Cannot apply | boolean operator on types ${l.`type`.name} and ${r.`type`.name}")

	def op_neg(a: Prog): Prog =
		a.`type` match
			case Type.IntType => a.unsafe[Int].neg.prog
			case Type.DoubleType => a.unsafe[Double].neg.prog
			case t => throw new Exception(s"Cannot negate type ${t.name}")

	def op_abs(a: Prog): Prog =
		a.`type` match
			case Type.IntType => a.unsafe[Int].abs.prog
			case Type.DoubleType => a.unsafe[Double].abs.prog
			case t => throw new Exception(s"Cannot take the absolute value of type ${t.name}")

	def op_not(a: Prog): Prog.Aux[Boolean] =
		a.`type` match
			case Type.BooleanType => (!a.unsafe[Boolean]).prog
			case t => throw new Exception(s"Cannot apply ! boolean operator on type ${t.name}")

	def op_toDouble(a: Prog): Prog.Aux[Double] =
		a.`type` match
			case Type.IntType => a.unsafe[Int].toDouble.prog
			case t => throw new Exception(s"Cannot convert type ${t.name} to Double")

	def op_len(a: Prog): Prog.Aux[Int] =
		a.`type` match
			case Type.StringType => a.unsafe[String].len.prog
			case t => throw new Exception(s"Cannot take the length of type ${t.name}")

	/** The argument of a function that takes `to`. Several arguments are one tuple, and an `Int` is also accepted
	  * as a `Double`. The result has another type than `to` when the arguments do not fit. */
	def argument(args: List[Prog], to: Type[?]): Prog =
		def widen(arg: Prog, to: Type[?]): Prog =
			if arg.`type` == Type.IntType && to == Type.DoubleType then op_toDouble(arg) else arg
		args match
			case List(arg) => widen(arg, to)
			case _ =>
				val types = Type.elementTypes(to).filter(_.size == args.size).getOrElse(args.map(_.`type`))
				tuple(args.zip(types).map(widen))

	def opIf(cond: Prog, ifTrue: Prog, ifFalse: Prog): Prog =
		cond.`type` match
			case Type.BooleanType =>
				if ifTrue.`type`.name == ifFalse.`type`.name then
					given Type[ifTrue.T] = ifTrue.`type`
					Program.ifElse(cond.unsafe[Boolean])(ifTrue.program, ifFalse.unsafe[ifTrue.T]).prog
				else
					throw new Exception(s"Cannot choose between types ${ifTrue.`type`.name} and ${ifFalse.`type`.name}")
			case _ => throw new Exception(s"Condition must be of type Boolean, not ${cond.`type`.name}")

	def repeatUntil(action: Prog, condition: Prog): Prog =
		condition.`type` match
			case Type.BooleanType => Program.repeatUntil(action.program)(condition.unsafe[Boolean]).prog(using action.`type`)
			case _ => throw new Exception(s"Condition must be of type Boolean, not ${condition.`type`.name}")

	def doWhile(condition: Prog, action: Prog): Prog.Aux[Unit] =
		condition.`type` match
			case Type.BooleanType => Program.whileDo(condition.unsafe[Boolean])(action.program).prog
			case _ => throw new Exception(s"Condition must be of type Boolean, not ${condition.`type`.name}")

	def tuple(parts: List[Prog]): Prog =
		val tupleType = Type.tupleTypeOf(parts.map(_.`type`))
		Prog.make(Program.tuple(parts.map(_.program)), tupleType)

	def tupleAccess(base: Prog, index: Int): Prog =
		Type.elementTypes(base.`type`) match
			case Some(types) if index >= 0 && index < types.size =>
				val elemType = types(index)
				Prog.make(Program.tupleAt(base.program, index, elemType), elemType)
			case Some(types) =>
				throw new Exception(s"Tuple ${base.`type`.name} has ${types.size} elements; cannot access ._${index + 1}")
			case None =>
				throw new Exception(s"Cannot access ._${index + 1} on non-tuple type ${base.`type`.name}")

end ParsingOps
