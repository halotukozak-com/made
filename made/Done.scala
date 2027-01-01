package halotukozak.made

// no capture checking: `Done.Handlers` holds function types, which get fresh capture sets on every recheck, and then
// `materializeTo` does not typecheck in a capture checked file

import scala.annotation.{implicitNotFound, publicInBinary, tailrec}
import scala.quoted.*
import scala.NamedTuple.{AnyNamedTuple, NamedTuple}
import halotukozak.*
import halotukozak.commons.*

/**
 * A by-name parameter `=> A` of an operation, as a by-name type cannot be a part of the named tuple of
 * arguments. It is evaluated each time it is applied.
 */
type ByName[A] = () => A

/** The handler of a `var`, see [[DoneOperation.Variable]]. */
type Var[A] = (get: () => A, set: A => Unit)

/**
 * Mirror for operation-centric types, describing the methods and fields of a type `T`
 * as a tuple of [[DoneOperation]]s.
 *
 * While [[Made]] models a type by its constructor parameters or subtypes, `Done` models
 * it by its members: each `val`, `def`, or field becomes an operation whose input
 * parameters and output type are captured at the type level. This makes `Done` suited to
 * describing services, RPC interfaces, enums with behavior, and other types where the API
 * surface (rather than the data shape) is what matters.
 *
 * @example
 * {{{
 * import halotukozak.made.*
 *
 * trait Service:
 *   def ping(message: String): Boolean
 *   def version: Int
 *
 * val done: Done.Of[Service] = Done.derived[Service]
 * // done type members:
 * //   type Type = Service
 * //   type Label = "Service"
 * //   type Metadata = EmptyTuple
 * //   type Operations = DoneOperation { ... "ping" ... } *: DoneOperation { ... "version" ... } *: EmptyTuple
 * }}}
 *
 * @see [[DoneOperation]]
 * @see [[InputElem]]
 * @see [[Done.derived]]
 */
sealed trait Done:
  /** The mirrored type `T`. */
  type Type

  /** The simple name of `T` (or the override provided by `@name`). */
  type Label <: String

  /**
   * Annotation metadata on `T`, represented as a [[Tuple]] of `Meta @ann` entries. When no
   * `MetaAnnotation` annotations are present, `Metadata = EmptyTuple`. When annotations are
   * present, `Metadata` becomes `(Meta @Ann1, Meta @Ann2, ...)`.
   */
  type Metadata <: Tuple

  /** Tuple of [[DoneOperation]] subtypes, one per field or method of `T`. */
  type Operations <: Tuple

  def operations: Operations

  /**
   * The handlers [[materializeTo]] takes, one per overridable operation, or `Nothing` if `T` cannot be
   * materialized.
   */
  type Handlers <: Tuple

  /** Path-dependent evidence that [[Metadata]] is a tuple of `Meta` entries. */
  inline given Metadata containsOnly Meta = containsOnly.refl

  /** Path-dependent evidence that [[Operations]] is a tuple of [[DoneOperation]]s. */
  inline given Operations containsOnly DoneOperation = containsOnly.refl

/**
 * Element representing a single operation (field or method) in a [[Done]] mirror.
 *
 * Each entry in [[Done.Operations]] is a `DoneOperation` describing one member of the
 * mirrored type: its label, metadata, input parameters, and output type. Methods with
 * multiple parameter lists are flattened into a single [[InputElems]] tuple.
 *
 * @see [[Done]]
 * @see [[InputElem]]
 */
sealed trait DoneOperation:
  type Type

  /** The member name (or the override provided by `@name`). */
  type Label <: String

  /**
   * Annotation metadata on the member, represented as a [[Tuple]] of `Meta @ann` entries.
   * `EmptyTuple` when no `MetaAnnotation` annotations are present.
   */
  type Metadata <: Tuple

  /** Tuple of [[InputElem]] subtypes describing the operation's parameters, in declaration order. */
  type InputElems <: Tuple

  /**
   * The upper bounds of the method's type parameters, `EmptyTuple` for a member without them.
   * [[InputElems]] and [[OutputType]] of a polymorphic method are its signature at these bounds.
   * A polymorphic method is a [[DoneOperation.Generic]].
   */
  type TypeParams <: Tuple

  /** `true` for a `var`, see [[DoneOperation.Variable]]. */
  type IsVar <: Boolean

  /**
   * `false` for a member no implementation can or should replace: a `final` or `inline` one and a concrete `given`.
   * [[materializeTo]] takes no handler for it.
   */
  type Overridable <: Boolean

  /**
   * Per-parameter-list arities, as a tuple of singleton `Int` types. Distinguishes method shapes
   * that [[InputElems]] alone cannot:
   *   - no-parens `def f` / `val`  => `EmptyTuple` (zero param lists)
   *   - empty-parens `def f()`     => `0 *: EmptyTuple` (one empty param list)
   *   - `def f(a)(b, c)`           => `1 *: 2 *: EmptyTuple`
   * [[InputElems]] stays flattened; `ParamLists` records the list boundaries so dispatch can
   * reconstruct them. (Phase 1 representation; full tuple-of-tuples is deferred.)
   */
  type ParamLists <: Tuple

  final type Args = Tuple.Map[InputElems, InputElem.ExtractOf]

  def inputElems: InputElems

  /** Path-dependent evidence that [[Metadata]] is a tuple of `Meta` entries. */
  inline given Metadata containsOnly Meta = containsOnly.refl

  /** Path-dependent evidence that [[InputElems]] is a tuple of [[InputElem]]s. */
  inline given InputElems containsOnly InputElem = containsOnly.refl

  /** The enclosing type that declares this operation — equals [[Done.Type]] of the parent [[Done]] mirror. */
  type OuterType

  /**
   * The instances [[apply]] accepts: [[OuterType]] itself, or `Nothing` for an abstract member
   * that is private or protected, which can be implemented but not called.
   */
  type Receiver <: OuterType

  /** The return type of the operation. */
  type OutputType

  /**
   * Invokes the underlying member on an instance of the enclosing type.
   *
   * Arguments in `args` correspond positionally to [[InputElems]] (multiple parameter
   * lists are flattened). Each argument is unboxed via `asInstanceOf` to its declared
   * parameter type, so supplying a value of the wrong type will fail at runtime.
   * A polymorphic method is called with its [[TypeParams]] as type arguments, see
   * [[DoneOperation.Generic.bind]] to choose them.
   *
   * @param outer the instance on which to invoke the member
   * @param args  the positional arguments, in [[InputElems]] order
   */
  def apply(outer: Receiver, args: Args): OutputType

object DoneOperation:
  type Of[T] = DoneOperation { type OuterType = T }
  type Invocable[T] = DoneOperation { type OuterType = T; type Receiver = T }
  type WithOutput[O] = DoneOperation { type OutputType = O }
  type WithElems[IE <: Tuple] = DoneOperation { type InputElems = IE }
  type ExtractOf[X /* <: DoneOperation */ ] = X match
    case DoneOperation.Of[t] => t
  type ExtractOutput[Op] = Op match
    case WithOutput[o] =>
      o match
        case Unit => Any
        case _ => o
  type ExtractInputElems[Op] <: Tuple = Op match
    case WithElems[ie] => ie
  type WithTypeParams[TP <: Tuple] = DoneOperation { type TypeParams = TP }
  type ExtractTypeParams[Op] <: Tuple = Op match
    case WithTypeParams[tp] => tp
  type WithHandler[H] = Generic { type Handler = H }
  type ExtractHandler[Op] = Op match
    case WithHandler[h] => h
  type WithIsVar[V <: Boolean] = DoneOperation { type IsVar = V }
  type ExtractIsVar[Op] <: Boolean = Op match
    case WithIsVar[v] => v
  type WithOverridable[V <: Boolean] = DoneOperation { type Overridable = V }
  type IsOverridable[Op] <: Boolean = Op match
    case WithOverridable[v] => v

  /** A `var`: [[apply]] reads it and [[set]] writes it. */
  trait Variable extends EmptyApply:
    self: DoneOperation { type Args = EmptyTuple } =>

    def set(outer: Receiver, value: OutputType): Unit

  /** An operation backed by a method with type parameters. */
  trait Generic extends DoneOperation:
    /**
     * The function type of the method, with adjacent parameter lists flattened into one named
     * tuple, e.g. `[A] => (args: (a: A)) => A` for `def id[A](a: A): A` and
     * `(args: (a: Int)) => [B] => (args: (b: B)) => B` for `def f(a: Int)[B](b: B): B`.
     */
    type Handler

    /** The method of `outer` as a function, to call it with chosen type arguments. */
    def bind(outer: Receiver): Handler

  /**
   * Mix-in providing an ergonomic `apply(outer, arg)` shortcut for operations with exactly
   * one input. The self-type refinement requires the mixing class to have
   * `Args = Arg *: EmptyTuple`.
   */
  trait SingleApply extends DoneOperation:
    self: DoneOperation { type Args = Arg *: EmptyTuple } =>
    type Arg

    final def apply(outer: Receiver, arg: Arg): OutputType = this.apply(outer, arg *: EmptyTuple)

  /**
   * Mix-in providing an ergonomic `apply(outer)` shortcut for parameterless operations.
   * The self-type refinement requires the mixing class to have `Args = EmptyTuple`.
   */
  trait EmptyApply extends DoneOperation:
    self: DoneOperation { type Args = EmptyTuple } =>

    final def apply(outer: Receiver): OutputType = this.apply(outer, EmptyTuple)

/**
 * Element representing a single input parameter of a [[DoneOperation]].
 *
 * Carries the parameter's type, label, and annotation metadata.
 *
 * @see [[DoneOperation]]
 * @see [[Done]]
 */
sealed trait InputElem:
  /** The parameter's type. */
  type Type

  /** The parameter's name (or the override provided by `@name`). */
  type Label <: String

  /**
   * Annotation metadata on the parameter, represented as a [[Tuple]] of `Meta @ann` entries.
   * `EmptyTuple` when no `MetaAnnotation` annotations are present. Currently always
   * `EmptyTuple` — parameter annotations are not yet captured by [[Done.derived]].
   */
  type Metadata <: Tuple

  /** Path-dependent evidence that [[Metadata]] is a tuple of `Meta` entries. */
  inline given Metadata containsOnly Meta = containsOnly.refl

object InputElem:
  type Of[T] = InputElem { type Type = T }
  type LabelOf[l <: String] = InputElem { type Label = l }
  type ExtractOf[X /* <: InputElem */ ] = X match
    case InputElem.Of[t] => t
  type ExtractLabel[E] <: String = E match
    case LabelOf[l] => l
  type OuterOf[T] = InputElem { type OuterType = T }

object Done:

  /** Evidence that the tuple `Found` holds the handlers `Expected` of the operations `Ops`. */
  @implicitNotFound(
    "Handler tuple mismatch for target operations ${Ops}.\n" + "  Found:    ${Found}\n" + "  Expected: ${Expected}\n" +
      "Each operation needs one handler (in declaration order):\n" + "  • parameterless op  → () => OutType\n" +
      "  • var               → (get = () => OutType, set = OutType => Unit)\n" +
      "  • parametric op     → (p1: T1, p2: T2, ...) => OutType  (named-tuple argument)\n" +
      "  • polymorphic op    → [A] => (args: (p1: A, ...)) => OutType",
  )
  opaque type ValidHandlers[Ops <: Tuple, Expected <: Tuple, Found <: Tuple] = Null
  object ValidHandlers:
    def refl[Ops <: Tuple, Expected <: Tuple, Found <: Tuple]: ValidHandlers[Ops, Expected, Found] = null
    given [Ops <: Tuple, S <: Tuple, H <: Tuple](using H <:< S): ValidHandlers[Ops, S, H] = refl

    // lets the macro explain why the type cannot be materialized
    given refused[Ops <: Tuple, H <: Tuple]: ValidHandlers[Ops, Nothing, H] = refl
  type Of[T] = Done { type Type = T }

  /**
   * Maps a tuple of [[DoneOperation]]s to the corresponding tuple of handler function types.
   * Each operation with no parameters maps to `() => OutputType`; each operation with
   * parameters maps to `(p1: T1, p2: T2, ...) => OutputType` (a named-tuple function).
   * A [[DoneOperation.Generic]] maps to its polymorphic [[DoneOperation.Generic.Handler]].
   */
  // matching on type members, as a match type cannot prove refinements disjoint
  type HandlerOf[Op] = DoneOperation.ExtractIsVar[Op] match
    case true => Var[DoneOperation.ExtractOutput[Op]]
    case false => DefHandlerOf[Op]

  type DefHandlerOf[Op] = DoneOperation.ExtractTypeParams[Op] match
    case EmptyTuple => MonomorphicHandlerOf[Op]
    case _ *: _ => DoneOperation.ExtractHandler[Op]

  type MonomorphicHandlerOf[Op] = DoneOperation.ExtractInputElems[Op] match
    case EmptyTuple => () => DoneOperation.ExtractOutput[Op]
    case _ =>
      NamedTuple[
        Tuple.Map[DoneOperation.ExtractInputElems[Op], InputElem.ExtractLabel],
        Tuple.Map[DoneOperation.ExtractInputElems[Op], InputElem.ExtractOf],
      ] => DoneOperation.ExtractOutput[Op]

  type HandlersOf[Ops <: Tuple] = Tuple.Map[Tuple.Filter[Ops, DoneOperation.IsOverridable], HandlerOf]

  /**
   * Type-safe entry point for [[DoneOperation.apply]] — enforces at compile time
   * that `op` was derived from the same mirror (its [[DoneOperation.OuterType]]
   * equals the mirror's [[Done.Type]]).
   */
  extension [T](done: Done.Of[T])
    def invoke(
      op: DoneOperation { type OuterType = T },
      target: op.Receiver,
      args: op.Args,
    ): op.OutputType = op.apply(target, args)

  /**
   * Derives a [[Done]] mirror for `T` at compile time.
   *
   * Each field member and declared method of `T` becomes a [[DoneOperation]] in the
   * resulting [[Done.Operations]] tuple. Methods with multiple parameter lists are
   * flattened into a single [[DoneOperation.InputElems]] tuple.
   *
   * A method with type parameters becomes a [[DoneOperation.Generic]]. Higher-kinded type
   * parameters, type parameters with bounds referring to each other or to themselves, and
   * parameter or result types of such a method that depend on a parameter are compile errors.
   *
   * A by-name parameter `=> A` is an [[InputElem]] of type [[ByName]], so a handler or a caller of
   * [[DoneOperation.apply]] passes a thunk, evaluated each time the method uses the parameter.
   *
   * Concrete private and protected members (also qualified, such as `private[pkg]`) are left
   * out. Abstract protected and qualified
   * private members are included, as an implementation of `T` has to provide them, but
   * their [[DoneOperation.Receiver]] is `Nothing`, so they cannot be invoked.
   *
   * @see [[Done]]
   * @see [[DoneOperation]]
   * @see [[InputElem]]
   */
  transparent inline given derived[T]: Done.Of[T] = ${ derivedImpl[T] }

  // $COVERAGE-OFF$
  @publicInBinary private[made] def derivedImpl[T: Type](using quotes: Quotes): Expr[Done.Of[T]] = {
    import quotes.reflect.*

    val tTpe = TypeRepr.of[T]
    val tSymbol = tTpe.typeSymbol

    def refuse(reason: String) = report.errorAndAbort(s"Cannot derive Done for ${tTpe.show}: $reason")

    if tSymbol.flags.is(Flags.Opaque) then refuse("the type is opaque here")
    if defn.isTupleClass(tSymbol) then refuse("a tuple has no operations of its own")
    tTpe match
      case AppliedType(_, args) if args.exists { case _: TypeBounds => true; case _ => false } =>
        refuse("a wildcard type argument leaves the types of the members unknown")
      case _ => ()

    def invokeExpr[Out: Type](
      member: Symbol,
      clauses: List[Either[PolyType, MethodType]],
      outer: Expr[T],
      args: Expr[Tuple],
    )(using Quotes,
    ): Expr[Out] = {
      def argument(tpe: TypeRepr, idx: Int): Term =
        val element = '{ $args.productElement(${ Expr(idx) }) }
        tpe match
          case ByNameType(underlying) =>
            underlying.asType match
              case '[t] => '{ $element.asInstanceOf[() => t].apply() }.asTerm
          case _ =>
            tpe.asType match
              case '[t] => '{ $element.asInstanceOf[t] }.asTerm

      val (applied, _) = clauses.foldLeft((outer.asTerm.select(member): Term, 0)):
        case ((term, idx), Left(poly)) => (term.appliedToTypes(poly.paramTypes.map(upperBound)), idx)
        case ((term, idx), Right(_)) =>
          // as seen from `outer`: a type nested in `T` depends on the instance
          val method = term.tpe.widenTermRefByName match
            case method: MethodType => method
            case _ => wontHappen
          val arguments = method.paramTypes.zipWithIndex.map((tpe, i) => argument(tpe, idx + i))
          (term.appliedToArgs(arguments), idx + arguments.size)
      applied.asExprOf[Out]
    }

    def upperBound(bounds: TypeRepr): TypeRepr = bounds match
      case TypeBounds(_, hi) => hi
      case other => other

    def checkTypeParams(member: Symbol, tpe: TypeRepr): Unit =
      def refuse(reason: String) =
        report.errorAndAbort(s"Cannot derive Done for ${tTpe.show}: method ${member.name} $reason")
      def go(tpe: TypeRepr, polys: List[TypeRepr], methods: List[TypeRepr]): Unit = deepRecursive:
        tpe match
          case poly @ PolyType(_, bounds, result) =>
            val inner = poly :: polys
            bounds.foreach:
              case TypeBounds(_, TypeLambda(_, _, _)) => refuse("has a higher-kinded type parameter")
              case bound =>
                if refersToParam(bound, inner.contains) then
                  refuse("has a type parameter whose bound refers to a type parameter of the method")
                if refersToParam(bound, methods.contains) then refuse("has a type that depends on a parameter")
            go(result, inner, methods)
          case method @ MethodType(_, params, result) =>
            if params.exists(refersToParam(_, methods.contains)) then refuse("has a type that depends on a parameter")
            go(result, polys, method :: methods)
          case other => if refersToParam(other, methods.contains) then refuse("has a type that depends on a parameter")
      go(tpe, Nil, Nil)

    def tupleOf(types: List[TypeRepr]): TypeRepr = types.foldRight(TypeRepr.of[EmptyTuple]): (head, tail) =>
      TypeRepr.of[*:].appliedTo(List(head, tail))

    /** The type of the method's handler from `term`, which is the method applied to the preceding clauses. */
    def handlerType(term: Term): TypeRepr = {
      // the parameter lists up to the next type parameters, which become one function
      def values(term: Term, names: List[String], types: List[TypeRepr]): (args: Option[TypeRepr], result: TypeRepr) =
        term.tpe.widenTermRefByName match
          case MethodType(paramNames, paramTypes, _) =>
            values(
              term.appliedToArgs(paramNames.map(_ => '{ ??? }.asTerm)),
              names ++ paramNames,
              types ++ paramTypes.map(handlerParamType),
            )
          case next =>
            val result = next match
              case _: PolyType => handlerType(term)
              case tpe if tpe.widenByName =:= TypeRepr.of[Unit] => TypeRepr.of[Any]
              case tpe => tpe.widenByName
            val namesTpe = tupleOf(names.map(name => ConstantType(StringConstant(name))))
            (namesTpe.asType, tupleOf(types).asType).runtimeChecked match
              case ('[type n <: Tuple; n], '[type t <: Tuple; t]) =>
                (args = Option.when(names.nonEmpty)(TypeRepr.of[NamedTuple[n, t]]), result = result)

      def function(term: Term): TypeRepr =
        val (args, result) = values(term, Nil, Nil)
        result.asType match
          case '[r] =>
            args.map(_.asType) match
              case None => TypeRepr.of[() => r]
              case Some('[a]) => TypeRepr.of[a => r]
              case Some(_) => wontHappen

      term.tpe.widenTermRefByName match
        case poly: PolyType =>
          val applyTpe = PolyType(poly.paramNames)(
            _ => poly.paramTypes.map(_.asInstanceOf[TypeBounds]),
            applied =>
              // the `apply` of a polymorphic function type is a method, not a function
              val (args, result) =
                values(term.appliedToTypes(List.tabulate(poly.paramNames.size)(applied.param)), Nil, Nil)
              MethodType(args.toList.map(_ => "args"))(_ => args.toList, _ => result),
          )
          Refinement(TypeRepr.of[PolyFunction], "apply", applyTpe)
        case _ => function(term)
    }

    val mirrored =
      for
        member <- operationMembers(tTpe, refuse)
        if !isVarSetter(member)
        opTpe = tTpe.memberType(member).widen
        hasTypeParams = member.paramSymss.exists(_.exists(_.isType))
        _ = if hasTypeParams then checkTypeParams(member, opTpe)
        (clauses, resultTpe) = memberClauses(tTpe, member, _.paramTypes.map(upperBound))
      yield
        val accessible = isAccessible(member)
        val receiverTpe: Type[?] = if accessible then Type.of[T] else Type.of[Nothing]
        val typeArgs = clauses.flatMap:
          case Left(poly) => poly.paramTypes.map(upperBound)
          case Right(_) => Nil
        val params = clauses.flatMap:
          case Left(_) => Nil
          case Right(method) =>
            method.paramNames
              .zip(method.paramTypes)
              .map((name, tpe) => (name = stringToType(name), tpe = byNameAsThunk(tpe).asType))
        val outputTpe: Type[? <: AnyKind] = resultTpe.asType
        def call(outer: Expr[T], args: Expr[Tuple])(using Quotes): Expr[?] =
          // the compiler rejects a call to an inaccessible member also in generated code
          if !accessible then '{ throw new IllegalAccessError }
          else
            outputTpe match
              case '[o] => invokeExpr[o](member, clauses, outer, args)
        // whether each function of the handler takes arguments, a new one follows every type parameter clause
        val functions: List[Boolean] = clauses match
          case Nil => List(false)
          case _ =>
            clauses
              .foldLeft(List.empty[Option[Boolean]]):
                case (acc, Left(_)) => Some(false) :: acc
                case (current :: acc, Right(method)) =>
                  Some(current.contains(true) || method.paramNames.nonEmpty) :: acc
                case (Nil, Right(method)) => Some(method.paramNames.nonEmpty) :: Nil
              .reverse
              .flatten
        val overridableType: Type[? <: Boolean] = if isOverridable(member) then Type.of[true] else Type.of[false]
        val typeParamsType: Type[? <: Tuple] = traverseTypes(typeArgs.map(_.asType))
        // Term-param symbols of the member, flattened across param lists, aligned positionally
        // with the flattened `params` from `extract`. Empty for vals / no-parens defs.
        val paramSymsFlat = member.paramSymss.flatten.filterNot(_.isType)
        val inputElems = params
          .zip(paramSymsFlat)
          .map: (param, paramSym) =>
            (param.name, param.tpe, metaTypeOf(paramSym)) match
              case (
                    '[type inputLabel <: String; inputLabel],
                    '[inputTpe],
                    '[type paramMeta <: Tuple; paramMeta],
                  ) =>
                '{
                  InputElemImpl.asInstanceOf[
                    InputElem {
                      type Type = inputTpe
                      type Label = inputLabel
                      type Metadata = paramMeta
                    },
                  ]
                }
              case (_, _, _) => wontHappen
        // Per-param-list arities (term params only). `paramSymss` is `Nil` for no-parens
        // defs / vals and `List(Nil)` for an empty-parens `def f()`, so this faithfully
        // distinguishes the two shapes while keeping `InputElems` flattened.
        val paramListSizes: List[Int] = member.paramSymss.filterNot(_.exists(_.isType)).map(_.size)
        val paramListsType: Type[?] =
          paramListSizes
            .foldRight(TypeRepr.of[EmptyTuple]): (n, acc) =>
              TypeRepr.of[*:].appliedTo(List(ConstantType(IntConstant(n)), acc))
            .asType
        def handler: TypeRepr = {
          val result = if resultTpe =:= TypeRepr.of[Unit] then TypeRepr.of[Any] else resultTpe
          if member.flags.is(Flags.Mutable) then
            resultTpe.asType match
              case '[o] => TypeRepr.of[Var[o]]
          else if hasTypeParams then handlerType('{ null.asInstanceOf[T] }.asTerm.select(member))
          else
            result.asType match
              case '[r] =>
                if params.isEmpty then TypeRepr.of[() => r]
                else
                  val names = tupleOf(params.map(param => TypeRepr.of(using param.name)))
                  val types = tupleOf(params.map(param => handlerParamType(TypeRepr.of(using param.tpe))))
                  (names.asType, types.asType).runtimeChecked match
                    case ('[type n <: Tuple; n], '[type t <: Tuple; t]) => TypeRepr.of[NamedTuple[n, t] => r]
        }
        val handlerEntry = Option.when(isOverridable(member))(handler)
        val operation = (
          labelTypeOf(member, member.name),
          metaTypeOf(member),
          outputTpe,
          Expr.ofRefinedTuple(inputElems),
          paramListsType,
          receiverTpe,
          typeParamsType,
          overridableType,
        ).runtimeChecked match
          case (
                '[type opLabel <: String; opLabel],
                '[type opMeta <: Tuple; opMeta],
                '[outputTpe],
                '{ type inputElems <: Tuple; $inputElemsExpr: inputElems },
                '[type paramLists <: Tuple; paramLists],
                '[type receiver <: T; receiver],
                '[type typeParams <: Tuple; typeParams],
                '[type overridable <: Boolean; overridable],
              ) =>
            def generic: Expr[DoneOperation] = handlerType(
              '{ null.asInstanceOf[T] }.asTerm.select(member),
            ).asType match
              case '[handler] =>
                '{
                  new GenericDoneOperationImpl[T, outputTpe, inputElems, handler](
                    $inputElemsExpr,
                    ${ Expr(functions) },
                    (outer, args) => ${ call('{ outer }, '{ args }).asExprOf[outputTpe] },
                  ).asInstanceOf[
                    DoneOperation.Generic {
                      type Label = opLabel
                      type Metadata = opMeta
                      type InputElems = inputElems
                      type TypeParams = typeParams
                      type IsVar = false
                      type Overridable = overridable
                      type ParamLists = paramLists
                      type OuterType = T
                      type Receiver = receiver
                      type OutputType = outputTpe
                      type Handler = handler
                    },
                  ]
                }
            def monomorphic: Expr[DoneOperation] = params match
              case Nil =>
                '{
                  new EmptyDoneOperationImpl[T, outputTpe](outer =>
                    ${ call('{ outer }, '{ EmptyTuple }).asExprOf[outputTpe] },
                  ).asInstanceOf[
                    DoneOperation.EmptyApply {
                      type Label = opLabel
                      type Metadata = opMeta
                      type InputElems = inputElems
                      type TypeParams = EmptyTuple
                      type IsVar = false
                      type Overridable = overridable
                      type ParamLists = paramLists
                      type OuterType = T
                      type Receiver = receiver
                      type OutputType = outputTpe
                    },
                  ]
                }
              case (_, '[argT]) :: Nil =>
                '{
                  new SingleDoneOperationImpl[T, outputTpe, argT](
                    InputElemImpl.asInstanceOf[InputElem.Of[argT]] *: EmptyTuple,
                    (outer, args) => ${ call('{ outer }, '{ args }).asExprOf[outputTpe] },
                  ).asInstanceOf[
                    DoneOperation.SingleApply {
                      type Label = opLabel
                      type Metadata = opMeta
                      type InputElems = inputElems
                      type TypeParams = EmptyTuple
                      type IsVar = false
                      type Overridable = overridable
                      type ParamLists = paramLists
                      type OuterType = T
                      type Receiver = receiver
                      type OutputType = outputTpe
                      type Arg = argT
                    },
                  ]
                }
              case _ =>
                '{
                  new DoneOperationImpl[T, outputTpe, inputElems](
                    $inputElemsExpr,
                    (outer, args) => ${ call('{ outer }, '{ args }).asExprOf[outputTpe] },
                  ).asInstanceOf[
                    DoneOperation {
                      type Label = opLabel
                      type Metadata = opMeta
                      type InputElems = inputElems
                      type TypeParams = EmptyTuple
                      type IsVar = false
                      type Overridable = overridable
                      type ParamLists = paramLists
                      type OuterType = T
                      type Receiver = receiver
                      type OutputType = outputTpe
                    },
                  ]
                }
            def variable: Expr[DoneOperation] =
              '{
                new VarDoneOperationImpl[T, outputTpe](
                  outer => ${ call('{ outer }, '{ EmptyTuple }).asExprOf[outputTpe] },
                  (outer, value) =>
                    ${
                      if accessible then Assign('{ outer }.asTerm.select(member), '{ value }.asTerm).asExprOf[Unit]
                      else '{ throw new IllegalAccessError }
                    },
                ).asInstanceOf[
                  DoneOperation.Variable {
                    type Label = opLabel
                    type Metadata = opMeta
                    type InputElems = inputElems
                    type TypeParams = EmptyTuple
                    type IsVar = true
                    type Overridable = overridable
                    type ParamLists = paramLists
                    type OuterType = T
                    type Receiver = receiver
                    type OutputType = outputTpe
                  },
                ]
              }
            if member.flags.is(Flags.Mutable) then variable
            else if hasTypeParams then generic
            else monomorphic
        (operation, handlerEntry)

    val operations = mirrored.map(_._1)
    val handlersTuple =
      if refusalToMaterialize(tTpe.dealias).isDefined then TypeRepr.of[Nothing]
      else tupleOf(mirrored.flatMap(_._2))

    (
      labelTypeOf(
        tSymbol,
        componentsOf(tTpe).map(_.typeSymbol.name).mkString(" & ") match
          case _ if componentsOf(tTpe).sizeIs == 1 => nameOf[T]
          case joined => joined,
      ),
      metaTypeOf(tSymbol),
      Expr.ofRefinedTuple(operations),
      handlersTuple.asType,
    ).runtimeChecked match
      case (
            '[type label <: String; label],
            '[type meta <: Tuple; meta],
            '{ type operations <: Tuple; $operationsExpr: operations },
            '[type handlers <: Tuple; handlers],
          ) =>
        '{
          new DoneImpl[T, label, meta, operations]($operationsExpr).asInstanceOf[
            Done.Of[T] {
              type Label = label
              type Metadata = meta
              type Operations = operations
              type Handlers = handlers
            },
          ]
        }
  }
// $COVERAGE-ON$

// kept for binary compatibility: code compiled against 0.9.0 has inlined calls to `refl`
private[made] sealed trait ValidHandlers[Ops <: Tuple, Handlers <: Tuple]
private[made] object ValidHandlers:
  private val reusable = new ValidHandlers[EmptyTuple, EmptyTuple] {}

  def refl[Ops <: Tuple, Handlers <: Tuple]: ValidHandlers[Ops, Handlers] =
    reusable.asInstanceOf[ValidHandlers[Ops, Handlers]]

extension [Handlers <: Tuple](handlers: Handlers)
  /**
   * Synthesizes a `Target` instance from a tuple of per-operation handlers.
   * Each handler must match the corresponding overridable operation in [[Done.Operations]] order:
   * a no-parameter operation expects `() => OutputType`; a parametric operation expects
   * `(p1: T1, ...) => OutputType` (named-tuple function); a method with type parameters
   * expects a polymorphic function, see [[DoneOperation.Generic.Handler]]; a by-name parameter is a [[ByName]]; a `var` expects a [[Var]]. The handler of a `def` runs on every
   * call, the one of a `val` once, when the instance is created. [[Done.Handlers]] is the precise expected
   * type, and the tuple is checked against it at compile time via `<:<`.
   */
  transparent inline def materializeTo[Target: Done.Of as done](
    using Done.ValidHandlers[done.Operations, done.Handlers, Handlers],
  ): Target =
    ${ materializeImpl[Target, Handlers]('handlers) }

// $COVERAGE-OFF$
/** Why [[materializeTo]] cannot implement `tTpe`, which must be dealiased. */
private def refusalToMaterialize(using quotes: Quotes)(tTpe: quotes.reflect.TypeRepr): Option[String] =
  componentsOf(tTpe).iterator.flatMap(refusalToImplement(_)).nextOption()

/** The traits and classes of an intersection, a class first. Any other type is its own only component. */
private def componentsOf(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] = {
  import quotes.reflect.*
  def split(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match
    case AndType(left, right) => split(left) ++ split(right)
    case other => List(other)
  split(tpe).sortBy(_.typeSymbol.flags.is(Flags.Trait))
}

/**
 * The members of `tpe` which are operations. Members of an intersection with the same name and parameters are one
 * operation: the implemented one, or else the one whose result fits all of them.
 */
private def operationMembers(
  using quotes: Quotes,
)(
  tpe: quotes.reflect.TypeRepr,
  refuse: String => Nothing,
): List[quotes.reflect.Symbol] = {
  import quotes.reflect.*

  def parameters(member: Symbol) = tpe.memberType(member).widenByName match
    case MethodType(_, params, _) => params
    case _ => Nil

  def result(member: Symbol) =
    def go(tpe: TypeRepr): TypeRepr = tpe.widenByName match
      case MethodType(_, _, result) => go(result)
      case other => other
    go(tpe.memberType(member))

  def sameOperation(a: Symbol, b: Symbol) =
    val (first, second) = (parameters(a), parameters(b))
    a.name == b.name && first.sizeCompare(second) == 0 && first.lazyZip(second).forall(_ =:= _)

  def merge(group: List[Symbol]): Symbol =
    val concrete = group.filterNot(_.flags.is(Flags.Deferred))
    if concrete.sizeIs > 1 then refuse(s"${group.head.name} is implemented more than once")
    // only a `val` can implement a `val`
    val candidates = if concrete.nonEmpty then concrete else group.sortBy(member => !member.isValDef)
    candidates
      .find(candidate => group.forall(other => result(candidate) <:< result(other)))
      .getOrElse(refuse(s"members named ${group.head.name} have incompatible types"))

  componentsOf(tpe) match
    case List(single) => single.userDeclaredMembers
    case components =>
      components
        .flatMap(_.userDeclaredMembers)
        .distinct
        .foldLeft(List.empty[List[Symbol]]): (groups, member) =>
          groups.indexWhere(group => sameOperation(group.head, member)) match
            case -1 => groups :+ List(member)
            case i => groups.updated(i, groups(i) :+ member)
        .map(merge)
}

private def refusalToImplement(using quotes: Quotes)(tTpe: quotes.reflect.TypeRepr): Option[String] = {
  import quotes.reflect.*

  val targetSymbol = tTpe.typeSymbol
  def isImplementable = tTpe match
    case _: TypeRef | _: AppliedType => targetSymbol.isClassDef
    case _ => false

  def valueParams(cls: Symbol) = cls.primaryConstructor.paramSymss.flatten.filterNot(_.isType)

  def ofTrait = tTpe.baseClasses
    .find(base => base.flags.is(Flags.Trait) && valueParams(base).nonEmpty)
    .map(base => s"trait ${base.name} has parameters")

  def ofClass =
    if targetSymbol.flags.is(Flags.Final) then Some("only traits or non-final classes are supported")
    else if targetSymbol.primaryConstructor.flags.is(Flags.Private) then Some("class has a private constructor")
    else
      Option.when(valueParams(targetSymbol).nonEmpty)(
        s"class has constructor parameters (${valueParams(targetSymbol).map(_.name).mkString(", ")}), only parameterless classes or traits are supported",
      )

  // the implementation would need the same annotation, which the quotes API cannot add to a new symbol
  def ofTargetName =
    val targetName = TypeRepr.of[scala.annotation.targetName].typeSymbol
    tTpe.userDeclaredMembers
      .filter(isOverridable(_))
      .find(_.hasAnnotation(targetName))
      .map(member => s"method ${member.name} has a @targetName")

  if !isImplementable then Some("only a trait or a class can be implemented")
  // an implementation outside of the sealed hierarchy would break the exhaustivity of matches on it
  else if targetSymbol.flags.is(Flags.Sealed) then Some("sealed types cannot be implemented")
  else (if targetSymbol.flags.is(Flags.Trait) then ofTrait else ofClass).orElse(ofTargetName)
}

@publicInBinary private[made] def materializeImpl[Target: Type, Handlers <: Tuple: Type](
  handlers: Expr[Handlers],
)(using quotes: Quotes,
): Expr[Target] = {
  import quotes.reflect.*
  // the implementation extends the class behind an alias, not the alias
  val tTpe = TypeRepr.of[Target].dealias

  refusalToMaterialize(tTpe).foreach: reason =>
    report.errorAndAbort(s"Cannot materialize ${tTpe.show}: $reason")

  def refuse(reason: String) = report.errorAndAbort(s"Cannot materialize ${tTpe.show}: $reason")

  val members = operationMembers(tTpe, refuse).filter(isOverridable(_))

  val components = componentsOf(tTpe)
  // a class has to be the first parent, and `componentsOf` puts it first
  val parents =
    val inferred = components.map(Inferred(_))
    if components.head.typeSymbol.flags.is(Flags.Trait) then TypeTree.of[Object] :: inferred else inferred

  // a `val` can only be overridden by a `val`
  def decls(cls: Symbol): List[Symbol] = members.map: m =>
    // the compiler rejects `override` on the implementation of an abstract `var`
    val ofVar = m.flags.is(Flags.Mutable) || isVarSetter(m)
    val overrides = if ofVar then Flags.EmptyFlags else Flags.Override
    if m.isValDef && !m.flags.is(Flags.Mutable) then
      val flags = if m.flags.is(Flags.Lazy) then overrides | Flags.Lazy else overrides
      Symbol.newVal(cls, m.name, This(cls).tpe.memberType(m), flags, Symbol.noSymbol)
    else
      // the getter of a `var` is a parameterless method, not a value of its type
      val tpe = if m.isValDef then ByNameType(This(cls).tpe.memberType(m)) else This(cls).tpe.memberType(m)
      Symbol.newMethod(cls, m.name, tpe, overrides, Symbol.noSymbol)

  val clsSym = Symbol.newClass(
    Symbol.spliceOwner,
    Symbol.freshName("Materialized"),
    parents.map(_.tpe),
    decls,
    selfType = None,
  )

  // one handler per operation: the setter of a `var` shares the one of its getter
  val operations = members.filterNot(isVarSetter(_))

  def methodBody(argss: List[List[Tree]], member: Symbol): Expr[?] = {
    val setter = isVarSetter(member)
    // by symbol, as overloads share a name
    val index =
      if setter then operations.indexWhere(_.name == member.name.stripSuffix("_="))
      else operations.indexOf(member)
    // `argss` holds type and parameter clauses in the order of the member's signature
    val typeClauses = argss.iterator.collect:
      case (head: TypeTree) :: tail => head.tpe :: tail.collect { case t: TypeTree => t.tpe }
    val (clauses, resultTpe) = memberClauses(tTpe, member, _ => typeClauses.next())
    val valueClauses = argss.iterator.filterNot(_.headOption.exists { case _: TypeTree => true; case _ => false })

    /** Applies the next function of the handler, a new one follows every type parameter clause. */
    def applyFunction(function: Expr[Any], clauses: List[Either[PolyType, MethodType]]): Expr[Any] = {
      val (methods, rest) = clauses.span(_.isRight)
      val params = methods.collect { case Right(method) => method }.flatMap(m => m.paramNames.zip(m.paramTypes))
      val arguments = methods
        .flatMap(_ => valueClauses.next().collect { case t: Term => t })
        .zip(params)
        .map: (argument, param) =>
          // a handler takes a by-name parameter as a thunk, so that it decides when to evaluate it
          param._2 match
            case ByNameType(underlying) =>
              underlying.asType match
                case '[t] => '{ () => ${ argument.asExprOf[t] } }.asTerm
            // a tuple of a repeated type would make its `apply` variadic
            case AppliedType(constructor, List(element)) if constructor.typeSymbol == defn.RepeatedParamClass =>
              element.asType match
                case '[t] => '{ ${ argument.asExpr }.asInstanceOf[Seq[t]] }.asTerm
            case _ => argument

      // a polymorphic function erases to the same `FunctionN` as a monomorphic one, so both are cast alike
      val applied: Expr[Any] =
        if params.isEmpty then '{ $function.asInstanceOf[() => Any].apply() }
        else
          val names = params.map((name, _) => ConstantType(StringConstant(name)))
          val types = params.map((_, tpe) => handlerParamType(tpe))
          // there is no `TupleN` class for more than 22 elements
          def tupleType(elements: List[TypeRepr]) = elements.foldRight(TypeRepr.of[EmptyTuple]): (head, tail) =>
            TypeRepr.of[*:].appliedTo(List(head, tail))
          (tupleType(names).asType, tupleType(types).asType) match
            case ('[type names <: Tuple; names], '[type types <: Tuple; types]) =>
              val argsTuple = Expr.ofTupleFromSeq(arguments.map(_.asExpr))
              '{
                $function
                  .asInstanceOf[NamedTuple[names, types] => Any]
                  .apply($argsTuple.asInstanceOf[NamedTuple[names, types]])
              }
            case _ => wontHappen

      rest match
        case Nil => applied
        case _ :: next => applyFunction(applied, next)
    }

    // `handlers`' element `index` is read via `productElement` (a plain `Product` member every
    // tuple has), not via a `Handlers`-typed symbol lookup — so `Handlers` never needs to be a
    // concrete `TupleN`: an unreduced `Tuple.Map`-based type (e.g. `Done.HandlersOf[Ops]`) works
    // just as well as a caller-supplied literal tuple type.
    val value: Expr[Any] = '{ $handlers.productElement(${ Expr(index) }) }
    // the handler is not bound to a `val`, separation checking rejects the type it infers
    def variable[T: Type]: Expr[Any] =
      if !setter then '{ $value.asInstanceOf[Var[T]].get.apply() }
      else
        val assigned = valueClauses.next().collectFirst { case t: Term => t.asExprOf[T] }.getOrElse(wontHappen)
        '{ $value.asInstanceOf[Var[T]].set.apply($assigned) }

    val result =
      if setter || member.flags.is(Flags.Mutable) then
        val tpe = if setter then clauses.collect { case Right(method) => method.paramTypes }.flatten.head else resultTpe
        tpe.asType match
          case '[t] => variable[t]
      // the leading type parameter clause has no function before it
      else applyFunction(value, if clauses.headOption.exists(_.isLeft) then clauses.tail else clauses)
    // a `'[Unit]` pattern would also match `Nothing`
    if resultTpe =:= TypeRepr.of[Unit] then '{ $result: Unit }
    else
      // a type nested in `Target` is a different one in the implementation
      val implemented =
        if member.paramSymss.exists(_.exists(_.isType)) then resultTpe
        else memberClauses(This(clsSym).tpe, member, _ => wontHappen)._2
      implemented.asType match
        case '[o] => '{ $result.asInstanceOf[o] }
  }

  val memberDefs: List[Definition] = clsSym.declarations
    .filterNot(_.isClassConstructor)
    .zip(members)
    .map: (sym, member) =>
      def body(argss: List[List[Tree]]) = methodBody(argss, member).asTerm.changeOwner(sym)
      if sym.isValDef then ValDef(sym, Some(body(Nil)))
      else DefDef(sym, argss => Some(body(argss)))

  val clsDef = ClassDef(clsSym, parents, memberDefs)
  val instance = Typed(
    Apply(Select(New(TypeIdent(clsSym)), clsSym.primaryConstructor), Nil),
    TypeTree.of[Target],
  )
  Block(List(clsDef), instance).asExprOf[Target]
}
// $COVERAGE-ON$

@publicInBinary private[made] object InputElemImpl extends InputElem

private final class DoneImpl[T, L <: String, M <: Tuple, Ops <: Tuple](val operations: Ops) extends Done:
  type Type = T
  type Label = L
  type Metadata = M
  type Operations = Ops

private final class DoneOperationImpl[Outer, Out, IE <: Tuple](val inputElems: IE, invoke: (Outer, Tuple) => Out)
  extends DoneOperation:
  type OuterType = Outer
  type Receiver = Outer
  type OutputType = Out
  type InputElems = IE
  def apply(outer: Outer, args: Args): Out = invoke(outer, args.asInstanceOf[Tuple])

private final class GenericDoneOperationImpl[Outer, Out, IE <: Tuple, H](
  val inputElems: IE,
  functions: List[Boolean],
  invoke: (Outer, Tuple) => Out,
) extends DoneOperation.Generic:
  type OuterType = Outer
  type Receiver = Outer
  type OutputType = Out
  type InputElems = IE
  type Handler = H
  def apply(outer: Outer, args: Args): Out = invoke(outer, args.asInstanceOf[Tuple])
  def bind(outer: Outer): H =
    // a polymorphic function erases to the `FunctionN` of its value parameters
    def function(takesArgs: List[Boolean], args: Tuple): Any =
      def next(all: Tuple): Any = takesArgs match
        case _ :: (rest @ (_ :: _)) => function(rest, all)
        case _ => invoke(outer, all)
      if takesArgs.head then (more: Tuple) => next(args ++ more)
      else () => next(args)
    function(functions, EmptyTuple).asInstanceOf[H]

private final class VarDoneOperationImpl[Outer, Out](invoke: Outer => Out, assign: (Outer, Out) => Unit)
  extends DoneOperation.Variable:
  type OuterType = Outer
  type Receiver = Outer
  type OutputType = Out
  type InputElems = EmptyTuple
  val inputElems: EmptyTuple = EmptyTuple
  def apply(outer: Outer, args: Args): Out = invoke(outer)
  def set(outer: Outer, value: Out): Unit = assign(outer, value)

private final class EmptyDoneOperationImpl[Outer, Out](invoke: Outer => Out) extends DoneOperation.EmptyApply:
  type OuterType = Outer
  type Receiver = Outer
  type OutputType = Out
  type InputElems = EmptyTuple
  val inputElems: EmptyTuple = EmptyTuple
  def apply(outer: Outer, args: Args): Out = invoke(outer)

private final class SingleDoneOperationImpl[Outer, Out, ArgT](
  val inputElems: InputElem.Of[ArgT] *: EmptyTuple,
  invoke: (Outer, Tuple) => Out,
) extends DoneOperation.SingleApply:
  type OuterType = Outer
  type Receiver = Outer
  type OutputType = Out
  type Arg = ArgT
  type InputElems = InputElem.Of[ArgT] *: EmptyTuple
  def apply(outer: Outer, args: Args): Out = invoke(outer, args.asInstanceOf[Tuple])
