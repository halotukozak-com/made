package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.commons.{?:, ?>, deepRecursive, findOrNull, Maybe}
import halotukozak.*
import halotukozak.made.annotation.{name, repeated, AnnotationAggregate, MetaAnnotation}

import scala.annotation.{publicInBinary, tailrec, Annotation, StaticAnnotation}
import scala.collection.immutable.List
import scala.quoted.*

// $COVERAGE-OFF$
// like ValueOf but without the implicit search and boxing
inline private[made] def singleValueOf[T <: scala.Singleton]: T = ${ singleValueOfImpl[T] }

@publicInBinary private[made] def singleValueOfImpl[T <: scala.Singleton: Type](using quotes: Quotes): Expr[T] =
  import quotes.reflect.*
  val term = TypeRepr.of[T] match
    case ConstantType(c: Constant) => Literal(c)
    case tp: TypeRef if tp <:< TypeRepr.of[Unit] => Literal(UnitConstant())
    case n: TermRef => Ref(n.termSymbol)
    case ts: ThisType => This(ts.classSymbol.get)
    case tp => report.errorAndAbort(s"Unsupported singleton type: ${tp.show}")
  term.asExprOf[T]

private[made] def stringToType(str: String)(using quotes: Quotes): Type[? <: String] =
  import quotes.reflect.*
  ConstantType(StringConstant(str)).asType.asInstanceOf[Type[? <: String]]

private[made] def typeToString[S <: String: Type](using quotes: Quotes): S =
  import quotes.reflect.*
  TypeRepr.of[S] match
    case ConstantType(StringConstant(str)) => str.asInstanceOf[S]
    case _ => report.errorAndAbort(s"Unsupported singleton type: ${Type.show[S]}")

private[made] def traverseTypes(tpes: Iterable[Type[? <: AnyKind]])(using Quotes): Type[? <: Tuple] =
  val empty: Type[? <: Tuple] = Type.of[EmptyTuple]
  tpes.foldRight(empty):
    case ('[tpe], '[type acc <: Tuple; acc]) => Type.of[tpe *: acc]
    case (_, _) => wontHappen

private[made] def traverseTupleType(tpe: Type[? <: Tuple])(using Quotes): List[Type[? <: AnyKind]] = tpe match
  case '[EmptyTuple] => Nil
  case '[t *: ts] => Type.of[t] :: traverseTupleType(Type.of[ts])

// Compiler-synthesized accessor for a defaulted parameter (e.g. `op$default$1` for
// `def op(x: Int = 5)`). It carries no `Synthetic`/`Artifact` flag (confirmed via
// `Symbol.flags.show`: only `Flags.Method`), so it can't be filtered out by flags alone.
private[made] val DefaultParamAccessorName = """(.*)\$default\$(\d+)$""".r

private[made] def nameOf[T: Type](using quotes: Quotes): String =
  import quotes.reflect.*
  val tpe = TypeRepr.of[T]
  val termSym = tpe.termSymbol
  if termSym.isNoSymbol then tpe.typeSymbol.name else termSym.name

private[made] def reportOnDuplicates(labels: Seq[(label: String, original: String)])(using Quotes): Unit =
  import quotes.reflect.*
  labels
    .groupMap(_.label)(_.original)
    .foreach: (label, originals) =>
      if originals.sizeIs > 1 then report.error(s"${originals.mkString(", ")} have the same @name: $label")

/** The type of a parameter outside of a method signature, where `=> A` cannot be written. */
private[made] def byNameAsThunk(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  tpe match
    case ByNameType(underlying) => TypeRepr.of[halotukozak.made.ByName].appliedTo(underlying)
    case other => other

// there is no `TupleN` class for more than 22 elements, so tuple types are built from `*:`
private[made] def tupleOf(using quotes: Quotes)(types: List[quotes.reflect.TypeRepr]): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  types.foldRight(TypeRepr.of[EmptyTuple]): (head, tail) =>
    TypeRepr.of[*:].appliedTo(List(head, tail))

private[made] def namedTupleOf(
  using quotes: Quotes,
)(
  names: List[String],
  types: List[quotes.reflect.TypeRepr],
): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  TypeRepr
    .of[NamedTuple.NamedTuple]
    .appliedTo(List(tupleOf(names.map(name => ConstantType(StringConstant(name)))), tupleOf(types)))

/** `() => result`, or a function of the named tuple of the parameters. */
private[made] def functionType(
  using quotes: Quotes,
)(
  names: List[String],
  types: List[quotes.reflect.TypeRepr],
  result: quotes.reflect.TypeRepr,
): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  if names.isEmpty then TypeRepr.of[Function0].appliedTo(result)
  else TypeRepr.of[Function1].appliedTo(List(namedTupleOf(names, types), result))

// a handler takes a repeated parameter as a `Seq`
private[made] def handlerParamType(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  byNameAsThunk(tpe) match
    case AppliedType(constructor, List(element)) if constructor.typeSymbol == defn.RepeatedParamClass =>
      TypeRepr.of[Seq].appliedTo(element)
    case other => other

/**
 * The clauses of `member` on `tpe` and its result type. `typeArgs` instantiates each type parameter clause,
 * in order, so that the types that follow it refer to the returned types.
 */
private[made] def memberClauses(
  using quotes: Quotes,
)(
  tpe: quotes.reflect.TypeRepr,
  member: quotes.reflect.Symbol,
  typeArgs: quotes.reflect.PolyType => List[quotes.reflect.TypeRepr],
): (List[Either[quotes.reflect.PolyType, quotes.reflect.MethodType]], quotes.reflect.TypeRepr) = {
  import quotes.reflect.*
  type Clauses = List[Either[PolyType, MethodType]]

  // the term is never emitted, the compiler instantiates the types while building it
  def instantiate(term: Term, clauses: Clauses): (Clauses, TypeRepr) =
    term.tpe.widenTermRefByName match
      case poly: PolyType => instantiate(term.appliedToTypes(typeArgs(poly)), Left(poly) :: clauses)
      case method @ MethodType(names, _, _) =>
        instantiate(term.appliedToArgs(names.map(_ => '{ ??? }.asTerm)), Right(method) :: clauses)
      case result => (clauses.reverse, result.widenByName)

  if member.paramSymss.exists(_.exists(_.isType)) then
    tpe.asType match
      case '[t] => instantiate('{ null.asInstanceOf[t] }.asTerm.select(member), Nil)
  else
    def split(tpe: TypeRepr, clauses: Clauses): (Clauses, TypeRepr) = tpe match
      case method @ MethodType(_, _, result) => split(result, Right(method) :: clauses)
      case result => (clauses.reverse, result)
    // `widen` would also widen a literal or singleton type of the member
    split(tpe.memberType(member).widenByName, Nil)
}

/** Whether `tpe` may mention a parameter of a lambda accepted by `binder`. */
private[made] def refersToParam(
  using quotes: Quotes,
)(
  tpe: quotes.reflect.TypeRepr,
  binder: Any => Boolean,
): Boolean =
  import quotes.reflect.*
  // local, as `deepRecursive` cannot call methods of a `Quotes` which is a parameter of the recursive method
  def loop(tpe: TypeRepr): Boolean = deepRecursive:
    tpe match
      case ParamRef(lambda, _) => binder(lambda)
      case AppliedType(constructor, args) =>
        loop(constructor) || args.map(loop(_)).contains(true)
      case AndType(left, right) => loop(left) || loop(right)
      case OrType(left, right) => loop(left) || loop(right)
      case TypeBounds(low, high) => loop(low) || loop(high)
      case Refinement(parent, _, info) => loop(parent) || loop(info)
      case PolyType(_, bounds, result) =>
        bounds.map(loop(_)).contains(true) || loop(result)
      case AnnotatedType(underlying, _) => loop(underlying)
      case ByNameType(underlying) => loop(underlying)
      // a type from Java, under explicit nulls
      case FlexibleType(underlying) => loop(underlying)
      case TypeLambda(_, bounds, body) =>
        bounds.map(loop(_)).contains(true) || loop(body)
      case MethodType(_, params, result) =>
        params.map(loop(_)).contains(true) || loop(result)
      case TypeRef(prefix, _) => loop(prefix)
      case TermRef(prefix, _) => loop(prefix)
      case MatchType(bound, scrutinee, cases) =>
        loop(bound) || loop(scrutinee) || cases.map(loop(_)).contains(true)
      case MatchCase(pattern, body) => loop(pattern) || loop(body)
      case RecursiveType(underlying) => loop(underlying)
      case ConstantType(_) | ThisType(_) | NoPrefix() | RecursiveThis(_) | ParamRef(_, _) => false
      // quotes does not expose the lazy reference that closes an F-bound, so anything unknown counts
      case _ => true
  loop(tpe)

extension (using quotes: Quotes)(symbol: quotes.reflect.Symbol) {

  /**
   * Symbols whose annotations are considered to "belong" to this symbol: the symbol itself,
   * the matching constructor parameter of its owning class (for case class accessors), and all
   * symbols overridden by this one.
   */
  def annotationSymbols: List[quotes.reflect.Symbol] =
    metaSymbolsOf(symbol) ::: symbol.allOverriddenSymbols.toList

  /**
   * Annotations on `annotationSymbols` with `AnnotationAggregate` annotations recursively
   * expanded.
   */
  def expandedAnnotations: List[quotes.reflect.Term] =
    expandAggregates(symbol.annotationSymbols.flatMap(_.annotations))

  def hasAnnotationOf[AT <: Annotation: Type] =
    val at = quotes.reflect.TypeRepr.of[AT]
    symbol.expandedAnnotations.exists(_.tpe <:< at)

  def hasOrInheritsAnnotationOf[AT <: Annotation: Type] =
    symbol.hasAnnotationOf[AT]

  def getAnnotationOf[AT <: Annotation: Type] =
    val at = quotes.reflect.TypeRepr.of[AT]
    symbol.expandedAnnotations.findOrNull(_.tpe <:< at).?>(_.asExprOf[AT])
}

private[made] def expandAggregates(using quotes: Quotes)(annots: List[quotes.reflect.Term]): List[quotes.reflect.Term] = {
  import quotes.reflect.*

  val aggregateTpe = TypeRepr.of[AnnotationAggregate]
  val staticTpe = TypeRepr.of[StaticAnnotation]

  def collectArgs(annot: Term): (List[TypeRepr], List[Term]) =
    def loop(t: Term, vAcc: List[Term]): (List[TypeRepr], List[Term]) = t match
      case Apply(fun, args) => loop(fun, args ++ vAcc)
      case TypeApply(fun, tArgs) =>
        val (_, vs) = loop(fun, vAcc)
        (tArgs.map(_.tpe), vs)
      case Select(New(tpt), _) => (tpt.tpe.typeArgs, vAcc)
      case _ => (Nil, vAcc)
    loop(annot, Nil)

  def substituteRefs(term: Term, valueMap: Map[Symbol, Term]): Term =
    val byName: Map[String, Term] = valueMap.map((sym, t) => sym.name -> t)
    val tr = new TreeMap:
      override def transformTerm(tree: Term)(owner: Symbol): Term = tree match
        case id: Ident if byName.contains(id.name) => byName(id.name)
        case Select(This(_), n) if byName.contains(n) => byName(n)
        case other => super.transformTerm(other)(owner)
    tr.transformTerm(term)(Symbol.spliceOwner)

  def rebuildAnnot(inner: Term, valueMap: Map[Symbol, Term]): Term =
    val annotCls = inner.tpe.typeSymbol
    val ctor = annotCls.primaryConstructor
    val (_, rawArgs) = collectArgs(inner)
    val concreteArgs = rawArgs.map(substituteRefs(_, valueMap))
    val classTpe = annotCls.typeRef
    val newTree: Term = New(Inferred(classTpe))
    val selectedCtor: Term = Select(newTree, ctor)
    val typeArgs = inner.tpe.typeArgs
    val withTypeArgs: Term =
      if typeArgs.isEmpty then selectedCtor
      else TypeApply(selectedCtor, typeArgs.map(t => Inferred(t)))
    Apply(withTypeArgs, concreteArgs)

  def expand(annot: Term): List[Term] =
    if !(annot.tpe <:< aggregateTpe) then List(annot)
    else
      val cls = annot.tpe.typeSymbol
      cls.declaredMethods.find(_.name == "aggregated") match
        case None => List(annot)
        case Some(aggMethod) =>
          val valueParams = cls.primaryConstructor.paramSymss.flatten.filterNot(_.isType)
          val (_, outerValueArgs) = collectArgs(annot)
          val valueMap: Map[Symbol, Term] = valueParams.zip(outerValueArgs).toMap
          val rawInner = aggMethod.annotations.filter(_.tpe <:< staticTpe)
          rawInner.flatMap(inner => expand(rebuildAnnot(inner, valueMap)))

  annots.flatMap(expand)
}

private[made] def metaTypeOf(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Type[? <: Tuple] = {
  import quotes.reflect.*

  val userAnnots = symbol.expandedAnnotations.iterator
    .filter(_.tpe <:< TypeRepr.of[MetaAnnotation])
    .map(annot => AnnotatedType(TypeRepr.of[Meta], annot).asType)

  val syntheticAnnot = Option.when(isRepeatedCtorParam(symbol)):
    val newRepeated: Term =
      Apply(Select(New(Inferred(TypeRepr.of[repeated])), TypeRepr.of[repeated].typeSymbol.primaryConstructor), Nil)
    AnnotatedType(TypeRepr.of[Meta], newRepeated).asType
  traverseTypes(userAnnots.concat(syntheticAnnot).toList)
}

private[made] def isRepeatedCtorParam(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
  import quotes.reflect.*
  symbol.flags.is(Flags.CaseAccessor) &&
  symbol.owner.primaryConstructor.paramSymss.iterator.flatten
    .find(_.name == symbol.name)
    .map(_.tree)
    .collect:
      case ValDef(_, Annotated(_, annot), _) => annot.tpe
    .exists: tpe =>
      tpe <:< TypeRepr.of[scala.annotation.internal.Repeated]

private[made] def metaSymbolsOf(using quotes: Quotes)(symbol: quotes.reflect.Symbol): List[quotes.reflect.Symbol] =
  val ctorParam = for
    owner <- List(symbol.maybeOwner)
    if !owner.isNoSymbol
    if owner.isClassDef
    ctor = owner.primaryConstructor
    if !ctor.isNoSymbol
    ctorParam <- ctor.paramSymss.iterator.flatten.filterNot(_.isType).find(_.name == symbol.name)
  yield ctorParam
  symbol :: ctorParam

/** Whether code outside the declaring type and package can call `member`. */
private[made] def isAccessible(using quotes: Quotes)(member: quotes.reflect.Symbol): Boolean =
  import quotes.reflect.*
  !member.flags.is(Flags.Private) && !member.flags.is(Flags.Protected) && member.privateWithin.isEmpty &&
  member.protectedWithin.isEmpty

/** An abstract member is an operation even if inaccessible, otherwise the type could not be implemented. */
private[made] def isOverridable(using quotes: Quotes)(member: quotes.reflect.Symbol): Boolean =
  import quotes.reflect.*
  val concrete = !member.flags.is(Flags.Deferred)
  !member.flags.is(Flags.Final) &&
  !(concrete && (member.flags.is(Flags.Inline) || member.flags.is(Flags.Given) || member.flags.is(Flags.Mutable)))

private[made] def isVarSetter(using quotes: Quotes)(member: quotes.reflect.Symbol): Boolean =
  import quotes.reflect.*
  // the getter of a `var` is mutable too, but it is not a method
  member.flags.is(Flags.Method) && member.flags.is(Flags.Mutable)

private[made] def isOperation(using quotes: Quotes)(member: quotes.reflect.Symbol): Boolean =
  import quotes.reflect.*
  isAccessible(member) || member.flags.is(Flags.Deferred)

// `methodMembers` (unlike `declaredMethods`) includes inherited-not-overridden members, but it
// also pulls in members from universal/framework base types (Any/Object, and the synthetic
// `Product`/`Equals`/`Enum` surface on case classes and enums: hashCode, equals, ==, canEqual,
// productArity, productElement, ordinal, etc.). This method keeps only user-declared
// val/def operations and drops that noise by owner + synthetic/artifact flags.
extension (using quotes: Quotes)(tpe: quotes.reflect.TypeRepr) {

  /** The user's members which are either accessible from outside or abstract. */
  def userDeclaredMembers: List[quotes.reflect.Symbol] =
    tpe.allUserMembers.filter(isOperation(_))

  private[made] def allUserMembers: List[quotes.reflect.Symbol] =
    import quotes.reflect.*
    val excluding = Set(
      defn.AnyClass,
      defn.AnyValClass,
      TypeRepr.of[Object].typeSymbol,
      TypeRepr.of[Product].typeSymbol,
      TypeRepr.of[Equals].typeSymbol,
      TypeRepr.of[scala.reflect.Enum].typeSymbol,
    )
    tpe.typeSymbol.fieldMembers.iterator
      .concat(tpe.typeSymbol.methodMembers)
      .distinct
      .filter: m =>
        (m.isDefDef || m.isValDef) && !m.isClassConstructor && !m.flags.is(Flags.Synthetic) &&
          !m.flags.is(Flags.Artifact) && !excluding.contains(m.owner) &&
          // the compiler does not flag default getters as synthetic, but, unlike a user's member, one is never abstract
          !(DefaultParamAccessorName.matches(m.name) && !m.flags.is(Flags.Deferred))
      .toList
      .inDeclarationOrder(tpe.typeSymbol)
}

private[made] def labelTypeOf(using quotes: Quotes)(sym: quotes.reflect.Symbol, fallback: String): Type[? <: String] =
  val syms = Iterator(sym) ++ sym.allOverriddenSymbols
  val res = syms.findOrNull(_.hasAnnotationOf[name]).?>(_.getAnnotationOf[name])
  stringToType(res.?>(extractNameArg) ?: fallback)

private[made] def extractNameArg(using quotes: Quotes)(annot: Expr[name]): Maybe[String] =
  import quotes.reflect.*
  @tailrec def loop(stack: List[Term]): Maybe[String] = stack match
    case Nil => null
    case Literal(StringConstant(s)) :: _ => s
    case Apply(fun, args) :: rest => loop(fun :: args ::: rest)
    case TypeApply(fun, _) :: rest => loop(fun :: rest)
    case _ :: rest => loop(rest)
  loop(annot.asTerm :: Nil)

extension (using quotes: Quotes)(members: List[quotes.reflect.Symbol])
  /** Parents first, then in the order the owner declares them. */
  // not by position: symbols of a separately compiled type have none
  private[made] def inDeclarationOrder(cls: quotes.reflect.Symbol): List[quotes.reflect.Symbol] =
    val index = cls.typeRef.baseClasses.reverseIterator.flatMap(_.declarations).zipWithIndex.toMap
    members.sortBy(index)

// $COVERAGE-ON$
