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

/** `member`'s type on `tpe`, with its type parameters replaced by `typeArgs`. */
private[made] def memberTypeAt(
  using quotes: Quotes,
)(
  tpe: quotes.reflect.TypeRepr,
  member: quotes.reflect.Symbol,
  typeArgs: List[quotes.reflect.TypeRepr],
): quotes.reflect.TypeRepr =
  import quotes.reflect.*
  if typeArgs.isEmpty then tpe.memberType(member).widen
  else
    tpe.asType match
      // the tree is never emitted, the compiler instantiates the method type while building it
      case '[t] =>
        '{ null.asInstanceOf[t] }.asTerm.select(member).appliedToTypes(typeArgs).tpe.widenTermRefByName.widenByName

/** Why a member of type `tpe` cannot be an operation of [[Done]], `null` if it can. */
private[made] def unsupportedReason(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): Maybe[String] =
  import quotes.reflect.*
  // local, as `deepRecursive` cannot call methods of a `Quotes` which is a parameter of the recursive method
  /** Whether `tpe` may mention a parameter of a lambda accepted by `binder`. */
  def refersToParam(tpe: TypeRepr, binder: Any => Boolean): Boolean = deepRecursive:
    // `b.T` does not depend on `b` if `T` is an alias in the type of `b`
    tpe.dealias match
      case ParamRef(lambda, _) => binder(lambda)
      case AppliedType(constructor, args) =>
        refersToParam(constructor, binder) || args.map(refersToParam(_, binder)).contains(true)
      case AndType(left, right) => refersToParam(left, binder) || refersToParam(right, binder)
      case OrType(left, right) => refersToParam(left, binder) || refersToParam(right, binder)
      case TypeBounds(low, high) => refersToParam(low, binder) || refersToParam(high, binder)
      case Refinement(parent, _, info) => refersToParam(parent, binder) || refersToParam(info, binder)
      case PolyType(_, bounds, result) =>
        bounds.map(refersToParam(_, binder)).contains(true) || refersToParam(result, binder)
      case AnnotatedType(underlying, _) => refersToParam(underlying, binder)
      case ByNameType(underlying) => refersToParam(underlying, binder)
      // a type from Java, under explicit nulls
      case FlexibleType(underlying) => refersToParam(underlying, binder)
      case TypeLambda(_, bounds, body) =>
        bounds.map(refersToParam(_, binder)).contains(true) || refersToParam(body, binder)
      case MethodType(_, params, result) =>
        params.map(refersToParam(_, binder)).contains(true) || refersToParam(result, binder)
      case TypeRef(prefix, _) => refersToParam(prefix, binder)
      case TermRef(prefix, _) => refersToParam(prefix, binder)
      case MatchType(bound, scrutinee, cases) =>
        refersToParam(bound, binder) || refersToParam(scrutinee, binder) ||
        cases.map(refersToParam(_, binder)).contains(true)
      case MatchCase(pattern, body) => refersToParam(pattern, binder) || refersToParam(body, binder)
      case RecursiveType(underlying) => refersToParam(underlying, binder)
      case ConstantType(_) | ThisType(_) | NoPrefix() | RecursiveThis(_) | ParamRef(_, _) => false
      // quotes does not expose the lazy reference that closes an F-bound, so anything unknown counts
      case _ => true
  def inParamLists(tpe: TypeRepr): Maybe[String] = deepRecursive:
    tpe match
      case MethodType(_, params, result) =>
        if params.exists { case ByNameType(_) => true; case _ => false } then "has a by-name parameter"
        else inParamLists(result)
      case PolyType(_, _, _) => "has type parameters after its first parameter list"
      case _ => null
  def dependsOnParam(tpe: TypeRepr, methods: List[TypeRepr]): Boolean = deepRecursive:
    tpe match
      case method @ MethodType(_, params, result) =>
        val inner = method :: methods
        params.exists(refersToParam(_, inner.contains)) || dependsOnParam(result, inner)
      case other => methods.nonEmpty && refersToParam(other, methods.contains)
  def inSignature(tpe: TypeRepr): Maybe[String] =
    inParamLists(tpe) match
      case null => if dependsOnParam(tpe, Nil) then "has a type that depends on a parameter" else null
      case reason => reason
  tpe match
    case poly @ PolyType(_, bounds, result) =>
      val higherKinded = bounds.exists:
        case TypeBounds(_, TypeLambda(_, _, _)) => true
        case _ => false
      if higherKinded then "has a higher-kinded type parameter"
      else if bounds.exists(refersToParam(_, _ == poly)) then
        "has a type parameter whose bound refers to a type parameter of the method"
      else inSignature(result)
    case other => inSignature(other)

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

/**
 * An abstract member of `tpe` is an operation even if inaccessible or unsupported, otherwise the type could not be
 * implemented. [[Done.derived]] refuses the unsupported ones.
 */
private[made] def isOperation(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr, member: quotes.reflect.Symbol)
  : Boolean =
  import quotes.reflect.*
  member.flags.is(Flags.Deferred) || isAccessible(member) && unsupportedReason(tpe.memberType(member).widen) == null

// `methodMembers` (unlike `declaredMethods`) includes inherited-not-overridden members, but it
// also pulls in members from universal/framework base types (Any/Object, and the synthetic
// `Product`/`Equals`/`Enum` surface on case classes and enums: hashCode, equals, ==, canEqual,
// productArity, productElement, ordinal, etc.). This method keeps only user-declared
// val/def operations and drops that noise by owner + synthetic/artifact flags.
extension (using quotes: Quotes)(tpe: quotes.reflect.TypeRepr) {

  /** The user's members which are either abstract, or accessible from outside and supported by [[Done]]. */
  def userDeclaredMembers: List[quotes.reflect.Symbol] =
    tpe.allUserMembers.filter(isOperation(tpe, _))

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
          !m.flags.is(Flags.Artifact) && !excluding.contains(m.owner)
      .toList
      .sortBy(_.pos.getOrElse(Position.ofMacroExpansion))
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

private[made] given (quotes: Quotes) => Ordering[quotes.reflect.Position] =
  Ordering.by(pos => (pos.sourceFile.path, pos.start, pos.end))

// $COVERAGE-ON$
