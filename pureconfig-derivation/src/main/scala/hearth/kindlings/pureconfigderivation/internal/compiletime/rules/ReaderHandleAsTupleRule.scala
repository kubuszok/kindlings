package hearth.kindlings.pureconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.data.NonEmptyList
import hearth.fp.effect.*
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.pureconfigderivation.internal.runtime.PureConfigDerivationUtils
import pureconfig.{ConfigCursor, ConfigListCursor}
import pureconfig.error.ConfigReaderFailures

trait ReaderHandleAsTupleRuleImpl {
  this: ReaderMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  /** Tuples are read the way upstream pureconfig's derivations read them: from a list of exactly N elements
    * (`WrongSizeList` otherwise, `WrongType` when the value is neither a list nor an object), every element read with
    * the reader of its type and every failure reported.
    *
    * A value that is not a list but is an object is read from a `TupleN`'s product representation (`{ _1 = ..., _2 =
    * ... }`), as upstream's Shapeless derivation (Scala 2) does; upstream's Scala 3 derivation reads only lists.
    *
    * Scala 3 tuples which are not a `TupleN` (`EmptyTuple`, `H *: T`, more than 22 elements) are read only from lists,
    * as upstream's Scala 3 derivation reads them.
    */
  object ReaderHandleAsTupleRule extends ReaderDerivationRule("handle as tuple when possible") {

    def apply[A: ReaderCtx]: MIO[Rule.Applicability[Expr[Either[ConfigReaderFailures, A]]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a tuple") >> {
        if (!Type[A].isTuple || Type[A].isNamedTuple)
          MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a tuple"))
        else
          CaseClass.parse[A].toEither match {
            case Right(caseClass) =>
              val params = caseClass.primaryConstructor.totalParameters.flatten.toList
              // A Scala 3 generic tuple is a `CaseClass` (synthetic `_1`..`_N`) but not a case class like `TupleN`.
              if (Type[A].isCaseClass)
                NonEmptyList.fromList(params.zipWithIndex) match {
                  case Some(elements) => decodeTuple[A](caseClass, elements).map(Rule.matched)
                  case None           => MIO.pure(Rule.yielded(s"The tuple ${Type[A].prettyPrint} has no elements"))
                }
              else decodeGenericTuple[A](params, constructTuple[A](caseClass, params)(_)).map(Rule.matched)
            case Left(reason) =>
              // `EmptyTuple` (Scala 3) is a singleton.
              SingletonValue.unapply(Type[A]) match {
                case Some(singleton) => decodeGenericTuple[A](Nil, _ => singleton.singletonExpr).map(Rule.matched)
                case None            => MIO.pure(Rule.yielded(reason))
              }
          }
      }

    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def decodeTuple[A: ReaderCtx](
        caseClass: CaseClass[A],
        elements: NonEmptyList[((String, Parameter), Int)]
    ): MIO[Expr[Either[ConfigReaderFailures, A]]] = {
      implicit val ConfigCursorT: Type[ConfigCursor] = RTypes.ConfigCursor
      implicit val ConfigListCursorT: Type[ConfigListCursor] = RTypes.ConfigListCursor
      implicit val FailuresT: Type[ConfigReaderFailures] = RTypes.ConfigReaderFailures
      implicit val IntT: Type[Int] = RTypes.Int
      implicit val AnyT: Type[Any] = RTypes.Any
      implicit val EitherFailuresAnyT: Type[Either[ConfigReaderFailures, Any]] = RTypes.EitherFailuresAny
      implicit val EitherFailuresA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]

      val size = elements.toList.size

      elements
        .parTraverse { case ((name, param), index) =>
          import param.tpe.Underlying as Element
          Log.namedScope(s"Deriving reader for tuple element $name: ${Type[Element].prettyPrint}") {
            ReaderHandleAsCaseClassRule.deriveFieldReader[Element].map(readElement[Element](_, index))
          }
        }
        .flatMap { elementReads =>
          val reads = elementReads.toList
          val construct: List[Expr[Any]] => Expr[A] = constructTuple[A](caseClass, elements.toList.map(_._1))(_)

          // The product representation, read like any case class (keys `_1`, `_2`, ... through the field mapping).
          ReaderHandleAsCaseClassRule.decodeCaseClassFields[A](caseClass).map { asObject =>
            Expr.quote {
              PureConfigDerivationUtils.tupleListCursor(Expr.splice(rctx.cursor), Expr.splice(Expr(size))) match {
                case Right(tupleElements) => Expr.splice(readElements[A](reads, construct)(Expr.quote(tupleElements)))
                case Left(tupleFailures)  =>
                  if (PureConfigDerivationUtils.isTupleAsObject(Expr.splice(rctx.cursor))) Expr.splice(asObject)
                  else Left(tupleFailures): Either[ConfigReaderFailures, A]
              }
            }
          }
        }
    }

    /** A Scala 3 tuple which is not a `TupleN` (`EmptyTuple`, `H *: T`, more than 22 elements): read only from a list,
      * like upstream's Scala 3 derivation reads every tuple, and built with `construct`.
      */
    @scala.annotation.nowarn("msg=is never used|unused explicit parameter")
    private def decodeGenericTuple[A: ReaderCtx](
        elements: List[(String, Parameter)],
        construct: List[Expr[Any]] => Expr[A]
    ): MIO[Expr[Either[ConfigReaderFailures, A]]] = {
      implicit val ConfigListCursorT: Type[ConfigListCursor] = RTypes.ConfigListCursor
      implicit val FailuresT: Type[ConfigReaderFailures] = RTypes.ConfigReaderFailures
      implicit val EitherFailuresA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]

      val size = elements.size

      elements.zipWithIndex
        .parTraverse { case ((_, param), index) =>
          import param.tpe.Underlying as Element
          Log.namedScope(s"Deriving reader for tuple element ${index + 1}: ${Type[Element].prettyPrint}") {
            ReaderHandleAsCaseClassRule.deriveFieldReader[Element].map(readElement[Element](_, index))
          }
        }
        .map { reads =>
          Expr.quote {
            PureConfigDerivationUtils.genericTupleListCursor(Expr.splice(rctx.cursor), Expr.splice(Expr(size))) match {
              case Right(tupleElements) => Expr.splice(readElements[A](reads, construct)(Expr.quote(tupleElements)))
              case Left(tupleFailures)  => Left(tupleFailures): Either[ConfigReaderFailures, A]
            }
          }
        }
    }

    /** Builds the tuple with its (real or, for Scala 3 generic tuples, synthetic) primary constructor. */
    @scala.annotation.nowarn("msg=is never used")
    private def constructTuple[A: ReaderCtx](caseClass: CaseClass[A], params: List[(String, Parameter)])(
        values: List[Expr[Any]]
    ): Expr[A] = {
      val arguments = params
        .zip(values)
        .map { case ((name, param), value) =>
          import param.tpe.Underlying as Element
          name -> ReaderHandleAsCaseClassRule.castTo[Element](value).as_??
        }
        .toMap
      foldInstanceFree(caseClass.primaryConstructor, "Constructor")(
        onTypes = _ => Map.empty,
        onValues = _ => arguments
      ) match {
        case Right(constructed) => constructed.value.asInstanceOf[Expr[A]]
        case Left(error)        =>
          Environment.reportErrorAndAbort(
            ReaderDerivationError.CannotConstructType(Type[A].prettyPrint, isSingleton = false, Some(error)).message
          )
      }
    }

    /** Reads the element at `index` of the tuple's list. */
    @scala.annotation.nowarn("msg=is never used")
    private def readElement[Element: Type](
        readerExpr: Expr[pureconfig.ConfigReader[Element]],
        index: Int
    ): Expr[ConfigListCursor] => Expr[Either[ConfigReaderFailures, Any]] = {
      implicit val ConfigListCursorT: Type[ConfigListCursor] = RTypes.ConfigListCursor
      implicit val ConfigReaderElement: Type[pureconfig.ConfigReader[Element]] = RTypes.ConfigReader[Element]
      implicit val EitherFailuresAnyT: Type[Either[ConfigReaderFailures, Any]] = RTypes.EitherFailuresAny
      listCursor =>
        Expr.quote {
          Expr
            .splice(readerExpr)
            .from(Expr.splice(listCursor).atIndexOrUndefined(Expr.splice(Expr(index))))
            .asInstanceOf[Either[ConfigReaderFailures, Any]]
        }
    }

    /** Reads every element (flat: one local `def` and one statement per element) and builds the tuple from them. */
    @scala.annotation.nowarn("msg=is never used")
    private def readElements[A: ReaderCtx](
        reads: List[Expr[ConfigListCursor] => Expr[Either[ConfigReaderFailures, Any]]],
        construct: List[Expr[Any]] => Expr[A]
    )(listCursor: Expr[ConfigListCursor]): Expr[Either[ConfigReaderFailures, A]] = {
      implicit val FailuresT: Type[ConfigReaderFailures] = RTypes.ConfigReaderFailures
      implicit val AnyT: Type[Any] = RTypes.Any
      implicit val EitherFailuresAnyT: Type[Either[ConfigReaderFailures, Any]] = RTypes.EitherFailuresAny
      implicit val EitherFailuresA: Type[Either[ConfigReaderFailures, A]] = RTypes.ReaderResult[A]
      constructAccumulating[Either[ConfigReaderFailures, Any], ConfigReaderFailures, A, Either[
        ConfigReaderFailures,
        A
      ]](reads.map(_(listCursor)))(
        mergeErrors = (failures, r) =>
          Expr.quote(PureConfigDerivationUtils.mergeFieldFailures(Expr.splice(failures), Expr.splice(r))),
        valueOf = r => Expr.quote(Expr.splice(r).asInstanceOf[Right[ConfigReaderFailures, Any]].value),
        construct = construct,
        onSuccess = a => Expr.quote(Right(Expr.splice(a)): Either[ConfigReaderFailures, A]),
        onFailure = failures => Expr.quote(Left(Expr.splice(failures)): Either[ConfigReaderFailures, A])
      )
    }
  }
}
