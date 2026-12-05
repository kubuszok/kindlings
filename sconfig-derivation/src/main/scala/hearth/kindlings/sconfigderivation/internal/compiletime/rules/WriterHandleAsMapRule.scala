package hearth.kindlings.sconfigderivation.internal.compiletime
package rules

import hearth.MacroCommons
import hearth.fp.effect.*
import hearth.fp.syntax.*
import hearth.std.*

import hearth.kindlings.sconfigderivation.ConfigKeyWriter
import hearth.kindlings.sconfigderivation.internal.runtime.SConfigDerivationUtils
import hearth.kindlings.derivation.compiletime.StableChildrenOrder
import org.ekrich.config.ConfigValue

trait WriterHandleAsMapRuleImpl {
  this: WriterMacrosImpl & MacroCommons & StdExtensions & AnnotationSupport =>

  @scala.annotation.nowarn("msg=Infinite loop")
  object WriterHandleAsMapRule extends WriterDerivationRule("handle as map when possible") {
    implicit val ConfigValueT: Type[ConfigValue] = WTypes.ConfigValue
    implicit val StringT: Type[String] = WTypes.String
    implicit val StringValuePairT: Type[(String, ConfigValue)] = Type.of[(String, ConfigValue)]

    def apply[A: WriterCtx]: MIO[Rule.Applicability[Expr[ConfigValue]]] =
      Log.info(s"Attempting to handle ${Type[A].prettyPrint} as a map") >> {
        Type[A] match {
          case IsMap(isMap) =>
            import isMap.Underlying as Pair
            deriveMapEntries[A, Pair](isMap.value)

          case _ =>
            MIO.pure(Rule.yielded(s"The type ${Type[A].prettyPrint} is not a map"))
        }
      }

    /** Whether the key is a plain `String` (used as is, the fast path): a `String` that is not a value type wrapping
      * one.
      */
    private def isPlainStringKey[K: Type]: Boolean =
      (Type[K] <:< Type[String]) && (Type[K] match {
        case IsValueType(_) => false
        case _              => true
      })

    /** The built-in key writers of `ConfigKeyWriter`'s companion: not user-provided (the macro writes these types
      * itself).
      */
    private lazy val builtInKeyWriters: Seq[UntypedMethod] =
      Type.of[ConfigKeyWriter.type].unsortedMethods.collect {
        case method if method.isImplicit => method.asUntyped
      }

    /** A user-provided `ConfigKeyWriter[K]` in scope (not one of the built-in ones). */
    private def userKeyWriter[K: Type]: Option[Expr[ConfigKeyWriter[K]]] =
      WTypes.ConfigKeyWriter[K].summonExprIgnoring(builtInKeyWriters*).toOption

    // Exposed so the combined collection-or-map rule can call it after a single IsCollection parse.
    private[rules] def deriveMapEntries[A: WriterCtx, Pair: Type](
        isMap: IsMapOf[A, Pair]
    ): MIO[Rule.Applicability[Expr[ConfigValue]]] = {
      import isMap.{Key, Value}

      // `String` keys keep the fast path (the key is used as is) unless a user-provided `ConfigKeyWriter[String]` is
      // in scope. Any other key type is written to the object key's string with its key writer — user-provided,
      // built-in, or derived (a value type, an enum of case objects) (issue #416).
      val keyEncoderMIO: MIO[Option[Expr[Key => String]]] =
        if (isPlainStringKey[Key] && userKeyWriter[Key].isEmpty)
          MIO.pure(None)
        else
          deriveKeyWriter[Key]

      keyEncoderMIO.flatMap { keyEncoderOpt =>
        if (keyEncoderOpt.isEmpty && !isPlainStringKey[Key])
          MIO.pure(
            Rule.yielded(
              s"Map key type ${Key.prettyPrint} is not String and no key writer could be derived" +
                hearth.kindlings.derivation.compiletime.ValueTypeIntegrationHints
                  .hint(WriterHandleAsMapRuleImpl.this)(Key)
            )
          )
        else
          LambdaBuilder
            .of1[Pair]("pair")
            .traverse { pairExpr =>
              val keyExpr = isMap.key(pairExpr)
              val valueExpr = isMap.value(pairExpr)
              deriveWriterRecursively[Value](using wctx.nest(valueExpr)).map { valueResult =>
                keyEncoderOpt match {
                  case None =>
                    Expr.quote {
                      (Expr.splice(keyExpr).asInstanceOf[String], Expr.splice(valueResult))
                    }
                  case Some(keyEncoderExpr) =>
                    Expr.quote {
                      (Expr.splice(keyEncoderExpr).apply(Expr.splice(keyExpr)), Expr.splice(valueResult))
                    }
                }
              }
            }
            .map { builder =>
              val pairLambda = builder.build[(String, ConfigValue)]
              val iterableExpr = isMap.asIterable(wctx.value)
              Rule.matched(Expr.quote {
                SConfigDerivationUtils.writeMappedPairs[Pair](
                  Expr.splice(iterableExpr),
                  Expr.splice(pairLambda)
                )
              })
            }
      }
    }

    /** The encoding of a map key to its string: with its key writer — user-provided, built-in, or derived for a value
      * type or an enum of case objects (by their configured names). `None` when no key writer could be derived.
      */
    private def deriveKeyWriter[K: Type](implicit
        ctx: WriterCtx[?]
    ): MIO[Option[Expr[K => String]]] =
      Log.info(s"Attempting to derive key writer for ${Type[K].prettyPrint}") >> {
        // 1. A user-provided ConfigKeyWriter[K] takes precedence over the built-in and derived ones.
        userKeyWriter[K] match {
          case Some(codec) =>
            Log.info(s"Found user-provided ConfigKeyWriter[${Type[K].prettyPrint}]") >>
              cacheKeyWriter(codec).map(cached => Some(keyWriterFn(cached)))
          case None =>
            // 2. A built-in key writer of the companion (String, Boolean, Char, the numeric primitives, ...).
            WTypes.ConfigKeyWriter[K].summonExprIgnoring().toEither match {
              case Right(codec) =>
                Log.info(s"Found built-in ConfigKeyWriter[${Type[K].prettyPrint}]") >>
                  cacheKeyWriter(codec).map(cached => Some(keyWriterFn(cached)))
              case Left(_) =>
                if (Type[K].isNamedTuple) MIO.pure(None)
                else
                  Type[K] match {
                    // 3. A value type: unwrap and write the inner value's key.
                    case IsValueType(isValueType) =>
                      import isValueType.Underlying as Inner
                      deriveKeyWriter[Inner].map {
                        case Some(innerFn) => Some(buildValueTypeKeyWriter[K, Inner](isValueType.value, innerFn))
                        case None          => None
                      }
                    // 4. An enum of case objects: write the (configured) name of the case.
                    case _ =>
                      Enum.parse[K].toOption match {
                        case Some(enumm) => deriveEnumKeyWriter[K](enumm)
                        case None        => MIO.pure(None)
                      }
                  }
            }
        }
      }

    private def keyWriterFn[K: Type](codec: Expr[ConfigKeyWriter[K]]): Expr[K => String] = {
      implicit val FnK: Type[K => String] = Type.of[K => String]
      Expr.quote((k: K) => Expr.splice(codec).toKey(k))
    }

    /** A summoned key writer as a lazy val of the derived instance: resolved once, not on every key. */
    private def cacheKeyWriter[K: Type](
        codec: Expr[ConfigKeyWriter[K]]
    )(implicit ctx: WriterCtx[?]): MIO[Expr[ConfigKeyWriter[K]]] = {
      implicit val KeyWriterK: Type[ConfigKeyWriter[K]] = WTypes.ConfigKeyWriter[K]
      val cacheKey = s"cached-key-writer:${Type[K].plainPrint}"
      for {
        state <- ctx.cache.get
        builder = ValDefBuilder.ofLazy[ConfigKeyWriter[K]](s"keyWriter_${Type[K].shortName}")
        _ <-
          if (builder.isBuilt(state, cacheKey)) MIO.pure(())
          else ctx.cache.buildCachedWith(cacheKey, builder)(_ => codec)
        cached <- ctx.cache.get0Ary[ConfigKeyWriter[K]](cacheKey).map(_.get)
      } yield cached
    }

    /** Build a `K => String` that unwraps a value type and writes the inner value's key. */
    private def buildValueTypeKeyWriter[K: Type, Inner: Type](
        isValueType: IsValueTypeOf[K, Inner],
        innerKeyWriter: Expr[Inner => String]
    ): Expr[K => String] = {
      implicit val FnK: Type[K => String] = Type.of[K => String]
      Expr.quote { (k: K) =>
        Expr.splice(innerKeyWriter).apply(Expr.splice(isValueType.unwrap(Expr.quote(k))))
      }
    }

    /** A key writer for an enum of case objects (a sealed family of case objects, a Scala 3 `enum`, a Java enum): the
      * (configured) name of the case. The name of each case is computed once per instance (a lazy val), not on every
      * key.
      */
    private def deriveEnumKeyWriter[K: Type](
        enumm: Enum[K]
    )(implicit ctx: WriterCtx[?]): MIO[Option[Expr[K => String]]] = {
      implicit val FnK: Type[K => String] = Type.of[K => String]

      val childrenList = StableChildrenOrder.directChildren(WriterHandleAsMapRuleImpl.this)(enumm)
      val singletons: List[(String, Expr[K])] = childrenList.flatMap { case (name, child) =>
        import child.Underlying as ChildType
        SingletonValue.unapply(Type[ChildType]).map(sv => (name, sv.singletonExpr.asInstanceOf[Expr[K]]))
      }
      if (childrenList.isEmpty || singletons.size != childrenList.size) MIO.pure(None)
      else {
        // the (transformed) names of the cases: constants when the config is known at compile time, otherwise an
        // array computed once per instance (a lazy val)
        val namesMIO: MIO[String => Expr[String]] = ctx.evaluatedConfig match {
          case Some(c) => MIO.pure((name: String) => Expr(c.transformConstructorNames(name)))
          case None    =>
            implicit val ArrayStringT: Type[Array[String]] = WTypes.ArrayString
            val childNames = childrenList.map(_._1)
            val cacheKey = s"cached-enum-key-names:${Type[K].plainPrint}"
            val names: Expr[Array[String]] = Expr.quote {
              val transform = Expr.splice(ctx.instanceConfig).transformConstructorNames
              Expr.splice(Expr(childNames)).map(transform).toArray
            }
            for {
              state <- ctx.cache.get
              builder = ValDefBuilder.ofLazy[Array[String]](s"enumKeyNames_${Type[K].shortName}")
              _ <-
                if (builder.isBuilt(state, cacheKey)) MIO.pure(())
                else ctx.cache.buildCachedWith(cacheKey, builder)(_ => names)
              cached <- ctx.cache.get0Ary[Array[String]](cacheKey).map(_.get)
            } yield (name: String) =>
              Expr.quote(Expr.splice(cached)(Expr.splice(Expr(math.max(childNames.indexOf(name), 0)))))
        }
        namesMIO.map { nameOf =>
          Some(
            Expr.quote { (k: K) =>
              Expr.splice {
                val kExpr: Expr[K] = Expr.quote(k)
                singletons.foldRight(Expr.quote(Expr.splice(kExpr).toString): Expr[String]) {
                  case ((name, singleton), elseExpr) =>
                    Expr.quote {
                      if (Expr.splice(kExpr) == Expr.splice(singleton)) Expr.splice(nameOf(name))
                      else Expr.splice(elseExpr)
                    }
                }
              }
            }
          )
        }
      }
    }
  }
}
