package scalus.uplc.builtin

import scala.quoted.*

private object FromDataMacros {

    import scalus.uplc.builtin.internal.UplcReprMacroUtils.{getUplcRepr, resolveOpaqueAlias}
    import scalus.uplc.builtin.internal.CaseClassMacroUtils.{caseFields, childClassType, constructorCall}

    def fromDataImpl[A: Type](using Quotes): Expr[FromData[A]] = {
        import quotes.reflect.*
        val ta = TypeRepr.of[A].dealias.widen
        if ta <:< TypeRepr.of[AnyRef] then
            val children = ta.typeSymbol.children
            val retval =
                if children.isEmpty then
                    if ta.typeSymbol.flags.is(Flags.Trait) then
                        report.errorAndAbort(
                          s"Cannot derive FromData for trait ${ta.typeSymbol.fullName}"
                        )
                    else if ta.typeSymbol.flags.is(Flags.Case) || ta.typeSymbol.flags.is(Flags.Enum)
                    then {
                        getUplcRepr[A] match
                            case Some("ProductCaseOneElement") =>
                                deriveFromDataProductCaseOneElement[A]
                            // UplcConstr product types share the same Data binary encoding
                            // as ProductCase (Constr(tag, [fields])), so the same derivation works.
                            case Some("ProductCase") | Some("UplcConstr") |
                                Some("UplcConstrOnTypeVarRepr") | None =>
                                deriveFromDataCaseClassApply[A]
                            case Some(other) =>
                                report.errorAndAbort(
                                  s"@UplcRepr($other) is not supported by FromData.derived for ${ta.typeSymbol.fullName}. Please provide your own FromData instance."
                                )
                    } else {
                        report.errorAndAbort(
                          s"Cannot derive FromData for ${ta.typeSymbol.fullName} which is not a case class or enum"
                        )
                    }
                else
                    getUplcRepr[A] match
                        case Some("SumCase") | Some("UplcConstr") |
                            Some("UplcConstrOnTypeVarRepr") | None =>
                            deriveFromDataSumCaseClassApply[A]
                        case Some(other) =>
                            report.errorAndAbort(
                              s"@UplcRepr($other) is not supported by FromData.derived for enum ${ta.typeSymbol.fullName}. Please provide your own FromData instance."
                            )
            // println(s"fromDataImpl for ${Type.show[A]}:\n${retval.show}")
            retval
        else
            report.errorAndAbort(
              s"Cannot derive FromData for ${ta.typeSymbol.fullName} which is not a case class or enum"
            )
    }

    private def deriveFromDataCaseClassApply[A: Type](using Quotes): Expr[FromData[A]] = {
        '{ (d: Data) =>
            val args = scalus.uplc.builtin.Builtins.unConstrData(d).snd

            // generate f = (args) => new Constructor(args.head, args.tail.head, ...)
            // then apply to args: f(args)
            // and finally beta reduce it in compile time
            ${ Expr.betaReduce('{ ${ deriveFromDataCaseClassConstructor[A] }(args) }) }
        }
    }

    private[scalus] def deriveFromDataCaseClassConstructor[T: Type](using
        quotes0: Quotes
    ): Expr[scalus.uplc.builtin.BuiltinList[Data] => T] = {
        import quotes.reflect.*
        val classTpe = TypeRepr.of[T].dealias.widen
        // the fields with their types in `T`: for `T = Box[A]` the field `value: A` of
        // `case class Box[A](value: A)` is decoded with the `FromData[A]` in scope
        val fields = caseFields(classTpe, "FromData")
        val fromDataOfArgs = fields.map { (_, fieldTpe) =>
            val tpe = fieldTpe.widen.dealias
            tpe.asType match
                case '[t] =>
                    Expr.summon[FromData[t]] match
                        case Some(value) => value
                        case None        =>
                            // Try resolving opaque type via owner's memberType
                            val resolved = resolveOpaqueAlias(tpe)
                            resolved.asType match
                                case '[u] =>
                                    Expr.summon[FromData[u]] match
                                        case Some(value) => value
                                        case None =>
                                            report.errorAndAbort(
                                              s"Could not find given FromData[${tpe.show}] in case class constructor generation for ${TypeRepr.of[T].show}]"
                                            )
        }

        def genGetter(init: Expr[scalus.uplc.builtin.BuiltinList[Data]], idx: Int)(using
            Quotes
        ): Expr[Data] =
            var expr = init
            var i = 0
            while i < idx do
                val exp = expr // save the current expr, otherwise it will loop forever
                expr = '{ $exp.tail }
                i += 1
            '{ $expr.head }

        def genConstructorCall(
            a: Expr[scalus.uplc.builtin.BuiltinList[scalus.uplc.builtin.Data]]
        )(using Quotes): Expr[T] = {
            val args = fromDataOfArgs.zip(fields).zipWithIndex.map {
                case ((appl, (_, declaredTpe)), idx) =>
                    val arg = genGetter(a, idx)
                    val decoded = '{ $appl($arg) }
                    if decoded.asTerm.tpe <:< declaredTpe then decoded.asTerm
                    else
                        // Cast to declared parameter type for opaque types
                        // (FromData[ByteString] returns ByteString, but constructor expects OpaqueId)
                        declaredTpe.asType match
                            case '[p] => '{ $decoded.asInstanceOf[p] }.asTerm
            }
            // Couldn't find a way to do this using quotes, so just construct the tree manually
            constructorCall(using quotes0)(classTpe, args, "FromData").asExprOf[T]
        }

        '{ (args: scalus.uplc.builtin.BuiltinList[scalus.uplc.builtin.Data]) =>
            ${ genConstructorCall('{ args }) }
        }

    }

    private def deriveFromDataProductCaseOneElement[A: Type](using
        quotes0: Quotes
    ): Expr[FromData[A]] = {
        import quotes.reflect.*
        val classTpe = TypeRepr.of[A].dealias.widen
        val fields = caseFields(classTpe, "FromData")
        if fields.size != 1 then
            report.errorAndAbort(
              s"@UplcRepr(ProductCaseOneElement) requires exactly one constructor parameter, but ${classTpe.typeSymbol.fullName} has ${fields.size}"
            )
        val tpe = fields.head._2.widen.dealias
        tpe.asType match
            case '[t] =>
                Expr.summon[FromData[t]] match
                    case None =>
                        report.errorAndAbort(
                          s"Could not find given FromData[${tpe.show}] for @UplcRepr(ProductCaseOneElement) derivation of ${TypeRepr.of[A].show}"
                        )
                    case Some(fromDataInner) =>
                        '{ (d: Data) =>
                            ${
                                constructorCall(using quotes0)(
                                  classTpe,
                                  scala.List('{ $fromDataInner(d) }.asTerm),
                                  "FromData"
                                ).asExprOf[A]
                            }
                        }
    }

    private def deriveFromDataSumCaseClassApply[A: Type](using Quotes): Expr[FromData[A]] = {
        import quotes.reflect.*
        val sumTpe = TypeRepr.of[A].widen.dealias
        val typeSymbol = sumTpe.typeSymbol
        if !typeSymbol.flags.is(Flags.Enum) then
            report.errorAndAbort(
              s"derived can only be used with enums or sealed hierarchy of type classes ${typeSymbol.fullName}"
            )

        val mappingRhs: scala.List[Expr[scalus.uplc.builtin.BuiltinList[Data] => A]] =
            typeSymbol.children.map { child =>
                child.typeRef.asType match
                    case '[t] =>
                        // println(s"child: ${child}, ${child.flags.show} ${child.caseFields}")
                        if child.caseFields.isEmpty then
                            '{ (_: scalus.uplc.builtin.BuiltinList[Data]) =>
                                ${ Ident(child.termRef).asExprOf[t] }
                            }.asExprOf[scalus.uplc.builtin.BuiltinList[Data] => A]
                        else
                            // the case with the type arguments of `A`: `Just[T]` for `Maybe[T]`
                            childClassType(sumTpe, child, "FromData").asType match
                                case '[c] =>
                                    deriveFromDataCaseClassConstructor[c]
                                        .asExprOf[scalus.uplc.builtin.BuiltinList[Data] => A]
                    case _ =>
                        report.errorAndAbort(
                          s"Cannot derive FromData for ${child.typeRef.show} "
                        )

            }
        // .asInstanceOf[scala.List[(Expr[scalus.uplc.builtin.BuiltinList[Data] => A], Int)]]

        // stage programming is cool, but it's hard to comprehend what's going on
        val typeA: String = Type.show[A]
        '{ (d: Data) =>
            val pair = Builtins.unConstrData(d)
            val tag = pair.fst
            val args = pair.snd
            ${
                mappingRhs.zipWithIndex.foldRight('{
                    throw new Exception("Invalid tag")
                }.asExprOf[A]) { case ((code, t), acc) =>
                    '{
                        if Builtins.equalsInteger(tag, BigInt(${ Expr(t) })) then $code(args)
                        else $acc
                    }
                }
            }
        }

    }

}
