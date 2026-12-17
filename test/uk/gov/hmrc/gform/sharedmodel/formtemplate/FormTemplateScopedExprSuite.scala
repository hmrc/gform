/*
 * Copyright 2026 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.gform.sharedmodel.formtemplate

import munit.FunSuite
import scala.collection.mutable
import scala.reflect.runtime.{ universe => ru }

/** Walks the static type structure of FormTemplate and fails when `Expr` or `BooleanExpr`
  * is reachable without being wrapped in `ScopedExpr` / `ScopedBooleanExpr`.
  */
class FormTemplateScopedExprSuite extends FunSuite {

  import ru.{ Symbol, Type, typeOf }

  private val exprType = typeOf[uk.gov.hmrc.gform.sharedmodel.formtemplate.Expr]
  private val booleanExprType = typeOf[BooleanExpr]

  private val stopAt: Set[Symbol] = Set(typeOf[ScopedExpr].typeSymbol, typeOf[ScopedBooleanExpr].typeSymbol)

  private def isGformType(sym: Symbol): Boolean = sym.fullName.startsWith("uk.gov.hmrc.gform")

  private def violations(root: Type): List[String] = {
    val visited = mutable.Set.empty[Symbol]
    val found = mutable.ListBuffer.empty[String]

    def visit(tpe: Type, path: List[String]): Unit = {
      val dealiased = tpe.dealias
      val sym = dealiased.typeSymbol
      if (dealiased <:< exprType || dealiased <:< booleanExprType) {
        found += s"${path.reverse.mkString(" -> ")}: ${sym.name}"
      } else if (stopAt.contains(sym)) {
        ()
      } else if (dealiased.typeArgs.nonEmpty) {
        dealiased.typeArgs.foreach(visit(_, path))
      } else if (isGformType(sym) && visited.add(sym)) {
        val cls = sym.asClass
        if (cls.isSealed && (cls.isTrait || cls.isAbstract)) {
          cls.knownDirectSubclasses.toList.sortBy(_.fullName).foreach(s => visit(s.asType.toType, path))
        }
        if (cls.isCaseClass) {
          cls.primaryConstructor.asMethod.paramLists.flatten.foreach { param =>
            val paramType = param.typeSignatureIn(dealiased)
            visit(paramType, s"${cls.name}.${param.name}" :: path)
          }
        }
      }
    }

    visit(root, Nil)
    found.toList.distinct.sorted
  }

  test("FormTemplate uses Expr and BooleanExpr only wrapped in ScopedExpr / ScopedBooleanExpr") {
    val result = violations(typeOf[FormTemplate])
    assertEquals(result, Nil, result.mkString("\n", "\n", "\n"))
  }
}
