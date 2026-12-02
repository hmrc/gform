/*
 * Copyright 2023 HM Revenue & Customs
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

package uk.gov.hmrc.gform.formtemplate

import cats.data.{ NonEmptyList, ValidatedNel }
import io.circe.{ Json, JsonObject }
import io.circe.jawn.JawnParser
import io.circe.schema.{ Schema, ValidationError }
import uk.gov.hmrc.gform.exceptions.SchemaValidationException

object JsonSchemaValidator {

  val parser = JawnParser(allowDuplicateKeys = false)
  private val compositeConfigModules = Set("hmrc", "email")

  private val authConfigSchemas = Map(
    "hmrc"         -> "hmrcAuthConfig",
    "hmrcVerified" -> "hmrcVerifiedAuthConfig",
    "email"        -> "emailAuthConfig",
    "composite"    -> "compositeAuthConfig",
    "hmrcAny"      -> "hmrcAnyAuthConfig",
    "anonymous"    -> "anonymousAuthConfig"
  )

  def checkSchema(
    json: String,
    schema: String,
    errorParser: (NonEmptyList[ValidationError], Json, Json) => SchemaValidationException
  ): Either[SchemaValidationException, Unit] =
    parser.parse(json) match {
      case Right(originalJson) =>
        val strippedJson = removeUnderscoreKeysAndCommentsPreservingTopId(originalJson)
        validateJson(strippedJson, schema, errorParser)

      case Left(parsingFailure) =>
        Left(SchemaValidationException("Json error: " + parsingFailure))
    }

  private def validateJson(
    filteredJson: Json,
    schema: String,
    errorParser: (NonEmptyList[ValidationError], Json, Json) => SchemaValidationException
  ): Either[SchemaValidationException, Unit] =
    parser.parse(schema) match {
      case Left(parsingFailure) =>
        Left(SchemaValidationException("Schema error: " + parsingFailure))
      case Right(schemaJson) =>
        val selectedSchema = selectAuthConfigSchema(schemaJson, filteredJson)
        val formTemplateSchema: Schema = Schema.load(selectedSchema)
        val validated: ValidatedNel[ValidationError, Unit] = formTemplateSchema.validate(filteredJson)

        validated.leftMap { errors =>
          errorParser(errors, selectedSchema, filteredJson)
        }.toEither
    }

  private def selectAuthConfigSchema(schema: Json, json: Json): Json = {
    val authModulePattern = s"^(${authConfigSchemas.keys.mkString("|")})$$"
    val selectedAuthConfig = json.hcursor
      .downField("authConfig")
      .get[String]("authModule")
      .toOption
      .flatMap(authConfigSchemas.get)
      .fold(
        Json.obj(
          "type"     -> Json.fromString("object"),
          "required" -> Json.arr(Json.fromString("authModule")),
          "properties" -> Json.obj(
            "authModule" -> Json.obj(
              "type"    -> Json.fromString("string"),
              "pattern" -> Json.fromString(authModulePattern)
            )
          )
        )
      )(definition => Json.obj("$ref" -> Json.fromString(s"#/$$defs/$definition")))

    schema.mapObject { root =>
      root("$defs").flatMap(_.asObject) match {
        case Some(definitions) =>
          val withAuthConfig = definitions.add("authConfig", selectedAuthConfig)
          root.add("$defs", Json.fromJsonObject(narrowNestedAuthSchemas(withAuthConfig, json)))
        case None => root
      }
    }
  }

  private def narrowNestedAuthSchemas(definitions: JsonObject, json: Json): JsonObject = {
    val authConfig = json.hcursor.downField("authConfig")
    val isComposite = authConfig.get[String]("authModule").toOption.contains("composite")
    val configs: List[Json] =
      if (isComposite) authConfig.downField("configs").focus.flatMap(_.asArray).toList.flatten else Nil

    val compositeItems: Option[Json] =
      Option.when(configs.nonEmpty) {
        val fallback = Json.obj(
          "type"     -> Json.fromString("object"),
          "required" -> Json.arr(Json.fromString("authModule")),
          "properties" -> Json.obj(
            "authModule" -> Json.obj(
              "enum" -> Json.fromValues(compositeConfigModules.toList.sorted.map(Json.fromString))
            )
          )
        )
        Json.fromValues(configs.map { config =>
          config.hcursor
            .get[String]("authModule")
            .toOption
            .filter(compositeConfigModules)
            .flatMap(authConfigSchemas.get)
            .fold(fallback)(definition => Json.obj("$ref" -> Json.fromString(s"#/$$defs/$definition")))
        })
      }

    val emailTemplateTypes: List[String] =
      (authConfig.focus.toList ++ configs)
        .filter(_.hcursor.get[String]("authModule").toOption.contains("email"))
        .flatMap(_.hcursor.downField("emailCodeTemplate").focus)
        .map(template => if (template.isObject) "object" else if (template.isString) "string" else "")
        .distinct

    val withCompositeItems = compositeItems.fold(definitions) { items =>
      modifyAt(definitions, List("compositeAuthConfig", "properties", "configs", "items"))(_ => items)
    }

    emailTemplateTypes match {
      case templateType :: Nil if templateType.nonEmpty =>
        modifyAt(withCompositeItems, List("emailAuthConfig", "properties", "emailCodeTemplate")) { template =>
          template.hcursor
            .downField("oneOf")
            .focus
            .flatMap(_.asArray)
            .flatMap(_.find(_.hcursor.get[String]("type").toOption.contains(templateType)))
            .getOrElse(template)
        }
      case _ => withCompositeItems
    }
  }

  // Replaces the value found at the given path, leaving the object untouched when the path does not exist
  private def modifyAt(obj: JsonObject, path: List[String])(f: Json => Json): JsonObject =
    path match {
      case Nil        => obj
      case key :: Nil => obj(key).fold(obj)(value => obj.add(key, f(value)))
      case key :: rest =>
        obj(key).flatMap(_.asObject).fold(obj)(nested => obj.add(key, Json.fromJsonObject(modifyAt(nested, rest)(f))))
    }

  private def removeUnderscoreKeysAndCommentsPreservingTopId(json: Json): Json =
    json.arrayOrObject(
      json,
      arr => Json.fromValues(arr.map(removeUnderscoreKeysAndCommentsPreservingTopId)),
      obj =>
        Json.fromJsonObject(
          JsonObject.fromIterable(
            obj.toIterable
              .collect {
                case ("_id", value) => "_id" -> value //keep _id at top level (form ID)
                case (key, value) if !key.startsWith("_") && key != "comment" =>
                  key -> value
              }
              .map { case (k, v) =>
                val cleanedValue = if (v.isObject || v.isArray) removeUnderscoreKeysAndCommentsPreservingTopId(v) else v
                k -> cleanedValue
              }
          )
        )
    )
}
