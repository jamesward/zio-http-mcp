package com.jamesward.ziohttp.mcp

import zio.*
import zio.json.ast.Json
import zio.schema.*

import scala.annotation.tailrec
import scala.collection.immutable.ListMap

/**
 * The JSON Schema of the JSON that zio-schema's JSON codec writes and reads for a `Schema`: a tool's
 * `inputSchema` and `outputSchema`. It follows the codec's rules, so a client that builds its input from the schema
 * is understood, and one that checks a result against it (as Claude Code does) accepts it:
 *
 *  - An enum whose cases all have no fields (`simpleEnum`) is a string, the case's name (`@caseName`).
 *  - Any other enum is one of its cases (`oneOf`), each wrapped in an object with the case's name as its only key,
 *    as the codec writes it: `{"Circle": {"radius": 1}}`. With `@discriminatorName("type")` a case is its own object
 *    with `"type"` naming it; with `@noDiscriminator`, any of (`anyOf`) the cases' objects alone, as nothing tells them
 *    apart. `@transientCase` cases are left out.
 *  - A record's fields are named as the codec names them (`@fieldName`), `@transientField` ones are left out, and an
 *    `Option` field, or one with a default (`@optionalField`, `@fieldDefaultValue`), isn't required.
 *  - A map is an object when its keys are written as strings (strings, numbers, UUIDs, simple enums, and types made
 *    from them), otherwise an array of `[key, value]` pairs.
 *  - A recursive type is defined once, under `$defs`, and referred to with `$ref`.
 */
object JsonSchemaGen:

  def fromSchema[A](schema: Schema[A]): Json.Obj =
    val (root, gen) = convert(schema, Gen.empty)
    if gen.defs.isEmpty then root
    else
      // The root itself recursive: its definition is the root (a tool's schema must be an object, not a `$ref`).
      val top = refTarget(root).flatMap(gen.defs.get).getOrElse(root)
      val defs = Json.Obj(Chunk.fromIterable(gen.defs.map((name, d) => name -> (d: Json))))
      Json.Obj(top.fields.filterNot(_._1 == "$defs") :+ ("$defs" -> defs))

  /**
   * What converting has seen so far: the named types it's inside of (to spot a type that contains itself), the
   * definitions of the recursive ones, and the recursive ones still being converted.
   */
  private final case class Gen(inside: List[String], defs: ListMap[String, Json.Obj], recursive: Set[String])

  private object Gen:
    val empty: Gen = Gen(Nil, ListMap.empty, Set.empty)

  private def ref(name: String): Json.Obj = Json.Obj("$ref" -> Json.Str(s"#/$$defs/$name"))

  private def refTarget(obj: Json.Obj): Option[String] =
    obj.get("$ref").flatMap(_.asString).map(_.stripPrefix("#/$defs/"))

  private def nameOf(id: TypeId): Option[String] = id match
    case TypeId.Nominal(packages, objects, typeName) => Some((packages ++ objects :+ typeName).mkString("."))
    case _                                           => None

  /** A named type (record or enum): converted once per path, a `$ref` where it contains itself. */
  private def named(id: TypeId, gen: Gen)(body: Gen => (Json.Obj, Gen)): (Json.Obj, Gen) =
    nameOf(id) match
      case None                                   => body(gen)
      case Some(name) if gen.inside.contains(name) => (ref(name), gen.copy(recursive = gen.recursive + name))
      case Some(name) =>
        val (obj, after) = body(gen.copy(inside = name :: gen.inside))
        val back         = after.copy(inside = gen.inside)
        if after.recursive(name) then (ref(name), back.copy(defs = back.defs + (name -> obj), recursive = back.recursive - name))
        else (obj, back)

  /** Converts each of `schemas` in turn, carrying what's been seen. */
  private def convertAll(schemas: Chunk[Schema[?]], gen: Gen): (Chunk[Json.Obj], Gen) =
    schemas.foldLeft((Chunk.empty[Json.Obj], gen)):
      case ((done, g), s) =>
        val (obj, next) = convert(s, g)
        (done :+ obj, next)

  private def convert(schema: Schema[?], gen: Gen): (Json.Obj, Gen) =
    schema match
      case Schema.Primitive(standardType, _) =>
        (primitiveSchema(standardType), gen)

      case record: Schema.Record[?] =>
        named(record.id, gen)(recordSchema(record, _))

      case Schema.Optional(innerSchema, _) =>
        convert(innerSchema, gen)

      case s @ Schema.Sequence(elementSchema, _, _, _, _) =>
        describedArray(elementSchema, sequenceKind(s.identity), s.annotations, gen)

      case s @ Schema.Set(elementSchema, _) =>
        describedArray(elementSchema, "set", s.annotations, gen)

      case s @ Schema.Map(keySchema, valueSchema, _) =>
        val (value, afterValue) = convert(valueSchema, gen)
        if stringKeys(keySchema) then
          (withDescription(
            Json.Obj(Chunk(
              "type"                 -> Json.Str("object"),
              "additionalProperties" -> value,
              "description"          -> Json.Str(s"a map of ${elementName(keySchema)} to ${elementName(valueSchema)}"),
            )),
            s.annotations,
          ), afterValue)
        else
          val (key, afterKey) = convert(keySchema, afterValue)
          (withDescription(
            Json.Obj(Chunk(
              "type"        -> Json.Str("array"),
              "items"       -> Json.Obj(Chunk(
                                 "type"        -> Json.Str("array"),
                                 "prefixItems" -> Json.Arr(key, value),
                                 "minItems"    -> Json.Num(2),
                                 "maxItems"    -> Json.Num(2),
                               )),
              "description" -> Json.Str(s"a map of ${elementName(keySchema)} to ${elementName(valueSchema)}, as [key, value] pairs"),
            )),
            s.annotations,
          ), afterKey)

      case enum0: Schema.Enum[?] =>
        named(enum0.id, gen)(enumSchema(enum0, _))

      case Schema.Transform(innerSchema, _, _, _, _) =>
        convert(innerSchema, gen)

      case Schema.Lazy(schema0) =>
        convert(schema0(), gen)

      // Anything else (zio-json's `Json`, `DynamicValue`, …) can be any JSON value.
      // Say so with every type, not `{}`: some MCP clients refuse a schema without a
      // validation keyword.
      case _ =>
        (AnyValue, gen)

  private val AnyValue: Json.Obj =
    Json.Obj("type" -> Json.Arr(Chunk("object", "array", "string", "number", "boolean", "null").map(Json.Str(_))))

  private def primitiveSchema(st: StandardType[?]): Json.Obj =
    // Use `eq` for reference equality to avoid strictEquality issues with wildcard types
    if st eq StandardType.StringType then          Json.Obj(Chunk("type" -> Json.Str("string")))
    else if st eq StandardType.BoolType then        Json.Obj(Chunk("type" -> Json.Str("boolean")))
    else if st eq StandardType.IntType then          Json.Obj(Chunk("type" -> Json.Str("integer")))
    else if st eq StandardType.LongType then         Json.Obj(Chunk("type" -> Json.Str("integer")))
    else if st eq StandardType.ShortType then        Json.Obj(Chunk("type" -> Json.Str("integer")))
    else if st eq StandardType.ByteType then         Json.Obj(Chunk("type" -> Json.Str("integer")))
    else if st eq StandardType.FloatType then        Json.Obj(Chunk("type" -> Json.Str("number")))
    else if st eq StandardType.DoubleType then       Json.Obj(Chunk("type" -> Json.Str("number")))
    else if st eq StandardType.BigDecimalType then   Json.Obj(Chunk("type" -> Json.Str("number")))
    else if st eq StandardType.BigIntegerType then   Json.Obj(Chunk("type" -> Json.Str("integer")))
    else if st eq StandardType.UUIDType then         Json.Obj(Chunk("type" -> Json.Str("string"), "format" -> Json.Str("uuid")))
    // The codec writes `()` as an empty object.
    else if st eq StandardType.UnitType then         Json.Obj(Chunk("type" -> Json.Str("object")))
    else                                             Json.Obj(Chunk("type" -> Json.Str("string")))

  /** Whether the codec writes a map with these keys as an object (its keys as strings) rather than as pairs. */
  @tailrec
  private def stringKeys(key: Schema[?]): Boolean = key match
    case Schema.Primitive(st, _) =>
      (st eq StandardType.StringType) || (st eq StandardType.LongType) || (st eq StandardType.IntType) || (st eq StandardType.UUIDType)
    case e: Schema.Enum[?]                => e.annotations.exists(_.isInstanceOf[annotation.simpleEnum])
    case Schema.Transform(inner, _, _, _, _) => stringKeys(inner)
    case Schema.Lazy(inner)                => stringKeys(inner())
    case _                                => false

  private def recordSchema(record: Schema.Record[?], gen: Gen): (Json.Obj, Gen) =
    val fields                = record.nonTransientFields
    val (fieldSchemas, after) = convertAll(fields.map(_.schema), gen)
    val properties = fields.zip(fieldSchemas).map: (field, fieldSchema) =>
      field.fieldName -> (withDescription(fieldSchema, field.annotations): Json)

    val required = fields.collect:
      case field if !isOptional(field.schema) && !field.annotations.exists(defaulted) =>
        Json.Str(field.fieldName)

    val json = Chunk(
      "type"       -> Json.Str("object"),
      "properties" -> Json.Obj(properties),
    ) ++ (if required.nonEmpty then Chunk("required" -> Json.Arr(required)) else Chunk.empty)

    (withDescription(Json.Obj(json), record.annotations), after)

  /** A field the codec fills in when it's missing. (zio-schema gives every field a `defaultValue`: not that.) */
  private def defaulted(annotation: Any): Boolean = annotation match
    case _: zio.schema.annotation.optionalField        => true
    case _: zio.schema.annotation.fieldDefaultValue[?] => true
    case _                                            => false

  /** Pull a JSON Schema `description` out of zio-schema's
   *  `@zio.schema.annotation.description` annotation. zio-schema's derivation
   *  also synthesizes that annotation from a Scaladoc comment, so doc comments
   *  on record types and fields flow through as descriptions automatically. */
  private def descriptionOf(annotations: Chunk[Any]): Option[String] =
    annotations.collectFirst:
      case d: zio.schema.annotation.description => d.text

  /** Attach a `description` to a schema object. Any existing `description` is
   *  replaced (so a field-level annotation overrides the referenced type's own
   *  description) and a `None` annotation leaves the object untouched. */
  private def withDescription(obj: Json.Obj, annotations: Chunk[Any]): Json.Obj =
    descriptionOf(annotations) match
      case Some(desc) =>
        Json.Obj(obj.fields.filterNot(_._1 == "description") :+ ("description" -> Json.Str(desc)))
      case None => obj

  /** An `array` schema for a collection, auto-described from the collection kind
   *  and element type (e.g. `Set[Foo]` -> "a set of Foo"). An explicit
   *  `@description` annotation on the collection schema overrides the generated
   *  text. */
  private def describedArray(elementSchema: Schema[?], kind: String, annotations: Chunk[Any], gen: Gen): (Json.Obj, Gen) =
    val (items, after) = convert(elementSchema, gen)
    (withDescription(
      Json.Obj(Chunk(
        "type"        -> Json.Str("array"),
        "items"       -> items,
        "description" -> Json.Str(s"a $kind of ${elementName(elementSchema)}"),
      )),
      annotations,
    ), after)

  /** The kind label for a `Schema.Sequence`, taken from its identity tag
   *  ("List", "Vector", "Chunk", ...), lowercased. */
  private def sequenceKind(identity: Any): String =
    identity match
      case s: String => s.toLowerCase
      case _         => "list"

  /** A readable simple type name for a schema's element, used in generated
   *  collection descriptions (e.g. "GroupArtifact", "String"). */
  private def elementName(schema: Schema[?]): String =
    Schema.getTypeId(schema) match
      case TypeId.Nominal(_, _, typeName) => typeName
      case _                              => "item"

  @tailrec
  private def isOptional(schema: Schema[?]): Boolean = schema match
    case _: Schema.Optional[?]               => true
    case Schema.Lazy(s)                      => isOptional(s())
    case Schema.Transform(schema = inner)    => isOptional(inner)
    case _                                   => false

  private def enumSchema(enum0: Schema.Enum[?], gen: Gen): (Json.Obj, Gen) =
    val cases = enum0.nonTransientCases
    if enum0.annotations.exists(_.isInstanceOf[annotation.simpleEnum]) then
      (Json.Obj(Chunk("enum" -> Json.Arr(cases.map(c => Json.Str(c.caseName))))), gen)
    else
      val (bodies, after) = convertAll(cases.map(_.schema), gen)
      val oneOf = cases.zip(bodies).map: (c, body) =>
        if enum0.noDiscriminator then body
        else
          enum0.discriminatorName match
            case Some(tag) => tagged(body, tag, c.caseName)
            case None      => wrapped(body, c.caseName): Json
      // Without a discriminator nothing tells the cases apart: the codec takes the first that reads, so any of them.
      val keyword = if enum0.noDiscriminator then "anyOf" else "oneOf"
      (Json.Obj(Chunk(keyword -> Json.Arr(oneOf.map(o => o: Json)))), after)

  /** A case as the codec writes it by default: an object whose only key is the case's name. */
  private def wrapped(body: Json.Obj, caseName: String): Json.Obj =
    Json.Obj(Chunk(
      "type"                 -> Json.Str("object"),
      "properties"           -> Json.Obj(caseName -> body),
      "required"             -> Json.Arr(Json.Str(caseName)),
      "additionalProperties" -> Json.Bool(false),
    ))

  /** A case with a discriminator: its own object, with `tag` naming the case. */
  private def tagged(body: Json.Obj, tag: String, caseName: String): Json.Obj =
    val discriminator = tag -> (Json.Obj("const" -> Json.Str(caseName)): Json)
    body.get("properties") match
      case Some(Json.Obj(props)) =>
        val required = body.get("required") match
          case Some(Json.Arr(names)) => names :+ Json.Str(tag)
          case _                     => Chunk(Json.Str(tag))
        Json.Obj(body.fields.filterNot(f => f._1 == "properties" || f._1 == "required") ++ Chunk(
          "properties" -> Json.Obj(discriminator +: props),
          "required"   -> Json.Arr(required),
        ))
      case _ =>
        // A case that's a `$ref` (a recursive type): the tag beside it.
        Json.Obj("allOf" -> Json.Arr(body, Json.Obj(Chunk(
          "type"       -> Json.Str("object"),
          "properties" -> Json.Obj(discriminator),
          "required"   -> Json.Arr(Json.Str(tag)),
        ))))
