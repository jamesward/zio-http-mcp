package com.jamesward.ziohttp.mcp

import com.networknt.schema.{SchemaRegistry, SpecificationVersion}
import tools.jackson.databind.json.JsonMapper
import zio.*
import zio.json.*
import zio.json.ast.Json
import zio.schema.*
import zio.schema.annotation.*
import zio.schema.codec.JsonCodec as SchemaJsonCodec
import zio.test.*


/**
 * The schema [[JsonSchemaGen]] publishes describes the JSON the codec actually writes, and the codec reads it back:
 * random values of each shape (zio-schema's own `DeriveGen`), encoded as a tool's result is ([[McpJson]]), checked
 * against the generated schema by a JSON Schema 2020-12 validator (networknt's, which the MCP Java SDK's clients use),
 * and decoded again as a tool's input is.
 */
object JsonSchemaCodecSpec extends ZIOSpecDefault:

  enum Color derives Schema, CanEqual:
    case Red, Green
    @caseName("dark-blue") case Blue

  enum Shape derives Schema, CanEqual:
    case Circle(radius: Double)
    case Rect(width: Int, height: Int, label: Option[String])
    case Empty()
    @transientCase case Hidden(secret: String)

  @discriminatorName("kind")
  enum Pet derives Schema, CanEqual:
    case Dog(name: String, good: Boolean)
    case Cat(name: String, lives: Int)

  @noDiscriminator
  enum Amount derives Schema, CanEqual:
    case Exact(value: BigDecimal)
    case Range(from: Int, to: Int, unit: String)

  final case class Key(a: String, b: Int) derives Schema, CanEqual

  enum Tree derives Schema, CanEqual:
    case Leaf(value: Int)
    case Node(left: Tree, right: Tree, tags: List[String])

  final case class Everything(
      @fieldName("display_name") name: String,
      color: Color,
      colors: Set[Color],
      shapes: List[Shape],
      pet: Pet,
      amount: Amount,
      nickname: Option[String],
      counts: Map[String, Int],
      byColor: Map[Color, String],
      byKey: Map[Key, Long],
      at: java.time.Instant,
      every: java.time.Duration,
      id: java.util.UUID,
  ) derives Schema, CanEqual

  private val registry = SchemaRegistry.withDefaultDialect(SpecificationVersion.DRAFT_2020_12)
  private val mapper   = JsonMapper.builder().build()

  /** Random `A`s: each written as a result, valid against `A`'s schema, and read back as an input to the same value. */
  def roundTrips[A](using schema: Schema[A], eq: CanEqual[A, A]): ZIO[Sized, Nothing, TestResult] =
    roundTripsOf(DeriveGen.gen(using schema))

  /** As [[roundTrips]], for the values `keep` keeps (a transient case is never written, so it can't round-trip). */
  def roundTripsWhere[A](keep: A => Boolean)(using schema: Schema[A], eq: CanEqual[A, A]): ZIO[Sized, Nothing, TestResult] =
    roundTripsOf(DeriveGen.gen(using schema).filter(keep))

  /** As [[roundTrips]], with values from `gen` (`DeriveGen` makes recursive values of any depth). */
  def roundTripsOf[A](gen: Gen[Sized, A])(using schema: Schema[A], eq: CanEqual[A, A]): ZIO[Sized, Nothing, TestResult] =
    val published = registry.getSchema(strict(JsonSchemaGen.fromSchema(schema)).toJson)
    val encoder   = McpJson.encoder(schema)
    val decoder   = SchemaJsonCodec.jsonDecoder(schema)
    check(gen): value =>
      val encoded = encoder.encodeJson(value, None).toString
      val errors  = published.validate(mapper.readTree(encoded)).toString
      val decoded = decoder.decodeJson(encoded)
      assertTrue(errors == "[]", decoded == Right(value))

  /**
   * `schema` with no properties allowed beyond those it lists. The codec writes none, so its JSON still validates; an
   * object schema that would take anything (an empty case's) can't hide a schema that doesn't match the JSON.
   */
  def strict(schema: Json): Json = schema match
    case Json.Obj(fields) =>
      val inner = fields.map((k, v) => k -> strict(v))
      if fields.exists(_._1 == "properties") && !fields.exists(_._1 == "additionalProperties") then
        Json.Obj(inner :+ ("additionalProperties" -> Json.Bool(false)))
      else Json.Obj(inner)
    case Json.Arr(items) => Json.Arr(items.map(strict))
    case other           => other

  /** A transient case is never written, so it can't round-trip. */
  def written(shape: Shape): Boolean = shape match
    case Shape.Hidden(_) => false
    case _               => true

  /** Trees at most `depth` deep. */
  def tree(depth: Int): Gen[Sized, Tree] =
    val leaf = Gen.int.map(Tree.Leaf(_))
    if depth <= 0 then leaf
    else Gen.oneOf(leaf, (tree(depth - 1) <*> tree(depth - 1) <*> Gen.listOfBounded(0, 2)(Gen.alphaNumericString)).map(Tree.Node(_, _, _)))

  def spec = suite("JsonSchemaGen describes the codec's JSON")(
    test("a simple enum is its cases' names")(roundTrips[Color]),
    test("an enum's case is wrapped in its name; a transient case is left out")(roundTripsWhere[Shape](written)),
    test("a discriminator names the case inside its object")(roundTrips[Pet]),
    test("no discriminator: the case's object alone")(roundTrips[Amount]),
    test("a recursive type is defined once and referred to")(roundTripsOf(tree(4))),
    test("fields renamed and optional, maps of every kind of key, and types made from strings")(
      roundTripsWhere[Everything](_.shapes.forall(written))
    ),
    test("the schema of a wrapped case names it as the codec does"):
      val json = JsonSchemaGen.fromSchema(Schema[Shape]).toJson
      assertTrue(
        json.contains("\"Circle\""), json.contains("\"required\":[\"Circle\"]"),
        !json.contains("Hidden"),
      )
    ,
    test("a recursive root is an object whose own definition is under $defs"):
      val json = JsonSchemaGen.fromSchema(Schema[Tree])
      assertTrue(json.get("oneOf").isDefined, json.get("$defs").isDefined, json.toJson.contains("\"$ref\""))
  ) @@ TestAspect.samples(200)
