zio-http-mcp
------------

[![javadocs.dev](https://www.javadocs.dev/com.jamesward/zio-http-mcp_3/badge.svg)](https://www.javadocs.dev/com.jamesward/zio-http-mcp_3/latest)

An MCP (Model Context Protocol) server and client library for Scala 3, ZIO, and ZIO HTTP.

Implements the [MCP 2025-11-25 specification](https://modelcontextprotocol.io) with the Streamable HTTP and [stdio](#stdio) transports, SSE streaming, tools, resources, prompts, sampling, elicitation, and progress notifications. The client supports the Streamable HTTP and [stdio](#stdio-servers) transports and OAuth 2.1 authorization — both `client_credentials` and the MCP-spec `authorization_code` + PKCE flow with Client ID Metadata Documents (CIMD).

The library is **dual-era**: it also implements the stateless [MCP 2026-07-28 specification](https://modelcontextprotocol.io/specification/2026-07-28) (final) and negotiates the protocol version per connection. See [Protocol version negotiation](#protocol-version-negotiation).

## Getting Started

Add the dependency to your `build.sbt`:

```scala
libraryDependencies += "com.jamesward" %% "zio-http-mcp" % "<version>"
```

### Minimal Server

```scala
import com.jamesward.ziohttp.mcp.*
import zio.*
import zio.http.*
import zio.schema.*

case class NameInput(name: String) derives Schema

val server = McpServer("my-server", "1.0.0")
  .tool(
    McpTool("greet")
      .description("Greets someone by name")
      .handle: (input: NameInput) =>
        ZIO.succeed(s"Hello, ${input.name}!")
  )

object Main extends ZIOAppDefault:
  def run =
    Server.serve(server.routes).provide(Server.default, McpServer.State.default)
```

## Tools

Tools are the primary way to expose functionality to MCP clients. Define input types as case classes with `derives Schema`, and the library generates JSON Schema automatically.

The generated `inputSchema` and `outputSchema` describe the JSON zio-schema's codec writes and reads, so a client that
builds its input from the schema is understood and one that checks results against it (Claude Code does) accepts
them. An enum of plain cases is a string; any other enum's case is wrapped in its name (`{"Circle": {"radius": 1}}`),
or named by a field with `@discriminatorName("type")`, or bare with `@noDiscriminator`. `@caseName`, `@fieldName`,
`@transientCase`, `@transientField`, `@optionalField` and `@fieldDefaultValue` are followed, and a recursive type is
defined once under `$defs`. `JsonSchemaCodecSpec` checks random values of each shape against their schema.

### handle — Typed Input/Output

The `handle` method has overloads for common cases. Type parameters are inferred where possible.

```scala
case class AddInput(a: Int, b: Int) derives Schema
case class AddOutput(result: Int) derives Schema

// With input, no error — types inferred
val addTool = McpTool("add")
  .description("Adds two numbers")
  .handle: (input: AddInput) =>
    ZIO.succeed(AddOutput(input.a + input.b))

// No input, no error
val timeTool = McpTool("time")
  .description("Returns the current time")
  .handle:
    Clock.instant

// With input and error — error type must be explicit
val divTool = McpTool("divide")
  .description("Divides two numbers")
  .handle[Any, ToolError, AddInput, Double]: input =>
    if input.b == 0 then ZIO.fail(ToolError("Division by zero"))
    else ZIO.succeed(input.a.toDouble / input.b)
```

### Output Types

The output type determines how the result is serialized. The `McpOutput` type class handles this:

| Output type | Behavior |
|---|---|
| `String` | Plain text content, no output schema |
| `ToolContent` | Single content item (text, image, audio, embedded resource) |
| `Chunk[ToolContent]` | Multiple content items |
| Any type with `Schema` | JSON-serialized with `structuredContent` and `outputSchema`; a `None` field is left out, not written as `null` |

```scala
// Returns plain text
.handle: ZIO.succeed("Hello!")

// Returns a single image
.handle: ZIO.succeed(ToolContent.image(base64Data, "image/png"))

// Returns multiple content items
.handle: ZIO.succeed(Chunk(
  ToolContent.text("Here is an image:"),
  ToolContent.image(base64Data, "image/png"),
))

// Returns structured output with schema
case class Result(value: Int) derives Schema
.handle: ZIO.succeed(Result(42))
```

### handleWithContext — With Tool Context

Use `handleWithContext` when your tool needs logging, progress, sampling, or elicitation:

```scala
case class ProcessInput(data: String) derives Schema

val processTool = McpTool("process")
  .description("Processes data with progress")
  .handleWithContext: (input: ProcessInput, ctx: McpToolContext) =>
    for
      _ <- ctx.log(LogLevel.Info, "Starting")
      _ <- ctx.progress(0, 100)
      result <- doWork(input)
      _ <- ctx.progress(100, 100)
    yield s"Done: $result"

// No input — just takes the context
val statusTool = McpTool("status")
  .description("Reports status")
  .handleWithContext: ctx =>
    for _ <- ctx.log(LogLevel.Info, "Status check")
    yield "All systems operational"
```

`McpToolContext` provides:

| Method | Description |
|--------|-------------|
| `ctx.log(level, message)` | Send log notification to client |
| `ctx.progress(current, total)` | Send progress notification (requires `progressToken` in request) |
| `ctx.sample(prompt, maxTokens)` | Request LLM completion from client |
| `ctx.elicit(message, schema)` | Request user input from client with a JSON Schema form |
| `ctx.listRoots` | Ask the client which roots it exposes |
| `ctx.inputs(specs*)` | Ask for several of the above in one round trip |
| `ctx.requestState` / `ctx.setRequestState(s)` | Resume a modern multi-round call from opaque, server-signed state |
| `ctx.clientSupports(capability)` | Whether the client declared `"sampling"`, `"elicitation"`, `"roots"` |

### Asking the client for input

`sample`, `elicit` and `listRoots` all ask the client for something. How that
travels depends on the negotiated revision, and the handler does not have to
care: on a legacy (`2025-11-25`) connection each one is a server-to-client
JSON-RPC request on the SSE back-channel, while a modern (`2026-07-28`) server
is stateless and returns an `input_required` result (MRTR, SEP-2322) that the
client answers by retrying the call.

Ask for several things at once with `ctx.inputs`, so a modern client can fulfil
them together instead of one retry per question. Each input is named, and that
name is the key the client answers under:

```scala
val onboardTool = McpTool("onboard")
  .description("Collects what it needs to onboard someone")
  .handleWithContext[Any, ToolError, Chunk[ToolContent]]: ctx =>
    ctx.inputs(
      InputSpec.elicit("user_name", "What is your name?", nameSchema),
      InputSpec.sample("greeting", "Generate a greeting", 50),
      InputSpec.listRoots("client_roots"),
    ).map: results =>
      val name  = results.elicitation("user_name").content.flatMap(_.get("name")).flatMap(_.asString)
      val roots = results.roots("client_roots").map(_.uri)
      Chunk(ToolContent.text(s"Welcome ${name.getOrElse("stranger")} (${roots.mkString(", ")})"))
```

Under the modern revision the handler is replayed on each retry, so it must be
safe to re-run up to the point where it asks. When it is not — the work before
the question is expensive, or has side effects — carry progress in the request
state instead. The server signs it, so a handler can trust what comes back, and
the client cannot forge or edit it:

```scala
val twoStepTool = McpTool("two_step")
  .description("Collects a name, then a colour")
  .handleWithContext[Any, ToolError, Chunk[ToolContent]]: ctx =>
    val askColour = ctx.elicit("step2", "Favourite colour?", colourSchema)
    ctx.requestState match
      case Some("round-2") => askColour.map(r => Chunk(ToolContent.text(s"done: $r")))
      case Some("round-1") => ctx.setRequestState("round-2") *> askColour
      case _               => ctx.setRequestState("round-1") *> ctx.elicit("step1", "Name?", nameSchema)
```

#### Sharing request state across servers

The state is opaque to the client, but it does travel through it, so the server
has to be able to tell its own state from anything else. By default it signs the
state with a key generated for that server instance — right for a single server,
wrong for a replicated one: a retry that lands on another replica carries state
that replica's key cannot verify, and is rejected with `-32602`.

The store is a state provider, so it lives in the `McpServer.State` layer
alongside the session and task state. Give every replica the same secret and any
of them can serve any round trip — and note that nothing is stored server-side:
the state still rides in the client, so there is no store to replicate.

```scala
Server.serve(server.routes).provide(
  Server.default,
  McpServer.State.layer(McpRequestStateStore.signed(sys.env("MCP_STATE_SECRET"))),
)
```

`McpServer.State.default` is that layer with a key generated per layer instance.
Servers sharing a layer share its store. `statelessRoutes` take no layer, so
configure those on the server itself — which also overrides the layer, if you
want one server to differ:

```scala
server.requestStateStore(McpRequestStateStore.signed(sys.env("MCP_STATE_SECRET")))
```

To keep the state server-side instead — because it is large, or must not be
visible to the client — implement `McpRequestStateStore` over whatever the
deployment already runs, and hand the client only a handle:

```scala
trait McpRequestStateStore:
  def issue(state: String): UIO[String]           // state -> token the client carries
  def resolve(token: String): UIO[Option[String]] // token -> state, None if not ours
```

`McpRequestStateStore.inMemory()` implements that shape (bounded, single
instance) and is the reference to copy for a Redis or database-backed one.

A client only answers what it can, so ask for what it declared:

```scala
val specs = Chunk(
  Option.when(ctx.clientSupports("elicitation"))(InputSpec.elicit("who", "Who are you?", nameSchema)),
  Option.when(ctx.clientSupports("sampling"))(InputSpec.sample("greeting", "Greet them", 50)),
).flatten
```

On a modern (2026-07-28) request, a handler that asks for input the client didn't declare in `_meta.io.modelcontextprotocol/clientCapabilities` doesn't get an `input_required` result. The call fails with `MissingRequiredClientCapabilityError` (`-32021`, HTTP `400`), whose `data.requiredCapabilities` names what's missing, as SEP-2575 requires.

### Tools with ZIO Layers

Tools can declare ZIO environment requirements. These propagate through the server to the routes:

```scala
trait Database:
  def query(sql: String): IO[ToolError, String]

case class QueryInput(sql: String) derives Schema

val queryTool = McpTool("query")
  .description("Runs a database query")
  .handle[Database, ToolError, QueryInput, String]: input =>
    ZIO.serviceWithZIO[Database](_.query(input.sql))

val server = McpServer("my-server", "1.0.0")
  .tool(queryTool)   // needs Database
  .tool(cacheTool)   // needs Cache

// server.routes: Routes[Database & Cache & McpServer.State, Response]
Server.serve(server.routes).provide(
  Server.default,
  McpServer.State.default,
  Database.live,
  Cache.live,
)
```

### Error Handling

Tool handler errors are converted to MCP error responses (`isError: true`) using the `McpError[E]` type class. Built-in instances exist for `ToolError`, `String`, `Throwable`, and `Nothing`.

```scala
enum AppError:
  case NotFound(id: String)
  case Forbidden(reason: String)

given McpError[AppError] with
  def message(e: AppError): String = e match
    case AppError.NotFound(id)      => s"Not found: $id"
    case AppError.Forbidden(reason) => s"Forbidden: $reason"

val tool = McpTool("lookup")
  .handle[Any, AppError, LookupInput, String]: input =>
    if input.id == "missing" then ZIO.fail(AppError.NotFound(input.id))
    else ZIO.succeed(s"Found: ${input.id}")
```

### Tool Annotations

```scala
import OptBool.*

val tool = McpTool("delete_user")
  .description("Deletes a user account")
  .annotations(destructive = True, idempotent = True)
  .handle[Any, ToolError, DeleteInput, String](...)
```

Annotation values use `OptBool` (a tri-state enum: `True`, `False`, `Unset`) to distinguish "not set" from `false`. Available annotations: `readOnly`, `destructive`, `idempotent`, `openWorld`, plus `title: Option[String]`.

### Custom JSON Schema

For tools that need a hand-crafted JSON Schema (e.g., JSON Schema 2020-12 features not covered by ZIO Schema), provide a custom `McpInput` instance:

```scala
import zio.json.ast.Json

given McpInput[Option[Json.Obj]] = McpInput.raw(Json.Obj(Chunk(
  "type" -> Json.Str("object"),
  "properties" -> Json.Obj(Chunk(
    "value" -> Json.Obj(Chunk("type" -> Json.Str("string"))),
  )),
)))

val tool = McpTool("validate")
  .description("Validate data")
  .handle: (args: Option[Json.Obj]) =>
    val value = args.flatMap(_.get("value")).flatMap(_.asString).getOrElse("")
    ZIO.succeed(s"Received: $value")
```

## Resources

Expose data to MCP clients as resources:

```scala
val configResource = McpResource("app://config", "App Config")
  .description("Application configuration")
  .mimeType("application/json")
  .read: uri =>
    ZIO.succeed(Chunk(ResourceContents(
      uri = uri,
      mimeType = Some("application/json"),
      text = Some("""{"debug": false}"""),
    )))
```

### Resource Templates

For parameterized resources using URI templates:

```scala
val userResource = McpResourceTemplate("app://users/{id}", "User")
  .description("User by ID")
  .mimeType("application/json")
  .read: uri =>
    val id = uri.stripPrefix("app://users/")
    ZIO.succeed(Chunk(ResourceContents(
      uri = uri,
      mimeType = Some("application/json"),
      text = Some(s"""{"id": "$id"}"""),
    )))
```

## Prompts

Expose reusable prompt templates:

```scala
val codeReviewPrompt = McpPrompt("code_review")
  .description("Review code for issues")
  .argument("language", "Programming language")
  .argument("code", "Code to review")
  .get: args =>
    val lang = args.getOrElse("language", "unknown")
    val code = args.getOrElse("code", "")
    ZIO.succeed(PromptGetResult(
      messages = Chunk(PromptMessage(
        role = "user",
        content = ToolContent.text(s"Review this $lang code:\n$code"),
      )),
    ))
```

Use `getWithContext` for a prompt that needs the request context — the caller's
principal, or client input. `input_required` is not a `tools/call` special case:
a modern client answers a prompt's question by retrying the `prompts/get`.

```scala
val contextualPrompt = McpPrompt("contextual")
  .description("Elicits its context before rendering")
  .getWithContext: (args, ctx) =>
    ctx.elicit("user_context", "What context should the prompt use?", contextSchema).map: result =>
      val context = result.content.flatMap(_.get("context")).flatMap(_.asString).getOrElse("none")
      PromptGetResult(messages = Chunk(PromptMessage(
        role = Role.User,
        content = ToolContent.text(s"Context: $context"),
      )))
```

## Server Assembly

Combine tools, resources, and prompts into a server:

```scala
val server = McpServer("my-server", "1.0.0")
  .tool(greetTool)
  .tool(queryTool)
  .resource(configResource)
  .resourceTemplate(userResource)
  .prompt(codeReviewPrompt)
```

The server auto-declares capabilities based on what's registered.

### Instructions

The MCP `initialize` result carries an optional `instructions` string — a hint describing how to use the server and its capabilities, analogous to a system prompt, which clients may surface to the LLM. Set it with `.instructions(...)`:

```scala
val server = McpServer("my-server", "1.0.0")
  .instructions("Use the add tool to sum two integers.")
  .tool(addTool)
```

It's unset by default. On the client side, `client.instructions` returns the `Option[String]` the server sent (`None` when the server set none).

For instructions that vary per caller or per mount, pass an `InstructionsSource` to the same `.instructions(...)` — the dynamic analogue of the `String` form. It's consulted on every `initialize` with the request's `McpToolContext` (the authenticated `ctx.principal` and any `ctx.pathParams`), and returns `Option[String]`:

```scala
val server = McpServer("multi", "1.0.0")
  .instructions(InstructionsSource: ctx =>
    ZIO.succeed(ctx.pathParams.get("slug").map(slug => s"You are talking to $slug."))
  )
  .tool(addTool)
  .mountedAtParam("slug")
```

Because `instructions` is a single value rather than a combinable collection like tools/resources, the `String` and `InstructionsSource` forms are **mutually exclusive** — calling either clears the other, last one wins. (This differs from `.tool` / `.toolSource`, which are additive.) `InstructionsSource.const("…")` wraps a fixed string as a source.

The context also carries the client: `ctx.clientInfo` and the extensions it declared in its capabilities (`ctx.extensionCapabilities`, from `initialize` or from a modern request's `_meta`). So the instructions can say different things to clients that support an extension, for example only telling a client that doesn't load [skills over MCP](#skills-over-mcp) where to find them instead:

```scala
val server = McpServer("skills-aware", "1.0.0")
  .instructions(InstructionsSource: ctx =>
    ZIO.succeed(Some(
      if ctx.extensionCapabilities.contains(McpSkills.Id) then "This server's skills are served over MCP."
      else "This server's skills are in the skills/ directory of its repository."
    ))
  )
```

`McpSkillsClient.connect` declares the Skills extension (`McpSkillsClient.declaration`).


### HTTP Endpoints

`server.routes` provides stateful Streamable HTTP with session tracking and SSE:

| Method | Path | Purpose |
|--------|------|---------|
| POST | `/mcp` | All JSON-RPC requests and notifications |
| GET | `/mcp` | SSE stream for server-initiated messages |
| DELETE | `/mcp` | Session cleanup |

### Stateless Mode

`server.statelessRoutes` provides a stateless transport where each request is independent — no session tracking, no SSE, and tool calls return plain JSON:

| Method | Path | Purpose |
|--------|------|---------|
| POST | `/mcp` | All JSON-RPC requests and notifications |
| GET | `/mcp` | 405 Method Not Allowed |
| DELETE | `/mcp` | 405 Method Not Allowed |

In stateless mode:
- `initialize` does not return an `Mcp-Session-Id` header
- No session validation on subsequent requests
- Tool calls return `application/json` instead of SSE
- Sampling and elicitation are not available (no persistent connection for server-to-client requests)

```scala
object Main extends ZIOAppDefault:
  def run =
    Server.serve(server.statelessRoutes).provide(Server.default)
```

### stdio

`server.serveStdio` serves the [stdio transport](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/stdio), for a server an MCP client launches as a subprocess: newline-delimited JSON-RPC on stdin and stdout, until stdin closes.

```scala
object Main extends ZIOAppDefault:
  def run = server.serveStdio
```

Requests are served statelessly, as in stateless mode, and concurrently. A tool call's progress and log notifications are written before its response, and `notifications/cancelled` interrupts the request it names. Both the `initialize` revisions and 2026-07-28 are served. stdout must carry only MCP messages, so while serving, ZIO's default loggers are replaced by one writing to stderr and `System.out` points at stderr (output already bound to the original stdout, like an initialized `scala.Console.out`, is not redirected).

`server.serveStream(input, output)` speaks the same framing over any `InputStream` / `OutputStream`, e.g. a Unix domain socket connection to a long-running server, which the transport specification recommends for custom transports. It returns when `input` ends, interrupting requests still running. Neither has an HTTP layer, so origin checks and HTTP authorization don't apply: with `.auth(...)` configured, pass the `principal` every request acts as.

## Protocol version negotiation

The library supports two protocol revisions and negotiates between them per connection:

- **`2025-11-25` (legacy)** — the `initialize` / `notifications/initialized` handshake, `Mcp-Session-Id` sessions, and server-initiated sampling/elicitation over an SSE back-channel.
- **`2026-07-28` (modern)** — stateless: no handshake and no session. Every request carries its protocol version and client capabilities in `_meta` (`io.modelcontextprotocol/protocolVersion`, `io.modelcontextprotocol/clientInfo`, `io.modelcontextprotocol/clientCapabilities`), `server/discover` advertises capabilities on demand, and server-to-client interactions use the Multi Round-Trip Request (MRTR) pattern instead of an SSE back-channel: the server answers with `resultType: "input_required"` and an `inputRequests` object keyed by correlation id, and the client retries the same call with `inputResponses` keyed by those ids plus the `requestState` string the server issued. It applies to `prompts/get` as much as to `tools/call`.

### Server

`server.routes` is **dual-era** — it serves both revisions on the same endpoint, choosing per request:

- A request carrying modern `_meta` (or naming a modern-only method such as `server/discover`) is validated (over HTTP, `Mcp-Method` is required, as is `Mcp-Name` for `tools/call` / `resources/read` / `prompts/get`; any of `Mcp-Method`, `Mcp-Name`, and `MCP-Protocol-Version` that is present must match the body) and served statelessly. Results are wrapped in the modern envelope (`resultType`, `_meta.io.modelcontextprotocol/serverInfo`, and `ttlMs`/`cacheScope` on cacheable results). An unsupported version returns `400` with `UnsupportedProtocolVersionError` (`-32022`) listing the supported versions; a header mismatch returns `400`/`-32020`; an unknown modern method returns `404`/`-32601`. A modern `tools/call` that opts into request-scoped notifications — a `_meta.progressToken` and/or `_meta.io.modelcontextprotocol/logLevel` — is answered as an SSE stream carrying `notifications/progress` / `notifications/message` (filtered to the requested level) followed by the final result; without the opt-in it stays a single JSON result.
- An `initialize` request selects the legacy handshake + session path, unchanged.

The server also implements the modern **Tasks extension** — see [Tasks](#tasks).

### Client

`McpClient` prefers the newest revision by default and negotiates automatically — it probes `server/discover`, stays modern (stateless) against a modern server, and falls back to the `initialize` handshake against a legacy one:

```scala
// Newest by default: negotiates modern, or falls back to legacy transparently.
ZIO.scoped:
  McpClient.connect("https://example.com/mcp").flatMap: client =>
    client.listTools
```

Pin the era with `preferredVersion`, and supply an `onInputRequest` handler to satisfy a server's sampling, elicitation and `roots/list` requests. Setting it declares the `elicitation`, `sampling` and `roots` client capabilities; without it the client declares none, and a server that needs input answers `-32021`. Against a modern server the client drives the whole MRTR exchange: it answers each request under the id the server asked with, echoes the server's `requestState`, and retries until the call completes. On a legacy session it answers the requests the server sends on a call's SSE stream, and opens the session's standalone `GET` stream for the ones the server sends on its own:

```scala
val config = McpClientConfig(
  serverUrl = "https://example.com/mcp",
  preferredVersion = ProtocolVersion.V2025_11_25,      // force the legacy handshake
  onInputRequest = Some(req => ZIO.succeed(/* answer the sampling/elicitation request */ ???)),
)
```

`client.protocolVersion` reports the negotiated revision.

`listTools` leaves out, with a warning, a tool whose definition the spec rules out, such as an `inputSchema` that isn't a JSON Schema object (`true`, `null`, or missing), so one bad tool doesn't hide the others. It doesn't rewrite such a schema into a valid one.

Over Streamable HTTP the client also:

- mirrors tool parameters a server annotates with `x-mcp-header` into `Mcp-Param-*` headers on `tools/call`, encoded as the 2026-07-28 Streamable HTTP binding says (Base64 for values a header can't carry plainly). It learns the annotations from `listTools`, which leaves out a tool whose annotations are invalid, with a warning. A `HeaderMismatch` (`-32020`) makes it list the tools again and retry once;
- resumes an SSE response the server closes before the result: it reconnects with `GET` and `Last-Event-ID` after the stream's `retry` delay.

A server checks those headers in turn. A modern `tools/call` whose `Mcp-Param-*` header is missing, can't be decoded, or doesn't match the argument it mirrors is refused with `400` and `-32020`. The tool DSL has no setting for `x-mcp-header` yet, so a tool gets one by adding it to its definition's `inputSchema`, as `ConformanceSpec.testParamHeaders` does.

A modern request must carry `io.modelcontextprotocol/protocolVersion` and `io.modelcontextprotocol/clientCapabilities` in its `_meta`. One that doesn't is refused with `-32602` and HTTP `400` (SEP-2575).

Upgrading from 0.15.0: these defaults now follow the 2026-07-28 spec where they didn't.

- **Server.** A modern request without the required `_meta` is refused. `-32021` comes with HTTP `400` on 2026-07-28. Input a client didn't declare is `-32021` rather than `input_required`. `skills/get` carries `ttlMs` and `cacheScope`.
- **Server, with `.auth(...)`.** A token whose `aud` is only the resource's origin is refused; set `McpAuth(acceptOriginAudience = true)` for an authorization server that shortens the `resource` to its origin. It no longer answers `/.well-known/oauth-authorization-server` and `/.well-known/openid-configuration` on its own origin with a 302 to the authorization server. That redirect served an older kiro-cli that ignored the protected resource metadata; kiro-cli 3.5.0 reads it on both engines (`KiroCliDiscoverySpec`), so every client now gets a 404 there.
- **Client.** It declares `elicitation`, `sampling` and `roots` only when `onInputRequest` is set. `listTools` leaves out tools with an invalid `inputSchema` instead of treating it as `{}`. The issuer in authorization-server metadata must match exactly, trailing `/` included. With OAuth, it authorizes on the first `401` rather than before its first request.

The interop specs (TypeScript, Python and Java SDKs, tachyon, `@ai-sdk/mcp`, Mastra, TanStack) pass unchanged, so no quirks mode was needed. The server changes apply to 2026-07-28 requests only, and the clients Claude and ChatGPT use, as `PythonSdkSpec` and the Events specs see them, connect on 2025-11-25.

## Tasks

The [Tasks extension](https://modelcontextprotocol.io/extensions/tasks/overview) (`io.modelcontextprotocol/tasks`, 2026-07-28) lets a long-running `tools/call` answer at once with a durable task handle that the client polls, instead of holding the request open.

Like other extensions, tasks are off until you register them. `McpTasks.inMemory` keeps tasks in a `Ref` in this process:

```scala
val server =
  for tasks <- McpTasks.inMemory
  yield McpServer("my-server", "1.0.0")
    .withExtensions(tasks)
    .tool(deepResearch)
    .tool(bookFlight)
```

`withExtensions` takes one registry, so combine it with others first: `McpSkills(source) ++ tasks` (an `Either`, failing on a duplicate extension or method).

Task creation is server-directed. A client only declares that it can handle tasks, and the tool decides:

```scala
case class ResearchInput(topic: String) derives Schema

val deepResearch = McpTool("deep_research")
  .description("Researches a topic. Slow, so it runs as a task.")
  .taskExecution(TaskExecution.WhenSupported)
  .handleWithContext[Any, ToolError, ResearchInput, String]: (in, ctx) =>
    ZIO.foreachDiscard(1 to 3): step =>
      ctx.progress(step, 3, Some(s"researching ${in.topic} ($step/3)")) *> ZIO.sleep(100.millis)
    .as(s"Research on ${in.topic}: done")
```

| `TaskExecution` | Client declared the extension | Client did not (or is legacy) |
|---|---|---|
| `Never` (default) | synchronous result | synchronous result |
| `WhenSupported` | task | synchronous result |
| `WhenSlow(after)` | synchronous result if the call finishes within `after`, otherwise a task (cancelling the request before then stops the work) | synchronous result |
| `Required` | task | `-32021` naming the extension (legacy sessions still run it synchronously) |

Without the extension registered, `taskExecution` is ignored: every tool answers synchronously and the `tasks/...` methods do not exist (`404`/`-32601`). `taskExecution` also takes the task's `ttl` (default one hour, `None` keeps it until restart) and the `pollInterval` suggested to the client (default 500 ms). A `pollSchedule` makes the suggested interval change as the task runs, so clients back off: each answer about the task (the task handle, `tasks/get`, `notifications/tasks`) suggests the delay the ZIO `Schedule` has reached by the task's age, stepping it from the task's creation as if it had been polled on time, so nothing is kept per poll. For example, `pollSchedule = Some(Schedule.exponential(1.second, 1.2) || Schedule.spaced(30.seconds))` grows from 1 s by 20% a poll up to 30 s. Once the schedule is done, `pollInterval` is suggested again. The extension is advertised in `server/discover`, and not to legacy `2025-11-25` sessions, which cannot use it.

Inside a task the handler runs on a background fiber with the same `McpToolContext`, adapted to the task:

- `ctx.progress(...)` becomes the task's `statusMessage`; `ctx.log` is dropped, since a task has no response stream, and `notifications/message` is not sent for tasks.
- `ctx.elicit` / `ctx.sample` / `ctx.listRoots` / `ctx.inputs` move the task to `input_required` with the requests in `inputRequests`, and the fiber resumes when the client answers through `tasks/update`. The handler is not replayed, unlike MRTR, so it needs no `requestState`.
- A result — including one with `isError: true` — completes the task with that result inlined in `tasks/get`. A defect fails it with a `-32603` JSON-RPC `error`.

```scala
val bookFlight = McpTool("book_flight")
  .description("Books a flight once the user confirms")
  .taskExecution(TaskExecution.WhenSupported)
  .handleWithContext[Any, ToolError, String]: ctx =>
    ctx.elicit("confirm", "Book the flight for $420?", confirmSchema).map: answer =>
      if answer.content.flatMap(_.get("confirm")).contains(Json.Bool(true)) then "Booked"
      else s"Not booked (${answer.action})"
```

The server answers `tasks/get`, `tasks/update`, and `tasks/cancel` (cooperative: the fiber is interrupted and the task ends `cancelled`). Each of them requires the client to declare the extension (`-32021` otherwise), checks `Mcp-Name` against `params.taskId`, and only finds tasks the same caller created — with `.auth(...)`, a task is bound to the principal that started it, and another caller gets the same `-32602` as for an unknown id. Per-tool scopes are checked before a task is created.

Clients can also be told instead of polling. A client that declared the extension sends `subscriptions/listen` with `notifications.taskIds`; the server agrees, in the acknowledgement, to the ones that are that caller's and still live (`taskIds` in its `notifications`), and then sends a `notifications/tasks` carrying each task's full state, as `tasks/get` would return it, now and on each change until the task is terminal. Each notification carries the subscription id (the `subscriptions/listen` request's id) in `_meta`. The stream is SSE over Streamable HTTP and plain notifications on stdio, with keep-alives, until the client closes it. Changes made in this process are sent at once; the store is also re-read every second, for changes another replica made.

### Task storage

Task state goes through an `McpTaskStore`. The in-memory one serves a single process; for a replicated deployment, implement the store over shared storage and pass it to `McpTasks(store)`, so any replica can answer a task's `tasks/get`, `tasks/update`, and `tasks/cancel`:

```scala
trait McpTaskStore:
  def create(record: McpTaskRecord): UIO[Unit]
  def get(taskId: TaskId): UIO[Option[McpTaskRecord]]
  def update(taskId: TaskId)(f: McpTaskRecord => McpTaskRecord): UIO[Option[McpTaskRecord]] // atomic
  def delete(taskId: TaskId): UIO[Unit]

val server =
  for tasks <- McpTasks(myRedisTaskStore)
  yield McpServer("my-server", "1.0.0").withExtensions(tasks).tool(deepResearch)
```

An `McpTaskRecord` is plain data — the `McpTask`, its owner, its expiry, and the input answers received — so it serializes anywhere. The handler itself keeps running in the process that started it: a task waiting for input re-reads the store every `pollInterval`, so an answer that lands on another replica still resumes it, and a cancellation recorded elsewhere ends it on its next read. Interrupting the running fiber right away only happens on the replica that runs it; route `tasks/cancel` there (the `Mcp-Name: <taskId>` header is for that) when prompt cancellation matters.

### Client

`McpClient` always declares the extension on a modern connection, and `callTool` follows a task transparently: it polls `tasks/get` at the server's suggested interval, answers the task's input requests through `onInputRequest` and `tasks/update`, and returns the final `CallToolResult`. Interrupting the call sends `tasks/cancel`.

To work with the task itself — persist its id, poll on your own schedule — use the lower-level operations:

```scala
for
  outcome <- client.startTool("deep_research", Json.Obj("topic" -> Json.Str("Rome")))
  result  <- outcome match
               case ToolCallOutcome.Completed(r) => ZIO.succeed(r)       // the server answered synchronously
               case ToolCallOutcome.Started(task) =>
                 client.getTask(task.taskId) *>                           // tasks/get: an McpTask snapshot
                   client.awaitTask(task.taskId)                          // poll to the end, as callTool does
yield result
```

`updateTask(taskId, responses)` and `cancelTask(taskId)` send `tasks/update` and `tasks/cancel`. `awaitTask` fails with `McpClientError.JsonRpc` when the task `failed`, and with `McpClientError.TaskCancelled` when it was cancelled.

## Protocol extensions

The generalized extension kernel registers a capability and all of its typed operations atomically. Ordinary request/result types use `Schema`-derived wire codecs; an extension can encapsulate a custom `McpWireCodec` when its semantic JSON shape requires one.

```scala
case class SearchParams(query: String) derives Schema
case class SearchResult(matches: Chunk[String]) derives Schema

val registered = for
  id     <- McpExtensionId.parse("dev.example/search")
  method <- McpMethodName.parse("search/query")
  operation = McpOperation[SearchParams, SearchResult](id, method)
  extension = McpServerExtension(
    id,
    Chunk(McpBoundOperation(operation): (params, _) =>
      ZIO.succeed(SearchResult(Chunk(params.query)))
    ),
    Json.Obj("version" -> Json.Num(1)),
  )
  registry <- McpExtensions(extension)
yield McpServer("search", "1.0.0").withExtensions(registry)
```

### Skills over MCP

`McpSkills(...)` always installs `skills/list` and `skills/get` together. `withDirectory` additionally installs `resources/directory/read` and advertises `directoryRead=true`; actual files continue to use core `resources/read`.

```scala
val skillsRegistry = McpSkills.withDirectory(skillsSource, directorySource)
val skillsServer = McpServer("skills", "1.0.0").withExtensions(skillsRegistry)

val useSkills = ZIO.scoped:
  for
    client <- McpSkillsClient.connect(McpClientConfig("https://example.com/mcp"))
    page   <- client.list()
    listed <- ZIO.fromOption(page.skills.headOption)
                .orElseFail(McpClientError.Protocol("No listed skills"))
    entry  <- client.get(listed.uri)
    body   <- client.readSkill(entry.uri) // core resources/read
  yield body
```

`McpSkillUri`, `McpSkillDigest`, and `McpSkillSize` are parsed values. Construct static entries with `McpSkillEntry.static`; it enforces the 512-resource and 16 MiB limits, unique in-skill URIs, and exactly one manifest entry for the skill's `SKILL.md`.

#### SkillsJars

`McpSkillsJars` serves [SkillsJars](https://skillsjars.com) — Agent Skills packaged as JARs on Maven Central under `com.skillsjars` — straight from the classpath. Add the SkillsJars as ordinary dependencies:

```scala
libraryDependencies += "com.skillsjars" % "anthropics__skills__pdf" % "2026_02_25-3d59511"
```

Every `META-INF/skills/<owner>/<repo>/<skill>/SKILL.md` becomes the skill `skill://<owner>/<repo>/<skill>/SKILL.md`, and the files next to it become its static resources, each with a SHA-256 digest. They are listed and fetched through `skills/list`/`skills/get`, browsed through `resources/directory/read`, and read through core `resources/read`:

```scala
val skillsJarsServer =
  for jars <- McpSkillsJars.load
  yield McpServer("skills", "1.0.0")
    .withExtensions(jars.extensions)
    .resourceSource(jars.resources)
```

Your own project's skills load the same way: put them in the same layout under `src/main/resources/META-INF/skills/` (for example `META-INF/skills/my-skill/SKILL.md`, served as `skill://my-skill/SKILL.md`), and they are served alongside any SkillsJars dependencies.

Skills with invalid `SKILL.md` frontmatter, or that go over the static-entry limits (`McpSkillEntry.MaximumResources` files, `MaximumTotalBytes` in total), are left out with a logged warning and listed in `jars.skipped`. The limits are checked while reading, so a jar whose entries inflate past them is never in memory whole, and frontmatter longer than `McpSkillsJars.MaximumFrontmatterChars` or nested deeper than `MaximumFrontmatterFlowDepth` is refused before it reaches the YAML parser. `McpSkillsJars.load(classLoader)` scans a specific class loader instead of the thread's context class loader, and `McpSkillsJars.load(entries)` reads a `Chunk[Path]` of jar files and classpath directories directly (it finds skills in a jar that has no `META-INF/skills/` directory entry, which a class loader misses).

In a GraalVM native image, `McpSkillsJars.load` reads the skills through the image's `resource:` file system. This library's `META-INF/native-image/com.jamesward/zio-http-mcp/reachability-metadata.json` includes everything under `META-INF/skills/` in the image, so a native build needs no extra configuration.

### MCP Apps

Apps support is capability-only on the server. Typed helpers emit only the stable nested `_meta.ui` form, preserve unrelated metadata, and guarantee a meaningful text fallback for clients that do not render Apps.

```scala
val app = for
  uri      <- McpUiUri.parse("ui://weather/dashboard")
  fallback <- McpAppsFallbackText.parse("Weather is sunny")
yield
  val tool = McpApps.tool(
    McpTool("weather").handle(ZIO.succeed(McpApps.result(fallback))),
    McpAppsToolMeta(uri),
  )
  val resource = McpApps.resourceHandler(uri, "weather", McpAppsResourceMeta())(
    ZIO.succeed("<!doctype html><h1>Weather</h1>")
  )
  for
    registry <- McpExtensions(McpApps.serverExtension)
  yield McpServer("weather", "1.0.0")
    .withExtensions(registry)
    .tool(tool)
    .resource(resource)
```

Apps-aware clients advertise `McpApps.clientExtension(McpAppsClientSettings.Html)`, and `McpApps.clientSupportsHtml(ctx)` tells a server whether the client on a request did. The HTTP server intentionally does not route iframe-host `ui/*` methods; those belong to the host/view `postMessage` transport. Display modes, app-registered tools, messages and downloads are all between the view and the host, so they need nothing from the server beyond the metadata below.

`McpAppsToolMeta` is one of:

- `McpAppsToolMeta(uri)` (`View`): a tool whose results the view at `uri` renders. `visibility` defaults to `["model", "app"]`. With `globalEntryPoint = true` the tool is also an entry point: Claude can list the app on its Artifacts page, so people open it without asking (written as `_meta["openai/ui"].entrypoints: [{"type": "global"}]`, the key Claude reads, beside `_meta.ui.resourceUri`). An entry point needs `Model` in its visibility, and should work with `{}` as its arguments.
- `McpAppsToolMeta.AppOnly`: a tool only views call (`visibility: ["app"]`), with no view of its own, such as one that hands a view a short-lived sign-in token for a site it embeds. Hosts keep it out of the model's tools.

`McpAppsResourceMeta` carries the resource's `csp` (`connectDomains`, `resourceDomains`, `frameDomains` for embedded sites, `baseUriDomains`), `permissions`, `domain`, `prefersBorder`, and Claude's `preferredDisplayMode` extension (`Fullscreen` opens the view in Claude's side panel without a click). The helpers write it on both the `resources/list` entry and the `resources/read` content item; Claude reads the content item. `McpApps.claudeDomain(serverUrl)` gives the `domain` Claude expects for a server (an embedded site's `frame-ancestors` lists it, and a view that keeps a session needs it):

```scala
val studio = for
  uri      <- McpUiUri.parse("ui://example/home")
  fallback <- McpAppsFallbackText.parse("Example Studio is open")
yield
  val open = McpApps.tool(
    McpTool("open_studio").description("Open Example Studio.").handle(ZIO.succeed(McpApps.result(fallback))),
    McpAppsToolMeta.View(uri, globalEntryPoint = true),
  )
  val signIn = McpApps.tool(McpTool("sign_in_token").handle(ZIO.succeed("token")), McpAppsToolMeta.AppOnly)
  val home = McpApps.resourceHandler(uri, "studio", McpAppsResourceMeta(
    csp = Some(McpAppsCsp(frameDomains = Chunk("https://editor.example.com"))),
    domain = Some(McpApps.claudeDomain("https://example.com/mcp")),
    preferredDisplayMode = Some(McpAppsDisplayMode.Fullscreen),
  ))(ZIO.succeed("<!doctype html><iframe src=\"https://editor.example.com\"></iframe>"))
  (open, signIn, home)
```

### Events

[Events](https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/seps/3415-events-extension.md) (`io.modelcontextprotocol/events`, SEP-3415) let a client subscribe to things that happen upstream, such as a new incident or a push to a repository. The SEP is accepted, but the extension is new, so this support is experimental and may change with it. `McpEvents(...)` serves `events/list`, and poll (`events/poll`) and push (`events/stream`) delivery for each event type, on 2026-07-28 requests. `McpEvents.withWebhooks(...)` adds [webhook delivery](#webhook-delivery), which ChatGPT can also use on a 2025 session. An event's `data` leaves out a `None` field rather than writing `null`, as its `payloadSchema` describes it.

An event type's events come from one of two places. For an upstream with no history to read, such as webhooks or a message bus, emit them into an `McpEventBuffer`, which keeps a window of them (by age and count) for poll clients and push subscribers. `buffered` can filter or reshape each event per subscription from its arguments, or with `None` leave a subscriber out:

```scala
case class Incident(id: String, severity: String, title: String) derives Schema
case class IncidentFilter(severity: Option[String]) derives Schema

val incidentsServer =
  for incidents <- McpEventBuffer.make[Incident](maxAge = 10.minutes, maxEvents = 10000)
  yield
    val created = McpEvent("incident.created")
      .description("A new incident")
      .buffered[IncidentFilter, Incident](incidents, (filter, incident, _) =>
        Option.when(filter.severity.forall(_ == incident.severity))(incident))
    (incidents, McpEvents(created, ticks).map(McpServer("incidents", "1.0.0").withExtensions(_)))

// From the upstream's webhook handler, with the upstream's own id to deduplicate by:
incidents.emit(Incident("INC-2", "P1", "API down"), eventId = Some("INC-2"))
```

For an upstream you can read from a position (a mailbox's history id, a change feed's offset), write a check function instead: given a cursor, it answers the events since then and the position after them. With no cursor it answers the current position. Poll requests call it directly; each push subscription calls it every `checkInterval` (sooner while `hasMore`). The cursor is opaque to clients, so it can simply be the upstream's:

```scala
case class Tick(second: Long) derives Schema

val ticks: McpEventHandler[Any] =
  McpEvent("clock.tick")
    .description("Fires every second")
    .pollInterval(1.second)
    .check[Any, Unit, Tick](tick)

def tick(request: McpEventRequest[?]): UIO[McpEventBatch[Tick]] =
  Clock.instant.map: now =>
    val current = now.getEpochSecond
    request.cursor.flatMap(_.value.toLongOption) match
      case None => McpEventBatch.empty(Some(McpEventCursor(current.toString)))
      case Some(from) =>
        val upTo = math.min(current, from + request.maxEvents)
        McpEventBatch(
          Chunk.fromIterable((from + 1) to upTo).map(s => McpEventEmit(Tick(s), eventId = Some(s.toString))),
          Some(McpEventCursor(upTo.toString)),
          hasMore = upTo < current,
        )
```

A check function fails with an `McpEventError`: `InvalidParams`, `NotFound`, `Forbidden`, `ResourceExhausted` and `Unsupported` are JSON-RPC errors on a poll and end a push subscription (`notifications/events/terminated`), while `Upstream` is reported on a push stream (`notifications/events/error`) and the next check goes on. Arguments that don't decode as the event type's input are `InvalidParams` (`-32602`); an unknown event type is `NotFound` (`-32023`). Push streams send a heartbeat with the current cursor every 30 seconds (`McpEvents.withHeartbeat(...)` changes it). `pollOnly` and `pushOnly` take a delivery mode away from an event type. Over Streamable HTTP, `events/poll` and `events/stream` must carry the `Mcp-Name` header (`400` `-32020` otherwise).

`McpEventsClient.subscribe` receives a subscription's events whichever way the event type offers them, push first. It reconnects a dropped push stream from its last cursor, treats a stream with no heartbeat for 60 seconds as dropped, drops repeated event ids, and fails with the server's error when the subscription is terminated. A cursor from an `Event` (on push) or a `Heartbeat` is safe to persist and resume from with `cursor = ...`:

```scala
val watch = ZIO.scoped:
  for
    client <- McpEventsClient.connect(McpClientConfig("https://example.com/mcp"))
    _      <- client.subscribe(McpEventName("incident.created"), Json.Obj("severity" -> Json.Str("P1")))
                .collect { case McpEventSignal.Event(incident) => incident }
                .foreach(incident => Console.printLine(incident.data.toJson).orDie)
  yield ()
```

`delivery = Some(McpEventDelivery.Poll)` forces polling, at the interval the server suggests but no faster than `McpEventsSubscribeSettings.pollFloor` (1 second). `list`, `poll` and `stream` are the protocol's own requests, and `McpEventsClient.connectStdio` connects to a stdio server, where each push stream's notifications are routed by its subscription id.

#### Webhook delivery

`McpEvents.withWebhooks` serves `events/subscribe` and `events/unsubscribe` as well, for every event type that offers push. A client subscribes with a callback URL and a Standard Webhooks secret (`whsec_` and the base64 of 24 to 64 random bytes), and the server POSTs each event to the URL, signed (`webhook-id`, `webhook-timestamp`, `webhook-signature`, and `X-MCP-Subscription-Id`). Subscriptions are kept in an `McpWebhookStore`, provided as a layer, and their deliveries run in the scope `withWebhooks` is given, so the subscriptions in the store resume when it opens:

```scala
val webhookEvents: ZIO[McpWebhookStore & Scope, McpEventsError, McpExtensions[Any]] =
  for
    incidents <- McpEventBuffer.make[Incident]()
    created    = McpEvent("incident.created")
                   .buffered[IncidentFilter, Incident](incidents, (filter, incident, _) =>
                     Option.when(filter.severity.forall(_ == incident.severity))(incident))
    events    <- McpEvents.withWebhooks(McpWebhookConfig(maxTtl = 1.hour))(created)
  yield events
```

- **The store.** `McpWebhookStore` is a trait to implement: `get`, `all`, `put`, an atomic `update` and `delete` for subscriptions, `verification` and `putVerification` for verified endpoints, and `durable`, which says whether they survive a restart. The library ships no implementation. One in a `Ref` is enough for one instance with short TTLs: after a restart, each client's next refresh resubscribes from its cursor.
- **Limits.** `maxSubscriptions` caps the subscriptions a server holds, `maxPerUrl` those one owner holds for one callback URL, and `verificationsPerHost` the verification POSTs to one host a minute; past any of them, `events/subscribe` is `ResourceExhausted` (`-32025`). Arguments are decoded before anything is POSTed, and the endpoint is verified before the event type's first read.
- **Authenticated callers only.** A subscription belongs to the caller's principal (its issuer and subject), so `events/subscribe` without one is `Forbidden` (`-32024`): add [`.auth(...)`](#authorization). The event type's check function keeps running for the subscription in the background, with the subscriber's principal on `ctx`, without its token, from the first check on.
- **Anonymous subscriptions.** `McpWebhookConfig(anonymous = true)` accepts callers without a principal, which SEP-3415 forbids. They all share one owner, so anyone who knows a subscription's URL, event name and arguments can unsubscribe it. Every new anonymous subscription is verified, without the per-URL cache, and a new secret on a refresh takes effect only once the endpoint answers a challenge signed with it.
- **Identity.** The subscription id is derived from the principal, URL, event name and arguments, so subscribing again with them refreshes it: a new TTL, a new secret (the old one keeps signing for `secretGrace`), and a `deliveryStatus` in the result. `events/unsubscribe` ends it, and so does a missed refresh.
- **TTL.** `McpWebhookConfig` bounds the lifetime granted (`minTtl`, `maxTtl`, `defaultTtl`). No expiry (`ttlMs: null`) is granted only with `noExpiry = true` and a store whose `durable` is true, and only a durable store gets each subscription's cursor kept current, so delivery resumes from it after a restart.
- **Verification.** Before the first delivery to a URL for a principal, the server POSTs a `verification` envelope and expects its `challenge` echoed back; otherwise `events/subscribe` fails with `CallbackEndpointError` (`-32027`). `preVerified` lists URLs that skip it. Challenges and per-message `webhook-id`s come from `SecureRandom`.
- **Targets.** By default (`McpWebhookTargets.public`) a callback URL must be `https`, and the server connects only to globally routable addresses (an IPv4-mapped IPv6 address is judged as its IPv4 address), checked at every connection with the connection made to the address checked, and never follows a redirect. The endpoint's certificate is checked against the JDK's trust store, host name included. `McpWebhookTargets.unrestricted` is for tests and local development.
- **Delivery.** Each subscription delivers its events in order, retrying a failed one after each of `retryDelays` and then giving up on it. A POST the endpoint doesn't answer within `deliveryTimeout` (5 seconds by default), headers and body, fails as a `timeout`. `410` and `413` aren't retried, and a body over 256 KiB isn't sent. At most `maxConcurrentPosts` POSTs are in flight across all subscriptions, with up to `maxQueuedPosts` waiting (a [rezilience](https://github.com/svroonland/rezilience) bulkhead).
- **Suspension.** A subscription whose endpoint keeps failing (`McpWebhookSuspension`: by default 95% of at least 100 POSTs over 60 minutes, a rezilience circuit breaker) is suspended: its pending event waits without using up its retries, `deliveryStatus.active` is `false`, and every `probeAfter` one POST probes the endpoint. A probe that succeeds or a refresh resumes it; the refresh that does reports `active: false`. A body's `cursor` is the subscription's watermark, safe to persist. A gap is sent as a `gap` envelope, and a subscription the check function ends (`Forbidden`, for example) as a `terminated` envelope.
- **Compatibility.** By default (`McpEventsCompatibility.Spec`) every client gets SEP-3415. No client known today follows it in full, so `McpWebhookConfig(compatibility = McpEventsCompatibility.KnownClients)` adds the workarounds they need:
  - ChatGPT implements an earlier draft. A client that calls itself `openai-mcp` (its `clientInfo` name or `User-Agent`) gets its dialect: `events/list`, `events/subscribe` and `events/unsubscribe` on 2025 sessions too, `-32015` for `CallbackEndpointError`, `events/list` offering webhook delivery alone (and leaving out event types without it), and no `gap` or `terminated` envelopes. A subscription keeps the dialect of its last subscribe, through restarts. Once ChatGPT declares `io.modelcontextprotocol/events` in its capabilities, it gets the spec. In ChatGPT itself (seen 23 Nov 2026, on Plus and Pro), events post as messages for a subscription made in Dot; a Work chat's task gets each event and runs, but its messages don't appear.
  - `capabilities.events` next to `capabilities.extensions` (on 2026-07-28, and on ChatGPT's 2025 sessions): ChatGPT and `@ai-sdk/mcp` 2.0 read only it.
  - The event's `eventId` as its `webhook-id`, rather than a fresh id per message, for a client that doesn't declare the extension (ChatGPT, `@ai-sdk/mcp` 2.0) and for `@tanstack/ai-mcp` 1.3, which declares it: they refuse a delivery whose `webhook-id` isn't the `eventId`.
  - The events methods without the `Mcp-Name` header, which clients on the MCP TypeScript SDK 2.4 (`@mastra/mcp` 2.10, `@ai-sdk/mcp` 2.0) don't send there. One that doesn't match the event name is still refused.

  Upgrading from 0.14.0: `compatibility` replaces `McpWebhookConfig.dialect`, and the default is now the spec for every client, ChatGPT included, so a server for ChatGPT sets `compatibility = McpEventsCompatibility.KnownClients`. A subscription also stores its `webhookId` format (`McpWebhookIdFormat`), chosen on each subscribe.

  `AiSdkEventsSpec`, `TanStackEventsSpec` and `MastraEventsSpec` check each client end to end with `KnownClients`, in a container. `PythonEventsSpec` checks the Python MCP SDK's unreleased Events client (python-sdk PR 3822), which follows SEP-3415, with the default.

- **Logging.** Every events request logs who called (protocol, `clientInfo`, `User-Agent`, principal) and the dialect chosen; `events/subscribe` and `events/unsubscribe` log their arguments and outcome; every POST logs its `webhook-id`, kind, attempt, the endpoint's status or failure, and duration; each subscription's delivery logs as it starts, reads events, retries, gives up and stops. Each detail is a log annotation (`subscription_id`, `webhook_id`, `event`, ...). Secrets and tokens are never logged, and callback URLs are logged without their query; subscription arguments are logged at `INFO`, so an event type whose arguments are sensitive should be logged at `WARN` or above. `McpRequestContext.userAgent` is the request's `User-Agent`.

Not implemented: the receiver's `/.well-known/mcp-webhook-receiver.json`, `throttled`, ed25519 server signatures, and coordination between server instances that share a store: each delivers what it was asked for, and on start every subscription in the store.

The extension kernel's `McpBoundOperation.streaming` is what serves `events/stream`: an operation answered with a stream of notifications and then its result, as SSE over HTTP and as lines on stdio. `McpExtensionClient.requestStream` calls one.

## Authorization

Authorization is opt-in. A server with no `.auth(...)` call behaves exactly as the examples above — no new headers, no new endpoints, no `R` requirement changes. Add `.auth(...)` to enable OAuth 2.1 bearer-token validation conforming to the [MCP authorization spec](https://modelcontextprotocol.io/specification/2026-07-28/basic/authorization) (compatible with `2025-06-18`, `2025-11-25`, and `2026-07-28` — the resource-server requirements are the same across all three).

The library acts as an **OAuth 2.1 Resource Server**. It does not host an authorization server — point at one (Keycloak, Authentik, Auth0, Spring Authorization Server, etc.). DCR (Dynamic Client Registration), CIMD, and the user-consent flow are AS-side concerns.

### Bearer-only servers (no OAuth)

When callers hold a pre-shared token (a header the client is configured with, or one a proxy adds), don't use `.auth(...)`. Wrap the routes in `StaticBearer.aspect`:

```scala
import com.jamesward.ziohttp.mcp.auth.StaticBearer

val routes = server.mcpStatelessRoutes @@ StaticBearer.aspect(token => ZIO.succeed(token == expected))
```

A request without an accepted `Authorization: Bearer <token>` gets HTTP 200 and a JSON-RPC error (`-32001`) that says what is missing, never an HTTP 401 and never a `WWW-Authenticate` challenge. A client takes a 401 as "this server uses OAuth": claude.ai offers "Sign in now (Detected)" and probes `/.well-known/oauth-*`, and Claude Code ends in "Dynamic Client Registration rejected". With the JSON-RPC error on `initialize` the client shows the message instead. A notification without a token gets `202` and is dropped; a `GET` or `DELETE` without one gets `405`.

Some clients check a server before they ask for credentials. claude.ai's connector check POSTs `initialize` without a token and, when that fails, reports that it "couldn't determine how this server signs in". Pass `open = StaticBearer.Handshake` to answer the handshake methods (`initialize`, `notifications/initialized`, `ping`, `server/discover`) without a token. Such a client then sees a regular server, and the first request that needs the token (`tools/list`) gets the `-32001` error that says what to send. A request that does carry a token is always verified, so a wrong token is refused even on the handshake.

```scala
val routes = server.mcpStatelessRoutes @@ StaticBearer.aspect(token => ZIO.succeed(token == expected), open = StaticBearer.Handshake)
```

### Quick Start

```scala
import com.jamesward.ziohttp.mcp.*

import com.jamesward.ziohttp.mcp.auth.*
import zio.*
import zio.http.*

object Main extends ZIOAppDefault:
  def run =
    val program =
      for
        verifier <- TokenVerifier.discoverJwks(issuer = "https://login.jamesward.dev")
        server = McpServer("example", "1.0.0")
          .tool(greetTool)
          .auth(McpAuth(
            authorizationServers = NonEmptyChunk(AuthorizationServer("https://login.jamesward.dev")),
            verifier = verifier,
            requiredScopes = Set(OauthScope("mcp:tools")),
          ))
        _ <- Server.serve(server.statelessRoutes)
      yield ()
    program.provide(Server.default, Client.default)
```

`McpAuth.resourceUri` is optional. When unset, the library derives the resource URI per request from headers in this order: RFC 7239 `Forwarded` → `X-Forwarded-Proto` + `X-Forwarded-Host` → `Host` (HTTP scheme assumed). This works for localhost dev and for platform deployments (Heroku, Cloudflare, AWS ALB, ngrok) that set `X-Forwarded-*` correctly. For production where you don't fully trust the layer in front to set those headers correctly, **pin** to an explicit value:

```scala
.auth(McpAuth(
  resourceUri = Some(ResourceUri.parse("https://mcp.example.com/mcp").toOption.get),
  authorizationServers = NonEmptyChunk(AuthorizationServer("https://login.jamesward.dev")),
  verifier = verifier,
  requiredScopes = Set(OauthScope("mcp:tools")),
))
```

When auth is enabled the library:
- Serves the [RFC 9728 Protected Resource Metadata](https://datatracker.ietf.org/doc/html/rfc9728) document at both `/.well-known/oauth-protected-resource` and `/.well-known/oauth-protected-resource/<path>`.
- Requires every `/mcp` request to carry an `Authorization: Bearer <token>` header.
- Returns `401 Unauthorized` with a `WWW-Authenticate: Bearer realm=…, resource_metadata=…, scope=…` challenge on missing or invalid tokens, and `403 Forbidden` with `error="insufficient_scope"` when scopes are missing.
- Validates token audience binding ([RFC 8707](https://www.rfc-editor.org/rfc/rfc8707)) — only tokens whose `aud` matches the resolved `resourceUri` are accepted.

**Quirk: `acceptOriginAudience`.** Off by default. Some authorization servers shorten the `resource` a client asks for (`https://host/tenant-a`) to its origin (`https://host`) when they mint the token's `aud`, which RFC 8707 §2.1 allows. The server refuses those tokens, since the MCP spec requires it to check that a token was issued for it specifically. `McpAuth(..., acceptOriginAudience = true)` accepts them, at the cost that a token for the origin then works at every path on it, so the mounts of one host no longer keep their tokens apart. `ParameterizedMountAudienceCompatSpec` covers both settings.

### Token Verifiers

`TokenVerifier` is the pluggable seam for token validation. It's responsible for signature, `iss`, `exp`, and `nbf` validation only — audience binding and scope enforcement happen in the auth middleware so that `resourceUri` can be derived per request.

Built-in implementations:

| Verifier | Use when | Requires |
|----------|----------|----------|
| `TokenVerifier.discoverJwks(issuer)` | AS issues JWTs and publishes a JWKS (most common) | `Client` |
| `TokenVerifier.jwks(jwksUri, expectedIssuer)` | JWT validation with a hard-coded JWKS URL (no metadata discovery) | `Client` |
| `TokenVerifier.introspection(endpoint, clientId, clientSecret, expectedIssuer)` | AS issues opaque tokens, or you need real-time revocation | `Client` |
| `TokenVerifier.fromFunction(f)` | Tests, custom flows | `R` you choose |

`discoverJwks` performs RFC 8414 metadata discovery (with an OIDC `/.well-known/openid-configuration` fallback) and caches the JWKS document by `kid`. RSA signatures (RS256/RS384/RS512) are supported in v1.

### Reading the Principal

When auth is configured, `ctx.principal` holds the verified caller identity:

```scala
val whoami = McpTool("whoami")
  .description("Returns the authenticated subject")
  .handleWithContext: ctx =>
    ZIO.succeed(ctx.principal.flatMap(_.subject).getOrElse("anonymous"))
```

`Principal` exposes:

| Field | Meaning |
|-------|---------|
| `subject` | `sub` claim |
| `clientId` | `client_id` / `azp` |
| `scopes` | parsed `scope` claim |
| `audience` | `aud` claim entries |
| `issuer` | `iss` claim |
| `expiresAt` | `exp` claim |
| `claims` | full claim set as `Json.Obj` |

`ctx.principal` returns `None` when auth is not enabled.

### Per-Tool Scopes

Tools can declare additional scope requirements on top of the server-wide `requiredScopes`:

```scala
val deleteUser = McpTool("delete_user")
  .description("Deletes a user account")
  .requireScopes(OauthScope("admin"))
  .handle[Any, ToolError, DeleteInput, String]: input =>
    ZIO.succeed(s"deleted ${input.userId}")
```

Calls without the `admin` scope yield `403 Forbidden` with a step-up challenge:

```
WWW-Authenticate: Bearer realm="mcp",
  resource_metadata="https://mcp.example.com/.well-known/oauth-protected-resource",
  error="insufficient_scope",
  scope="mcp:tools admin"
```

When auth is **not** configured, `.requireScopes(...)` is silently ignored — auth authoring stays fully opt-in.

### Restricting to User-Authenticated Calls

By default, *any* token the AS issues with the right `aud`, `iss`, and `scope` is accepted — including `client_credentials` tokens (machine-to-machine, no human present). For most production MCP servers you'll want to require that a token came from a user-facing flow (`authorization_code` + PKCE, the flow VS Code or Claude Desktop use).

The library doesn't enforce a flow distinction itself, because what counts as "user-authenticated" depends on your AS. The verifier hands you the full JWT claim set in `ctx.principal`; gate inside your tool handlers using whatever signal your AS provides.

Common patterns:

**1. Require specific scopes that your AS only attaches to user flows.**

Most authorization servers can be configured so that scopes like `openid` / `profile` / `offline_access` (or domain-specific ones) are *only* granted to authorization-code flows. Require those scopes server-wide:

```scala
McpAuth(
  resourceUri = …,
  authorizationServers = …,
  verifier = verifier,
  requiredScopes = Set(OauthScope("mcp:tools"), OauthScope("openid")),
)
```

A `client_credentials` token won't have `openid` and will be rejected with a 403 step-up challenge.

**2. Reject tokens where `sub == client_id`.**

In `client_credentials`, the `sub` claim equals the OAuth `client_id`. In an `authorization_code` flow, `sub` is the user's identifier and is distinct from the client ID. This is a heuristic — verify against your specific AS — but generally:

```scala
val tool = McpTool("user_only")
  .handleWithContext[Any, ToolError, Input, String]: (in, ctx) =>
    ctx.principal match
      case Some(p) if p.subject != p.clientId =>
        // user-flow token: sub is the user
        ZIO.succeed(s"hello ${p.subject.getOrElse("anon")}")
      case _ =>
        ZIO.fail(ToolError("This tool requires user authentication"))
```

**3. Check `acr` / `amr` claims.**

If your AS includes [Authentication Context Class Reference](https://www.rfc-editor.org/rfc/rfc8176) claims, you can require specific authentication strengths:

```scala
.handleWithContext: ctx =>
  val isUser = ctx.principal.exists(_.claims.get("amr").exists(_ != zio.json.ast.Json.Null))
  if isUser then ZIO.succeed("ok") else ZIO.fail(ToolError("user auth required"))
```

**4. Pin to an allowlist of client IDs.**

If your deployment knows exactly which OAuth clients are permitted (e.g. only the Claude Desktop client and your own SPA), gate on `clientId`:

```scala
val allowedClients = Set("claude-desktop", "my-internal-spa")

.handleWithContext: ctx =>
  if ctx.principal.flatMap(_.clientId).exists(allowedClients.contains) then …
  else ZIO.fail(ToolError("client not authorized"))
```

For a deployment that wants this enforced uniformly across every tool, the cleanest approach is a small middleware-style helper that wraps each handler — or a custom `TokenVerifier` that fails with `AuthError.Invalid("user authentication required")` for tokens that don't meet your criteria, so the rejection happens at the bearer layer (401) rather than per-tool.

### Authorization Server Requirements

The library works against any AS that:
- Publishes [RFC 8414 Authorization Server Metadata](https://datatracker.ietf.org/doc/html/rfc8414) (or [OIDC Discovery 1.0](https://openid.net/specs/openid-connect-discovery-1_0.html)),
- Supports the [RFC 8707 `resource` parameter](https://www.rfc-editor.org/rfc/rfc8707) (for audience binding),
- Either signs JWTs with a JWKS-published key (preferred) or exposes [RFC 7662 token introspection](https://www.rfc-editor.org/rfc/rfc7662).

For clients with no pre-existing relationship, the AS should support [Client ID Metadata Documents](https://datatracker.ietf.org/doc/html/draft-ietf-oauth-client-id-metadata-document-00) (advertised via `client_id_metadata_document_supported`, the `2026-07-28` spec's preferred mechanism) and/or [RFC 7591 Dynamic Client Registration](https://datatracker.ietf.org/doc/html/rfc7591) (deprecated in `2026-07-28`, retained for backwards compatibility). Both are verified to work against `https://login.jamesward.dev`, which supports open DCR and CIMD.

#### Hosting a Client ID Metadata Document

When using CIMD, the client hosts a JSON document at the HTTPS URL it uses as its `client_id`. Two requirements bite in practice:

- The document's `client_id` **must equal its own URL exactly**. Authorization servers reject a mismatch.
- Serve it as **`Content-Type: application/json`**. A document served as `text/plain` is rejected — which rules out `raw.githubusercontent.com` as a host; a CDN that sets the JSON content type (jsDelivr, for example) or your own server works.

### Running

```scala
object Main extends ZIOAppDefault:
  def run =
    Server.serve(server.routes).provide(
      Server.default,
      McpServer.State.default,
      // ... your layers
    )
```

Or with a custom port:

```scala
Server.serve(server.routes).provide(
  Server.defaultWith(_.binding("0.0.0.0", 8080)),
  McpServer.State.default,
)
```

## Client

The library also ships an MCP **client** for the Streamable HTTP transport and for [stdio servers](#stdio-servers). Connect to a server, and the client performs the `initialize` handshake, sends `notifications/initialized`, tracks the `Mcp-Session-Id`, and sends the negotiated `MCP-Protocol-Version` on every subsequent request. Responses are read whether the server replies with `application/json` or streams a `text/event-stream` (SSE).

`McpClient.connect` requires a `Client` and a `Scope`. The connection — including any OAuth token and the server session — lives for the duration of the scope; on scope close the client issues a best-effort `DELETE` to release the session.

zio-http's `Client.default` accepts any TLS certificate (`ClientSSLConfig.Default` trusts everything). The examples use it for brevity; against a real server, build the `Client` with `ZClient.Config.default.ssl(ClientSSLConfig.FromSystemTrustStore)` so the server's certificate and host name are checked. Webhook deliveries always check them.

```scala
import com.jamesward.ziohttp.mcp.client.*
import zio.*
import zio.http.*
import zio.json.ast.Json

object Main extends ZIOAppDefault:
  def run =
    ZIO.scoped:
      for
        client <- McpClient.connect("https://www.javadocs.dev/mcp")
        _      <- Console.printLine(s"Connected to ${client.serverInfo.name}")
        tools  <- client.listTools
        _      <- Console.printLine(s"Tools: ${tools.map(_.name.value).mkString(", ")}")
        result <- client.callTool("search_artifacts", Json.Obj(Chunk("query" -> Json.Str("zio-http"))))
        _      <- Console.printLine(result.content.mkString)
      yield ()
    .provide(Client.default)
```

The client exposes the core MCP operations:

| Method | MCP request |
|--------|-------------|
| `client.ping` | `ping` |
| `client.listTools` | `tools/list` |
| `client.callTool(name, args)` / `client.callTool(name)` | `tools/call` |
| `client.callTool(name, a)` (typed `a: A` via `Schema`) | `tools/call` |
| `client.callToolAs[B](name, args)` / `callToolAs[A, B](name, a)` | `tools/call` (result decoded into `B`) |
| `client.startTool(name, args)` | `tools/call`, stopping at a task handle ([Tasks](#tasks)) |
| `client.getTask(id)` / `updateTask(id, responses)` / `cancelTask(id)` / `awaitTask(id)` | `tasks/get` / `tasks/update` / `tasks/cancel` |
| `client.listResources` | `resources/list` |
| `client.listResourceTemplates` | `resources/templates/list` |
| `client.readResource(uri)` | `resources/read` |
| `client.complete(ref, argument)` | `completion/complete` |
| `client.listPrompts` | `prompts/list` |
| `client.getPrompt(name, args)` / `client.getPrompt(name)` | `prompts/get` |

Errors surface as a typed `McpClientError`:

| Case | Meaning |
|------|---------|
| `Transport` | the HTTP request itself failed (connection, timeout, TLS, IO), or a stdio server couldn't start or exited |
| `Protocol` | a Streamable HTTP / JSON-RPC framing violation (bad status, garbled body) |
| `JsonRpc(code, message, data)` | the server returned a JSON-RPC error object |
| `Decode` | the `result` payload didn't match the expected type |
| `Auth` | the OAuth flow failed, or a 401 persisted after refreshing the token |
| `ToolFailed` | a typed `callToolAs` call ran but the tool reported `isError: true` |
| `TaskCancelled` | a call the server ran as a task ended `cancelled` |

### Typed tool calls

`callTool`/`callToolAs` have `Schema`-based overloads that reuse the same `zio-schema` codecs the server uses to derive a tool's `inputSchema` and `outputSchema`. When you share the input/output types with the server (or model them yourself), a successful encode/decode round-trip *is* the schema-conformance check — there's no separate JSON Schema validation step, because the codec already enforces required fields, types, and structure.

```scala
import zio.schema.*

case class AddInput(a: Int, b: Int) derives Schema
case class AddOutput(result: Int) derives Schema

// typed input — encoded with the tool's input Schema
result <- client.callTool("add", AddInput(5, 3))

// typed output — structuredContent decoded into AddOutput (decode = validation)
out <- client.callToolAs[AddOutput]("add", Json.Obj(Chunk("a" -> Json.Num(5), "b" -> Json.Num(3))))

// both ends typed
out <- client.callToolAs[AddInput, AddOutput]("add", AddInput(4, 4))
```

`callToolAs` decodes the tool's `structuredContent` (falling back to its text content parsed as JSON). It fails with `McpClientError.ToolFailed` if the tool reported `isError`, or `McpClientError.Decode` if the payload doesn't conform to the expected type. The raw `callTool(name, json)` overload stays as the escape hatch for calling tools whose types you don't have locally — there the server remains the authority on argument validation.

Note that decoding validates *shape, types, and required fields*, not JSON-Schema value constraints (`minimum`, `pattern`, an un-modeled `enum`, …); those are enforced server-side.

### OAuth 2.1 (client_credentials)

For servers that require authorization, supply `OAuthClientCredentials`. The client runs the machine-to-machine `client_credentials` flow with automatic discovery per the [MCP authorization spec](https://modelcontextprotocol.io/specification/2025-11-25/basic/authorization):

1. On the first `401`, read the `resource_metadata` URL from its `WWW-Authenticate` challenge (falling back to the well-known path under the server origin).
2. Fetch the [RFC 9728](https://datatracker.ietf.org/doc/html/rfc9728) Protected Resource Metadata to learn the canonical `resource` (audience) and the `authorization_servers`.
3. Fetch the [RFC 8414](https://datatracker.ietf.org/doc/html/rfc8414) Authorization Server Metadata (OIDC discovery fallback) to learn the `token_endpoint`.
4. Request a token with `grant_type=client_credentials` (HTTP Basic client auth), binding it to the resource via the [RFC 8707](https://www.rfc-editor.org/rfc/rfc8707) `resource` parameter.

The client authorizes when the server asks: its requests go without a token until one is answered `401`, and the challenge's `scope` then picks the scopes. The token is cached and reused until shortly before it expires; a `401` despite a valid-looking token triggers a single refresh-and-retry. When the authorization server returns a client secret, or advertises `token_endpoint_auth_methods_supported`, the client authenticates the way it registered or the server supports (`client_secret_basic`, else `client_secret_post`).

```scala
import com.jamesward.ziohttp.mcp.*
import com.jamesward.ziohttp.mcp.client.*
import zio.*
import zio.http.*

ZIO.scoped:
  for
    client <- McpClient.connect(McpClientConfig(
                serverUrl = "https://mcp.example.com/mcp",
                oauth = Some(OAuthClientCredentials(
                  clientId = "my-client-id",
                  clientSecret = Config.Secret("my-client-secret"),
                  scopes = Set("mcp:tools"),
                )),
              ))
    tools  <- client.listTools
  yield tools
.provide(Client.default)
```

Supply `tokenEndpoint` and/or `resource` on `OAuthClientCredentials` to pin those values and skip the corresponding discovery step.

### OAuth 2.1 (authorization_code + PKCE, CIMD)

For the [MCP `2026-07-28` hardened authorization flow](https://modelcontextprotocol.io/specification/2026-07-28/basic/authorization), supply `OAuthAuthorizationCode`. The client runs the full flow:

1. On the first `401`, read the `resource_metadata` URL and `scope` hint from its `WWW-Authenticate` challenge (falling back to the [RFC 9728](https://datatracker.ietf.org/doc/html/rfc9728) well-known forms — path-inserted first, then root).
2. Fetch the Protected Resource Metadata; **verify its `resource` matches the server URL** (a PRM naming a different resource aborts the flow); pick the advertised authorization server.
3. Discover AS metadata, trying the [RFC 8414](https://datatracker.ietf.org/doc/html/rfc8414) and [OIDC Discovery](https://openid.net/specs/openid-connect-discovery-1_0.html) well-known forms in the spec's priority order (path-aware for issuers with a path component), and verify the metadata `issuer` is identical to the issuer asked for (RFC 8414 §3.3, so not even a trailing `/` may differ).
4. Obtain a client id by the spec's registration priority: pre-registered `clientId` → **Client ID Metadata Documents** (`clientMetadataUrl` used as the `client_id` when the AS advertises `client_id_metadata_document_supported`) → Dynamic Client Registration (deprecated fallback).
5. Send the authorization request with **PKCE S256**, the [RFC 8707](https://www.rfc-editor.org/rfc/rfc8707) `resource` parameter, and `state`; scopes follow the spec's selection strategy (explicit config → `WWW-Authenticate` `scope` hint → PRM `scopes_supported`).
6. Validate the authorization response: `state` round-trip and the [RFC 9207](https://datatracker.ietf.org/doc/html/rfc9207) `iss` parameter (exact string comparison, no normalization; required when the AS advertises `authorization_response_iss_parameter_supported`).
7. Exchange the code (+ `code_verifier` + `resource`) for tokens; refresh via `grant_type=refresh_token` when the token expires.

Then, while it runs:

- **Step-up.** A `403` with `error="insufficient_scope"` whose `scope` asks for something not yet requested starts a new authorization with the union of the scopes requested so far and those challenged, at most twice per request.
- **A new authorization server.** A `401` that a refreshed token doesn't fix makes the client read the protected resource metadata again. If it names another authorization server, the client registers there and authorizes again. A pre-registered `clientId` belongs to the old server, so for it a change is an error.
- **2025-03-26 servers.** A server that names no protected resource metadata, and has none at the well-known URLs, is treated as that revision does: its origin is the authorization server, with RFC 8414 metadata or, without it, the default `/authorize`, `/token` and `/register` endpoints.

```scala
ZIO.scoped:
  for
    client <- McpClient.connect(McpClientConfig(
                serverUrl = "https://mcp.example.com/mcp",
                oauth = Some(OAuthAuthorizationCode(
                  // the client's hosted CIMD document; used as the client_id
                  clientMetadataUrl = Some("https://app.example.com/oauth/client-metadata.json"),
                  redirectUri = "http://127.0.0.1:3000/callback",
                )),
              ))
    tools  <- client.listTools
  yield tools
.provide(Client.default)
```

How the authorization URL reaches the resource owner is pluggable via `OAuthAuthorizationCode.authorization`. The default, `AuthorizationHandler.autoRedirect`, performs the request non-interactively and reads the redirect `Location` — suitable for auto-approving authorization servers and tests. An interactive app supplies its own `AuthorizationHandler` that opens the system browser and captures the redirect on a loopback listener at `redirectUri`.

Pre-registered credentials take priority when set (`clientId` / optional `clientSecret`); with neither `clientId` nor a CIMD-supporting AS, the client falls back to Dynamic Client Registration when the AS has a `registration_endpoint` (registering with `application_type: "native"` for loopback redirect URIs per SEP-837).

The client-side flow is validated two ways: end-to-end in-process tests against a CIMD-capable test IDP (`CimdAuthSpec`), and the official [MCP conformance kit](https://github.com/modelcontextprotocol/conformance)'s client scenarios (`ClientConformanceSpec`): every scenario of the 2025-11-25 and 2026-07-28 revisions, `auth/client-credentials-basic`, and the `sep-2640-client-*` Skills ones. The kit's other auth extensions (`auth/client-credentials-jwt`, `auth/dpop`, `auth/dpop-nonce`, `auth/enterprise-managed-authorization`, `auth/wif-jwt-bearer`) aren't implemented.

### Static auth headers

For an upstream that authenticates with a pre-shared credential — a fixed bearer token or a custom header — rather than the OAuth flow, connect with `McpClient.streamableHttp` (or set `McpClientConfig.headers`). The supplied headers ride every request:

```scala
import zio.http.*

ZIO.scoped:
  for
    url    <- ZIO.fromEither(URL.decode("https://upstream.example.com/mcp")).orDie
    client <- McpClient.streamableHttp(url, Headers(Header.Authorization.Bearer("upstream-token")))
    tools  <- client.listTools
  yield tools
.provide(Client.default)
```

### stdio servers

`McpClient.connectStdio` launches an MCP server as a subprocess and speaks the [stdio transport](https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/stdio): newline-delimited JSON-RPC over the process's stdin and stdout. It needs only a `Scope`, which owns the process: closing it closes the server's stdin, waits for it to exit, and terminates it (then kills it) if it doesn't within `shutdownTimeout`.

```scala
import com.jamesward.ziohttp.mcp.client.*
import zio.*
import zio.json.ast.Json

ZIO.scoped:
  for
    client <- McpClient.connectStdio(McpStdioConfig(
                command = "/usr/local/bin/my-mcp-server",
                args = Chunk("--stdio"),
                env = Map("API_TOKEN" -> "…"),
                stderr = line => ZIO.logInfo(s"server: $line"),
              ))
    tools  <- client.listTools
    result <- client.callTool("echo", Json.Obj("text" -> Json.Str("hi")))
  yield result
```

The protocol is the same as over HTTP. With the default `preferredVersion` the client probes with `server/discover` and falls back to the `initialize` handshake for a legacy server, including one that never answers the probe: after `discoverTimeout` it tries the handshake while the probe stays open, so a modern server that is just slow to start (a JVM, say) still ends up modern. Request metadata rides in the message body, an interrupted call sends `notifications/cancelled`, a legacy server's `ping` is answered, and once the server's stdout ends every pending and later call fails with `McpClientError.Transport`.

## Dynamic tool & resource sources

Static `.tool(...)` / `.resource(...)` capture a fixed set at construction. A **source** is instead consulted on every request, with the request's `McpToolContext` (the authenticated `ctx.principal` and any mount `ctx.pathParams`) in hand — so it can serve a different, access-scoped set per caller and per mount. This is what lets one server front tools/resources that live elsewhere and change over time (e.g. proxying upstream MCP servers).

```scala
val toolSource = new McpToolSource[Any]:
  def listTools(ctx: McpToolContext): ZIO[Any, Nothing, Chunk[ToolDefinition]] =
    ZIO.succeed(Chunk(ToolDefinition(
      name = ToolName("echo"),
      inputSchema = Json.Obj(Chunk("type" -> Json.Str("object"))),
      // Arbitrary `_meta` is carried verbatim (e.g. MCP Apps `_meta.ui.*`).
      meta = Some(Json.Obj(Chunk("ui" -> Json.Obj(Chunk("resourceUri" -> Json.Str("ui://echo")))))),
    )))
  def callTool(name: ToolName, args: Option[Json.Obj], ctx: McpToolContext): ZIO[Any, Nothing, CallToolResult] =
    ZIO.succeed(CallToolResult(content = Chunk(ToolContent.text(s"called ${name.value}"))))

val server = McpServer("proxy", "1.0.0").toolSource(toolSource)
```

Dispatch semantics with a source registered:

- `tools/list` returns the static tools (scope-filtered as usual) **++** `toolSource.listTools(ctx)`; the source's result is assumed already access-scoped.
- `tools/call` tries the static `.tool(...)` first, then falls through to `toolSource.callTool(...)` (an unknown/forbidden name returns an `isError` result rather than failing the channel).
- `resources/list`, `resources/templates/list`, and `resources/read` combine static and `resourceSource` (read tries static/template matches first, then the source).
- `completion/complete` delegates to `resourceSource.complete(...)`.

`McpToolSource` / `McpResourceSource` are contravariant in their environment, like `.tool(...)`; registering one widens the server's `R`. `McpToolSource.empty` / `McpResourceSource.empty` are no-op defaults.

### Parameterised mounts

`mountedAtParam(name)` serves `/<value>` for any single path segment, exposing the captured value to sources as `ctx.pathParams(name)`. One server can then back many logical mounts (e.g. one per tenant/slug), switching behavior on the captured segment:

```scala
val server = McpServer("multi", "1.0.0")
  .toolSource(toolSource)        // reads ctx.pathParams("slug")
  .resourceSource(resourceSource)
  .mountedAtParam("slug")        // serves /<slug> for any slug
```

When auth is configured and `resourceUri` isn't set, a parameterised mount derives its resource URI, and so the audience it accepts, from the `/<value>` the request arrived on, so a token minted for one value isn't valid at another. Set `resourceUri` to pin one host-wide resource instead. `mountedAt` and `mountedAtParam` are mutually exclusive — the last one called wins.
