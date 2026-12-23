organization := "com.jamesward"

name := "zio-http-mcp"

// Scala 3.9 LTS, so the published artifacts are consumable from the LTS line.
scalaVersion := "3.9.0"

scalacOptions ++= Seq(
  // "-Yexplicit-nulls", // not sure where it went
  "-language:strictEquality",
  // "-Xfatal-warnings", // not sure where it went
  // Pin the emitted bytecode to Java 17 regardless of the JDK running the
  // build, so CI can run on a newer JDK (e.g. Java 25, needed to load the
  // Java 21 tachyon interop dependency at test time) while the published
  // artifacts stay JDK 17 compatible.
  "-release", "17",
)

val zioVersion = "2.1.28"

libraryDependencies ++= Seq(
  "dev.zio" %% "zio"                   % zioVersion,
  "dev.zio" %% "zio-http"              % "3.12.0",
  "dev.zio" %% "zio-schema-derivation" % "1.9.2",
  "dev.zio" %% "zio-schema-json"       % "1.9.2",
  // Subprocesses for the stdio client transport.
  "dev.zio" %% "zio-process"           % "0.8.2",
  // Circuit breaker (suspending a failing webhook endpoint) and bulkhead (bounding outbound POSTs).
  "nl.vroste" %% "rezilience"          % "0.10.6",

  "com.guizmaii" %% "scala-nimbus-jose-jwt-zio" % "4.2.3",

  // YAML 1.2 parser for SKILL.md frontmatter in McpSkillsJars.
  "org.snakeyaml" % "snakeyaml-engine" % "3.2",

  "org.slf4j" % "slf4j-simple" % "2.0.20" % Test,

  "dev.zio" %% "zio-test"           % zioVersion % Test,
  "dev.zio" %% "zio-test-sbt"       % zioVersion % Test,
  "dev.zio" %% "zio-test-magnolia"  % zioVersion % Test,
  // Random values of any Schema, for checking JsonSchemaGen against the codec (JsonSchemaCodecSpec).
  "dev.zio" %% "zio-schema-zio-test" % "1.9.2" % Test,
  // A JSON Schema validator (2020-12), for checking JsonSchemaGen's schemas against the codec's JSON.
  "com.networknt" % "json-schema-validator" % "3.0.9" % Test,

  "org.testcontainers" % "testcontainers" % "2.0.5" % Test,

  "io.modelcontextprotocol.sdk" % "mcp-core"           % "2.2.1" % Test,
  "io.modelcontextprotocol.sdk" % "mcp-json-jackson2"  % "2.2.1" % Test,

  // kpavlov/tachyon — a standalone pure-Java MCP server runtime, used as a
  // third-party interop target for cross-version negotiation tests.
  "dev.tachyonmcp" % "tachyon-core" % "1.1.0" % Test,
  // tachyon's SEP-2663 Tasks extension, for task interop with our client.
  "dev.tachyonmcp" % "tachyon-extensions-tasks" % "1.1.0" % Test,

  // Real SkillsJars (https://skillsjars.com) on the test classpath for McpSkillsJarsSpec.
  "com.skillsjars" % "anthropics__skills__pdf"              % "2026_02_25-3d59511" % Test,
  "com.skillsjars" % "anthropics__skills__brand-guidelines" % "2026_02_25-3d59511" % Test,
)

fork := true

// Tests intentionally contain many ZIOSpec entry points plus two runMain helpers;
// none is the configuration's default application entry point.
Test / mainClass := None

javaOptions ++= {
  val feature = java.lang.Runtime.version().feature()
  if feature >= 24 then Seq(
    // Scala 3.9's LazyVals runtime still uses sun.misc.Unsafe on current JDKs.
    "--sun-misc-unsafe-memory-access=allow",
    // Netty loads its native transport when available.
    "--enable-native-access=ALL-UNNAMED",
  )
  else Seq.empty
}

javaOptions += "-Djava.net.preferIPv4Stack=true"

// Disable Testcontainers' Ryuk reaper for the (forked) test JVM.
//
// Ryuk is a helper container that publishes a host port so it can be signalled
// to reap leaked containers at JVM exit. Under rootless Docker (RootlessKit)
// that published port is allocated from the bottom of the OS ephemeral range
// (32768–60999) — the very same range the ConformanceSpec test server draws
// from via `Server.onAnyOpenPort`. When the two collide, Ryuk fails to start
// with `bind: address already in use` on 0.0.0.0:32768, and because
// `DockerClientFactory` caches that failure on its JVM-wide singleton, every
// subsequent conformance run in the same sbt session then fails fast — turning
// one transient port clash into a persistent failure.
//
// Testcontainers reads this flag only from the process environment (see
// `ResourceReaper.instance()`), so it must be an env var, not a system
// property. With Ryuk disabled it falls back to `JVMHookResourceReaper`, which
// starts no container and publishes no port (it prunes by label from a JVM
// shutdown hook). ConformanceSpec already stops each container in a `finally`
// and uses a one-shot startup check, so cleanup is unaffected.
Test / envVars += "TESTCONTAINERS_RYUK_DISABLED" -> "true"

// McpClientStdioSpec launches stdio MCP servers from the test sources as
// subprocesses, on the test runtime classpath.
Test / javaOptions += Def.uncached {
  val converter = fileConverter.value
  val files = (Test / fullClasspath).value.map(entry => converter.toPath(entry.data).toFile)
  s"-Dtest.classpath=${files.mkString(java.io.File.pathSeparator)}"
}

licenses := Seq("MIT License" -> uri("https://opensource.org/licenses/MIT"))

homepage := Some(uri("https://github.com/jamesward/zio-http-mcp"))

developers := List(
  Developer(
    "jamesward",
    "James Ward",
    "james@jamesward.com",
    uri("https://jamesward.com")
  )
)

Compile / doc / scalacOptions ++= Seq("-doc-root-content", (baseDirectory.value / "README.md").getAbsolutePath)

ThisBuild / versionScheme := Some("semver-spec")

// SkillsJars: extract agent Skills with `./sbta extractSkillsJars`
skillsJarsOutputDir := Some(file(".kiro/skills"))

libraryDependencies += "com.jamesward" % "skills" % "0.0.33" % Skills
