package com.jamesward.ziohttp.mcp

import com.jamesward.ziohttp.mcp.client.*
import zio.*
import zio.http.*
import zio.json.ast.Json
import zio.test.*
import zio.test.TestAspect.*

import java.net.URLClassLoader
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.security.MessageDigest

// Exercises McpSkillsJars against real SkillsJars pulled in as test-scope dependencies
// (see build.sbt): com.skillsjars:anthropics__skills__pdf and
// com.skillsjars:anthropics__skills__brand-guidelines, plus same-project skills in the
// SkillsJars layout under src/test/resources/META-INF/skills/.
object McpSkillsJarsSpec extends ZIOSpecDefault:
  private val pdfUri = "skill://anthropics/skills/pdf/SKILL.md"
  private val brandUri = "skill://anthropics/skills/brand-guidelines/SKILL.md"
  private val greetingUri = "skill://local-greeting/SKILL.md"
  private val releaseNotesUri = "skill://jamesward/zio-http-mcp/release-notes/SKILL.md"
  private val allUris = Set(pdfUri, brandUri, greetingUri, releaseNotesUri)

  private def classpathBytes(path: String): Array[Byte] =
    val stream = getClass.getClassLoader.getResourceAsStream(path)
    try stream.readAllBytes()
    finally stream.close()

  private def sha256(bytes: Array[Byte]): String =
    "sha256:" + MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"${b & 0xff}%02x").mkString

  private def staticResources(entry: McpSkillEntry): Chunk[McpSkillResource] = entry.resources match
    case McpSkillResources.Static(values) => values.toChunk
    case McpSkillResources.Dynamic        => Chunk.empty

  private def entry(jars: McpSkillsJars, uri: String): IO[String, McpSkillEntry] =
    ZIO.fromOption(jars.entries.find(_.uri.value == uri)).orElseFail(s"Missing $uri")

  private def config(port: Int, version: ProtocolVersion): McpClientConfig =
    McpClientConfig(
      s"http://localhost:$port/mcp",
      preferredVersion = version,
      clientInfo = Implementation("skillsjars-client", "1.0.0"),
    )

  private def errorCode(error: McpClientError): Option[Int] = error match
    case McpClientError.JsonRpc(code, _, _) => Some(code)
    case _                                  => None

  private def exercise(version: ProtocolVersion): ZIO[Server & Client & McpServer.State, Any, TestResult] =
    ZIO.scoped:
      for
        jars      <- McpSkillsJars.load
        server     = McpServer("skillsjars", "1.0.0")
                       .withExtensions(jars.extensions)
                       .resourceSource(jars.resources)
        port      <- Server.install(server.routes)
        client    <- McpClient.connect(config(port, version), McpClientExtensions.empty)
        skills    <- ZIO.fromEither(McpSkillsClient.from(client))
        page      <- skills.list()
        uri       <- ZIO.fromEither(McpSkillUri.parse(pdfUri))
        fetched   <- skills.get(uri)
        body      <- skills.readSkill(uri)
        root      <- skills.readDirectory("skill://anthropics/skills/pdf")
        scripts   <- skills.readDirectory("skill://anthropics/skills/pdf/scripts")
        scriptUri <- ZIO.fromEither(McpSkillResourceUri.parse(
                       "skill://anthropics/skills/pdf/scripts/check_fillable_fields.py"
                     ))
        script    <- skills.readResource(scriptUri)
        listed    <- client.listResources
        missing   <- ZIO.fromEither(McpSkillUri.parse("skill://anthropics/skills/missing/SKILL.md"))
        unknown   <- skills.get(missing).flip
        notDir    <- skills.readDirectory("skill://anthropics/skills/pdf/forms.md").flip
      yield
        val bodyText = body.headOption.flatMap(_.text).getOrElse("")
        assertTrue(
          page.skills.map(_.uri.value).toSet == allUris,
          page.nextCursor.isEmpty,
          fetched == jars.entries.find(_.uri.value == pdfUri).get,
          bodyText.startsWith("---"),
          bodyText.contains("name: pdf"),
          body.headOption.flatMap(_.mimeType).contains("text/markdown"),
          root.resources.find(_.name == "scripts").flatMap(_.mimeType).contains("inode/directory"),
          root.resources.find(_.name == "SKILL.md").map(_.uri).contains(pdfUri),
          root.resources.exists(_.name == "forms.md"),
          scripts.resources.nonEmpty,
          scripts.resources.forall(_.name.endsWith(".py")),
          scripts.resources.exists(_.uri == scriptUri.value),
          script.headOption.flatMap(_.text).exists(_.nonEmpty),
          script.headOption.flatMap(_.mimeType).contains("text/x-python"),
          listed.map(_.uri).toSet == allUris,
          listed.find(_.uri == pdfUri).flatMap(_.description).exists(_.contains("PDF")),
          errorCode(unknown).contains(ErrorCode.InvalidParams.code),
          errorCode(notDir).contains(ErrorCode.InvalidParams.code),
        )

  private def writeSkill(root: Path, path: String, content: String): Task[Unit] =
    ZIO.attemptBlocking:
      val file = root.resolve(path)
      Files.createDirectories(file.getParent)
      Files.writeString(file, content)
      ()

  override def spec =
    suite("McpSkillsJars")(
      test("loads the SkillsJars on the test classpath"):
        for
          jars <- McpSkillsJars.load
          pdf  <- entry(jars, pdfUri)
          _    <- entry(jars, brandUri)
        yield
          val resources = staticResources(pdf)
          assertTrue(
            jars.entries.map(_.uri.value).toSet == allUris,
            jars.skipped.isEmpty,
            pdf.frontmatter.value.get("name").contains(Json.Str("pdf")),
            pdf.frontmatter.value.get("license").flatMap(_.asString).exists(_.contains("LICENSE.txt")),
            resources.head.uri.value == pdfUri,
            resources.exists(_.uri.value == "skill://anthropics/skills/pdf/scripts/check_fillable_fields.py"),
          )
      ,
      test("resource digests and sizes match the jar contents"):
        for
          jars <- McpSkillsJars.load
          pdf  <- entry(jars, pdfUri)
        yield
          val checks = staticResources(pdf).map: resource =>
            val path = "META-INF/skills/" + resource.uri.value.stripPrefix("skill://")
            val bytes = classpathBytes(path)
            resource.digest.value == sha256(bytes) && resource.size.bytes == bytes.length.toLong
          assertTrue(checks.size > 1, checks.forall(ok => ok))
      ,
      test("same-project skills in src/test/resources load alongside the SkillsJars"):
        for
          jars     <- McpSkillsJars.load
          greeting <- entry(jars, greetingUri)
          release  <- entry(jars, releaseNotesUri)
        yield
          val digestsMatch = (staticResources(greeting) ++ staticResources(release)).map: resource =>
            val bytes = classpathBytes("META-INF/skills/" + resource.uri.value.stripPrefix("skill://"))
            resource.digest.value == sha256(bytes) && resource.size.bytes == bytes.length.toLong
          assertTrue(
            greeting.uri.name.value == "local-greeting",
            greeting.frontmatter.value.get("license").contains(Json.Str("MIT")),
            greeting.frontmatter.value.get("metadata").contains(Json.Obj("version" -> Json.Str("1"))),
            staticResources(greeting).map(_.uri.value) == Chunk(
              greetingUri,
              "skill://local-greeting/references/tone.md",
            ),
            release.frontmatter.value.get("description").flatMap(_.asString)
              .exists(_.startsWith("Drafts release notes for zio-http-mcp")),
            staticResources(release).map(_.uri.value) == Chunk(
              releaseNotesUri,
              "skill://jamesward/zio-http-mcp/release-notes/scripts/collect.sh",
            ),
            digestsMatch.forall(ok => ok),
          )
      ,
      test("same-project skills are served over MCP"):
        ZIO.scoped:
          for
            jars     <- McpSkillsJars.load
            server    = McpServer("skills", "1.0.0")
                          .withExtensions(jars.extensions)
                          .resourceSource(jars.resources)
            port     <- Server.install(server.routes)
            skills   <- McpSkillsClient.connect(config(port, ProtocolVersion.V2026_07_28))
            uri      <- ZIO.fromEither(McpSkillUri.parse(greetingUri))
            fetched  <- skills.get(uri)
            body     <- skills.readSkill(uri)
            root     <- skills.readDirectory("skill://local-greeting")
            toneUri  <- ZIO.fromEither(McpSkillResourceUri.parse("skill://local-greeting/references/tone.md"))
            tone     <- skills.readResource(toneUri)
            scripts  <- skills.readDirectory("skill://jamesward/zio-http-mcp/release-notes/scripts")
          yield assertTrue(
            fetched == jars.entries.find(_.uri.value == greetingUri).get,
            body.headOption.flatMap(_.text).exists(_.contains("# Local greeting")),
            root.resources.map(r => r.name -> r.mimeType) == Chunk(
              "references" -> Some("inode/directory"),
              "SKILL.md" -> Some("text/markdown"),
            ),
            tone.headOption.flatMap(_.text).exists(_.contains("Warm, brief")),
            scripts.resources.map(r => r.name -> r.mimeType) == Chunk("collect.sh" -> Some("text/x-shellscript")),
          )
      ,
      test("legacy loopback: list/get/read/directory over the Skills extension"):
        exercise(ProtocolVersion.V2025_11_25)
      ,
      test("modern loopback: list/get/read/directory over the Skills extension"):
        exercise(ProtocolVersion.V2026_07_28)
      ,
      test("README SkillsJars example serves classpath skills"):
        ZIO.scoped:
          for
            jars   <- McpSkillsJars.load
            server  = McpServer("skills", "1.0.0")
                        .withExtensions(jars.extensions)
                        .resourceSource(jars.resources)
            port   <- Server.install(server.routes)
            skills <- McpSkillsClient.connect(config(port, ProtocolVersion.V2026_07_28))
            page   <- skills.list()
          yield assertTrue(page.skills.map(_.uri.name.value).toSet == Set("pdf", "brand-guidelines", "local-greeting", "release-notes"))
      ,
      test("directory classpath entries load, and invalid skills are skipped"):
        ZIO.scoped:
          for
            dir <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("skillsjars")))(dir =>
                     ZIO.attemptBlocking(
                       Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
                     ).orDie
                   )
            _   <- writeSkill(dir, "META-INF/skills/acme/tools/good-skill/SKILL.md",
                     """---
                       |name: good-skill
                       |description: >
                       |  Folded multi-line
                       |  description.
                       |metadata:
                       |  version: "2"
                       |---
                       |# Good
                       |""".stripMargin)
            _   <- writeSkill(dir, "META-INF/skills/acme/tools/good-skill/refs/notes.md", "notes")
            _   <- writeSkill(dir, "META-INF/skills/acme/tools/bad-skill/SKILL.md",
                     "---\nname: other-name\ndescription: mismatch\n---\n")
            _   <- writeSkill(dir, "META-INF/skills/acme/tools/no-frontmatter/SKILL.md", "# nothing\n")
            loader = new URLClassLoader(Array(dir.toUri.toURL), null)
            jars <- McpSkillsJars.load(loader)
            good <- entry(jars, "skill://acme/tools/good-skill/SKILL.md")
            ctx   = McpRequestContext(ProtocolVersion.V2026_07_28)
            refs <- jars.directory.read(ResourceDirectoryReadParams("skill://acme/tools/good-skill/refs"), ctx)
          yield assertTrue(
            jars.entries.size == 1,
            good.frontmatter.value.get("description").contains(Json.Str("Folded multi-line description.\n")),
            good.frontmatter.value.get("metadata").contains(Json.Obj("version" -> Json.Str("2"))),
            staticResources(good).map(_.uri.value) == Chunk(
              "skill://acme/tools/good-skill/SKILL.md",
              "skill://acme/tools/good-skill/refs/notes.md",
            ),
            staticResources(good).last.digest.value == sha256("notes".getBytes(StandardCharsets.UTF_8)),
            refs.resources.map(_.uri) == Chunk("skill://acme/tools/good-skill/refs/notes.md"),
            jars.skipped.map(_.path).toSet == Set(
              "META-INF/skills/acme/tools/bad-skill/SKILL.md",
              "META-INF/skills/acme/tools/no-frontmatter/SKILL.md",
            ),
          )
      ,
      test("load(entries) reads jars directly, also one without directory entries, and classpath directories"):
        ZIO.scoped:
          for
            base <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("skillsjars-entries")))(dir =>
                      ZIO.attemptBlocking(
                        Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
                      ).orDie
                    )
            jar  <- ZIO.attemptBlocking {
                      val file = base.resolve("bare.jar")
                      scala.util.Using.resource(java.util.jar.JarOutputStream(Files.newOutputStream(file))) { out =>
                        out.putNextEntry(java.util.jar.JarEntry("META-INF/skills/acme/jarred/SKILL.md"))
                        out.write("---\nname: jarred\ndescription: From a jar.\n---\n# Jarred\n".getBytes(StandardCharsets.UTF_8))
                        out.closeEntry()
                      }
                      file
                    }
            _    <- writeSkill(base.resolve("classes"), "META-INF/skills/acme/listed/SKILL.md",
                      "---\nname: listed\ndescription: From a directory.\n---\n# Listed\n")
            jars <- McpSkillsJars.load(Chunk(jar, base.resolve("classes"), base.resolve("missing.jar")))
          yield assertTrue(
            jars.entries.map(_.uri.value).toSet == Set("skill://acme/jarred/SKILL.md", "skill://acme/listed/SKILL.md")
          )
      ,
      test("a skill whose files are over the static-entry limits is skipped without reading them whole"):
        ZIO.scoped:
          for
            base <- ZIO.acquireRelease(ZIO.attemptBlocking(Files.createTempDirectory("skillsjars-large")))(dir =>
                      ZIO.attemptBlocking(
                        Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete(_))
                      ).orDie
                    )
            // zeros compress to almost nothing: a small jar whose entries inflate past the limit
            jar  <- ZIO.attemptBlocking {
                      val file = base.resolve("zeros.jar")
                      scala.util.Using.resource(java.util.jar.JarOutputStream(Files.newOutputStream(file))) { out =>
                        out.putNextEntry(java.util.jar.JarEntry("META-INF/skills/acme/zeros/SKILL.md"))
                        out.write("---\nname: zeros\ndescription: Big.\n---\n".getBytes(StandardCharsets.UTF_8))
                        out.closeEntry()
                        out.putNextEntry(java.util.jar.JarEntry("META-INF/skills/acme/zeros/zeros.bin"))
                        val block = new Array[Byte](1024 * 1024)
                        (0 to (McpSkillEntry.MaximumTotalBytes / block.length).toInt).foreach(_ => out.write(block))
                        out.closeEntry()
                        out.putNextEntry(java.util.jar.JarEntry("META-INF/skills/acme/small/SKILL.md"))
                        out.write("---\nname: small\ndescription: Small.\n---\n".getBytes(StandardCharsets.UTF_8))
                        out.closeEntry()
                      }
                      file
                    }
            size <- ZIO.attemptBlocking(Files.size(jar))
            jars <- McpSkillsJars.load(Chunk(jar))
          yield assertTrue(
            size < 1024 * 1024,
            jars.entries.map(_.uri.value) == Chunk("skill://acme/small/SKILL.md"),
            jars.skipped.map(_.path) == Chunk("META-INF/skills/acme/zeros/SKILL.md"),
          )
      ,
      test("deeply nested frontmatter is refused, not a stack overflow"):
        def nested(yaml: String) = McpSkillsJars.parseFrontmatter(s"---\nname: x\ndescription: d\nk: $yaml\n---\n")
        assertTrue(
          nested("[" * 2000 + "]" * 2000).isLeft,
          nested("{a: " * 2000 + "1" + "}" * 2000).isLeft,
          McpSkillsJars.parseFrontmatter("---\n" + "- " * 20000 + "x\n---\n").isLeft,
          nested("[" * 10 + "]" * 10).isRight,
        )
      ,
      test("frontmatter parsing rejects missing and unterminated blocks"):
        assertTrue(
          McpSkillsJars.parseFrontmatter("# no frontmatter").isLeft,
          McpSkillsJars.parseFrontmatter("---\nname: x\n").isLeft,
          McpSkillsJars.parseFrontmatter("---\n- a\n- b\n---\n").isLeft,
          McpSkillsJars.parseFrontmatter("﻿---\r\nname: x\r\n---\r\nbody").contains(
            Json.Obj("name" -> Json.Str("x"))
          ),
        )
      ,
    ).provide(
      Server.defaultWith(_.onAnyOpenPort),
      Client.default,
      McpServer.State.default,
    ) @@ withLiveClock @@ timeout(2.minutes) @@ sequential
