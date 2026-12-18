package weft.app

import java.nio.file.{Files, Path}

class SkillInstallSuite extends munit.FunSuite:
  test("the skill is linked once, a second install is a no-op, a foreign folder is not overwritten") {
    val tmp = Files.createTempDirectory("skills")
    val from = Files.createDirectories(tmp.resolve("repo/skills/weft"))
    val to = SkillInstall.target(Some(tmp.resolve("agent").toString))
    assertEquals(SkillInstall.install(from, to)._1, 0)
    assert(Files.isSymbolicLink(to))
    assertEquals(Files.readSymbolicLink(to), from)
    assert(SkillInstall.install(from, to)._2.startsWith("already linked"))
    val other = tmp.resolve("other")
    Files.createDirectories(other.resolve("weft"))
    assertEquals(SkillInstall.install(from, SkillInstall.target(Some(other.toString)))._1, 1)
  }
