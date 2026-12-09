package weft.app

class CreateSuite extends munit.FunSuite:
  test("layer maps: pairs, repeat, a list") {
    assertEquals(Create.layerMap("pairs", 6), Vector(0, 0, 2, 2, 4, 4))
    assertEquals(Create.layerMap("repeat:1-2:3", 5), Vector(0, 1, 2, 1, 2, 1, 2, 3, 4))
    assertEquals(Create.layerMap("0, 1,1", 4), Vector(0, 1, 1))
  }

  test("a layer outside the files, or no layer, is refused") {
    intercept[IllegalArgumentException](Create.layerMap("0,9", 4))
    intercept[IllegalArgumentException](Create.layerMap("repeat:2-1:2", 4))
  }

  test("a program's source that reaches out is refused before anything is made") {
    val f = java.nio.file.Files.createTempFile("p", ".scala")
    java.nio.file.Files.writeString(f, "class X(c: String) extends weft.models.LmFamily { val p = new ProcessBuilder() }")
    val e = intercept[RuntimeException](Create.program("never-made", "mlx-community/Qwen3-0.6B-4bit", f))
    assert(e.getMessage.contains("ProcessBuilder"), e.getMessage)
  }
