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

class PatchSuite extends munit.FunSuite:
  private val base = """{"model_type":"qwen3","hidden_size":8,"num_hidden_layers":1,"num_attention_heads":2,
    |"num_key_value_heads":1,"head_dim":4,"intermediate_size":16,"vocab_size":32,"eos_token_id":7,"rms_norm_eps":1e-6,
    |"rope_theta":1000000.0,"quantization":{"group_size":64,"bits":4}}""".stripMargin

  private def withPatch(patch: String) = base.replaceFirst("\\{", "{\"okay_patch\": " + patch + ",")

  test("a patch is data: stop tokens replaced or added, read by every platform's family") {
    val plain = weft.models.LmFamily.parse(base).eos
    assertEquals(plain, Set(7))
    assertEquals(weft.models.LmFamily.parse(withPatch("""{"add_eos":[3,4]}""")).eos, Set(7, 3, 4))
    assertEquals(weft.models.LmFamily.parse(withPatch("""{"eos":[5]}""")).eos, Set(5))
  }

  test("a patch that says what it cannot, or a scale that is not above 0, is refused") {
    intercept[IllegalArgumentException](weft.models.LmFamily.parse(withPatch("""{"jar":"x"}""")))
    intercept[IllegalArgumentException](weft.models.LmFamily.parse(withPatch("""{"logit_scale":0}""")))
  }

class PatchLayersSuite extends munit.FunSuite:
  test("layer_scale is for the decoder families: a hybrid model's patch is refused") {
    val e = intercept[IllegalArgumentException](weft.models.LmFamily.parse(
      """{"model_type":"qwen3_5","okay_patch":{"layer_scale":{"1":0.5}}}"""))
    assert(e.getMessage.contains("decoder families"), e.getMessage)
  }
  test("layer_scale names layers by number") {
    intercept[IllegalArgumentException](weft.models.Patch.parse(okay.effects.json.Json.fromText("""{"layer_scale":{"x":1}}""")))
    assertEquals(weft.models.Patch.parse(okay.effects.json.Json.fromText("""{"layer_scale":{"3":0.5}}""")).layerScale, Map(3 -> 0.5f))
  }
  test("a patch with nothing in it and no template is refused") {
    val e = intercept[IllegalArgumentException](Create.patch("never-made2", "mlx-community/Qwen3-0.6B-4bit", "{}"))
    assert(e.getMessage.contains("a patch says something"), e.getMessage)
  }
