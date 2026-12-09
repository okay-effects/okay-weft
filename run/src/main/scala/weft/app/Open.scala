package weft.app

import _root_.mlx.Scope
import _root_.mlx.llm.SafeTensors
import weft.mlx.MlxBackend
import weft.models.LmFamily

import java.nio.file.Path

/** THE BACKEND OF A MODEL DIRECTORY, WEIGHTS MAPPED: the files' pages are shared by every process that loads the same
 * model (MLX_SCALA_MMAP=0: read into private memory instead). Only the tensors the family's program reads are mapped;
 * the tier of the tables that stay on the disk is made after the files are aligned (their offsets may move). */
object Open:
  def backend(dir: Path, family: LmFamily): MlxBackend =
    _root_.mlx.Mlx.init()
    val scope = new Scope
    given Scope = scope
    val all = SafeTensors.shards(dir).flatMap(p => SafeTensors.load(p, SafeTensors.mappedByDefault)).toMap
    val (loaded, left) = all.partition((k, _) => family.loads(k))
    left.values.foreach(scope.release)
    MlxBackend(loaded, scope, tier = family.tier(dir))
