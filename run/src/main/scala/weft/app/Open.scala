package weft.app

import _root_.mlx.Scope
import _root_.mlx.llm.SafeTensors
import weft.mlx.{ExpertTier, MlxBackend}
import weft.models.LmFamily

import java.nio.file.Path

/** THE BACKEND OF A MODEL DIRECTORY, WEIGHTS MAPPED: the files' pages are shared by every process that loads the same
 * model (MLX_SCALA_MMAP=0: read into private memory instead). Only the tensors the family's program reads are mapped;
 * the tier of the tables that stay on the disk is made after the files are aligned (their offsets may move).
 * `slots` (or WEFT_EXPERT_SLOTS) > 0: HOT EXPERTS — a mixture-of-experts layer keeps that many of its experts in memory
 * for a decode step, the others read from the files as picked (SPEC §15.1) */
object Open:
  def backend(dir: Path, family: LmFamily, adapter: Option[Path] = None, slots: Int = sys.env.get("WEFT_EXPERT_SLOTS").flatMap(_.toIntOption).getOrElse(0))
      : MlxBackend =
    _root_.mlx.Mlx.init()
    // the tables' rows read without the OS keeping their pages (F_NOCACHE: they would push the experts' pages out)
    weft.models.TableTier.reader = (file, at, bytes) => _root_.mlx.llm.Rows.read(file, at, bytes)
    val scope = new Scope
    given Scope = scope
    val all = SafeTensors.shards(dir).flatMap(p => SafeTensors.load(p, SafeTensors.mappedByDefault)).toMap
    val (loaded, left) = all.partition((k, _) => family.loads(k))
    left.values.foreach(scope.release)
    val hot = if slots > 0 then Some(HotExperts(dir, slots)).filter(_.enabled) else None
    // an adapter's tensors are weights too, named `lora.<layer>.<proj>.a` / `.b`
    val extra = adapter.fold(Map.empty[String, _root_.mlx.Arr])(p =>
      _root_.mlx.Mlx.loadSafetensors(p.toString).collect { case (k, a) if k.endsWith(".a") || k.endsWith(".b") => s"lora.$k" -> a })
    MlxBackend(loaded ++ extra, scope, tier = family.tier(dir), experts = hot.getOrElse(ExpertTier.none))
