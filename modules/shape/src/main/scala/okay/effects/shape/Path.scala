package okay.effects.shape

import okay.effects.json.Json

/** A PLACE in a value, by name: a field of a record, an item of a list. `parts[2].value` — the same text a validator
 * writes to say where something is wrong. Data: an edit, a family, a problem name places by it */
sealed trait Step { def show: String }
object Step {
  final case class Field(name: String) extends Step { def show: String = name }
  final case class Index(i: Int) extends Step { def show: String = s"[$i]" }
}

final case class Path(steps: List[Step]) {
  def /(name: String): Path = Path(steps :+ Step.Field(name))
  def apply(i: Int): Path = Path(steps :+ Step.Index(i))
  def ++(that: Path): Path = Path(steps ++ that.steps)
  def isRoot: Boolean = steps.isEmpty
  def parent: Option[Path] = if (isRoot) None else Some(Path(steps.init))
  def last: Option[Step] = steps.lastOption
  def startsWith(p: Path): Boolean = steps.startsWith(p.steps)
  def show: String = steps.zipWithIndex.map {
    case (Step.Field(n), 0) => n
    case (Step.Field(n), _) => "." + n
    case (s, _) => s.show
  }.mkString
  override def toString: String = if (isRoot) "<root>" else show
  /** the value at this place, if there is one */
  def get(v: Json): Option[Json] = steps.foldLeft(Option(v)) { (cur, s) =>
    cur.flatMap(j => (s, j) match {
      case (Step.Field(n), o: Json.Obj) => o.get(n)
      case (Step.Index(i), Json.Arr(xs)) => xs.lift(i)
      case _ => None
    })
  }
}
object Path {
  val root: Path = Path(Nil)
  /** a path from its text (`parts[2].value`) */
  def parse(text: String): Either[String, Path] = {
    val Item = """([^.\[\]]+)|\[(\d+)\]""".r
    val cleaned = text.trim
    if (cleaned.isEmpty || cleaned == "<root>") Right(root)
    else {
      val items = Item.findAllMatchIn(cleaned).toList
      val rebuilt = items.map(_.matched).mkString
      if (rebuilt != cleaned.replace(".", "")) Left(s"not a path: '$text'")
      else Right(Path(items.map(m => if (m.group(1) != null) Step.Field(m.group(1)) else Step.Index(m.group(2).toInt))))
    }
  }
  val shape: Shape[Path] = Shape.text.refine(parse)(_.show)
}
