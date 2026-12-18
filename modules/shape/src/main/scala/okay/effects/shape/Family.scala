package okay.effects.shape

import okay.effects.json.Json

/**
 * A TYPE COMPUTED FROM A VALUE (a dependent type), AS DATA: the schema of a record's field made from the values of the
 * fields before it — a table's cell is of the type its column names; a row has one cell per column. The record is a
 * dependent pair (Σ): `Schema.Dep(family)` as a field's schema. A family is data, not a function, so it can be shown to a
 * person, sent over a wire and compared like any schema.
 *  - `Fixed(schema)`: no dependency;
 *  - `Named(at, options)`: the schema the text at `at` names, among `options` (a column's `"type":"int"`);
 *  - `Each(over, item)`: a TUPLE with one place per element of the list at `over`, each the `item` family read in that element;
 *  - `ManyOf(item)`, `OptionalOf(item)`: a list, an optional, of a family.
 * Paths are read from the record (and, inside `Each`, from the element).
 */
sealed trait Family {
  /** the schema this family gives in `ctx` (the record as read so far, or an element of an `Each`) */
  def resolve(ctx: Json): Either[String, Schema]
  /** the fields of the record this family reads (the first step of each of its paths) */
  def reads: Set[String]
}
object Family {
  final case class Fixed(schema: Schema) extends Family {
    def resolve(ctx: Json): Either[String, Schema] = Right(schema)
    def reads: Set[String] = Set.empty
  }
  final case class Named(at: Path, options: Map[String, Schema]) extends Family {
    def resolve(ctx: Json): Either[String, Schema] = at.get(ctx) match {
      case Some(Json.Str(n)) => options.get(n).toRight(s"'$n' names no type (one of ${options.keys.toList.sorted.mkString(", ")})")
      case Some(other) => Left(s"$at: ${Json.kind(other)} names no type")
      case None => Left(s"$at: missing, it names the type")
    }
    def reads: Set[String] = first(at)
  }
  final case class Each(over: Path, item: Family) extends Family {
    def resolve(ctx: Json): Either[String, Schema] = over.get(ctx) match {
      case Some(Json.Arr(xs)) =>
        xs.toList.foldRight[Either[String, List[Schema]]](Right(Nil))((x, acc) =>
          for (s <- item.resolve(x); rest <- acc) yield s :: rest).map(ss => Schema.Tuple(ss.toVector))
      case Some(other) => Left(s"$over: ${Json.kind(other)} is not a list")
      case None => Left(s"$over: missing, it lists the places")
    }
    def reads: Set[String] = first(over)
  }
  final case class ManyOf(item: Family) extends Family {
    def resolve(ctx: Json): Either[String, Schema] = item.resolve(ctx).map(Schema.Many(_, 0, None))
    def reads: Set[String] = item.reads
  }
  final case class OptionalOf(item: Family) extends Family {
    def resolve(ctx: Json): Either[String, Schema] = item.resolve(ctx).map(Schema.Optional(_))
    def reads: Set[String] = item.reads
  }
  private def first(p: Path): Set[String] = p.steps.headOption.collect { case Step.Field(k) => k }.toSet

  /** a record's dependent fields may read only fields before them (a writer writes those first) */
  def wellFormed(fields: Vector[Schema.Field]): List[String] = fields.zipWithIndex.toList.flatMap {
    case (f, i) => f.schema match {
        case Schema.Dep(fam) =>
          val before = fields.take(i).map(_.name).toSet
          fam.reads.filterNot(before).toList.sorted.map(r => s"${f.name}: depends on '$r', which does not come before it")
        case _ => Nil
      }
  }
}
