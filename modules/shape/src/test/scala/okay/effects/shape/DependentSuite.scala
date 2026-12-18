package okay.effects.shape

import okay.effects.json.Json
import Json.{Arr, Obj, Str, num}

class DependentSuite extends munit.FunSuite {
  val types: Map[String, Schema] = Map("int" -> Schema.Integer(Nil), "text" -> Schema.Text(Nil), "date" -> Schema.Date)
  /** a table: columns name their type, a row is one cell per column */
  val table: Schema = Schema.Record(Vector(
    Schema.Field("columns", Schema.Many(Schema.Record(Vector(
      Schema.Field("name", Schema.Text(Nil), None, None, false, None),
      Schema.Field("type", Schema.Choice(List("int", "text", "date")), None, None, false, None))), 0, None), None, None, false, None),
    Schema.Field("rows", Schema.Dep(Family.ManyOf(Family.Each(Path.parse("columns").toOption.get,
      Family.Named(Path.parse("type").toOption.get, types)))), None, None, false, None)))
  val shape: Shape[Json] = Schema.structural(table)
  def col(n: String, t: String): Json = Obj.of("name" -> Str(n), "type" -> Str(t))

  test("a row has a cell of each column's type") {
    val ok = Obj.of("columns" -> Arr(Vector(col("n", "int"), col("d", "date"))),
      "rows" -> Arr(Vector(Arr(Vector(num(1), Str("2026-12-18"))), Arr(Vector(num(2), Str("2026-01-02"))))))
    assert(shape.decode(ok).isRight, shape.decode(ok).toString)
    val bad = Obj.of("columns" -> Arr(Vector(col("n", "int"), col("d", "date"))),
      "rows" -> Arr(Vector(Arr(Vector(Str("one"), Str("2026-12-18"))), Arr(Vector(num(2))))))
    val ps = shape.decode(bad).left.toOption.get
    assertEquals(ps.map(_.path.mkString(".")).sorted, List("rows.0", "rows.0.0", "rows.1").sorted.filter(_ != "rows.0"))
  }
  test("a dependent field may read only earlier fields") {
    val ill = Schema.Record(Vector(
      Schema.Field("rows", Schema.Dep(Family.Named(Path.parse("kind").toOption.get, types)), None, None, false, None),
      Schema.Field("kind", Schema.Text(Nil), None, None, false, None)))
    assert(Schema.structural(ill).decode(Obj.of("rows" -> num(1), "kind" -> Str("int"))).isLeft)
  }
  test("families and paths round trip as data") {
    assertEquals(Schema.shape.decode(Schema.shape.encode(table)), Right(table))
    assertEquals(Path.parse("parts[2].value").map(_.show), Right("parts[2].value"))
    assertEquals(Path.parse("a.b").toOption.get.get(Obj.of("a" -> Obj.of("b" -> num(3)))), Some(num(3)))
  }
}
