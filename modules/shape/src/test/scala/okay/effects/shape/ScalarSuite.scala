package okay.effects.shape

import okay.effects.json.Json
import Json.{Str, num}

class ScalarSuite extends munit.FunSuite {
  import Form._
  /** a fraction: logical (numerator, denominator), physical `9/16` */
  val frac: Shape[(Int, Int)] = Shape.scalar("fraction", (digits ~ lit("/") ~ digits))(t => {
    val Array(a, b) = t.split("/"); if (b.toInt == 0) Left("a denominator of zero") else Right((a.toInt, b.toInt))
  })(f => s"${f._1}/${f._2}")
  final case class Dish(name: String, share: (Int, Int))
  val dish: Shape[Dish] = Shape.record(Shape.field("name", Shape.text), Shape.field("share", frac))(Dish(_, _))(d => (d.name, d.share))

  test("a scalar is written as text of its form and read as its logical value") {
    assertEquals(frac.decode(Str("9/16")), Right((9, 16)))
    assertEquals(frac.encode((9, 16)), Str("9/16"))
    assertEquals(dish.decode(Json.obj("name" -> Str("pie"), "share" -> Str("1/4"))), Right(Dish("pie", (1, 4))))
  }
  test("text not of the form, or refused by parse, is a problem at its place") {
    assert(frac.decode(Str("nine/16")).isLeft)
    assertEquals(frac.decode(Str("1/0")).left.map(_.map(_.message)), Left(List("a denominator of zero")))
    assertEquals(dish.decode(Json.obj("name" -> Str("pie"), "share" -> num(3))).left.map(_.map(_.path)), Left(List(List("share"))))
  }
  test("the form is data: a regex, a JSON Schema pattern, an erased schema that round trips") {
    assertEquals((digits ~ lit("/") ~ digits).regex, "[0-9]+/[0-9]+")
    assertEquals(alt(lit("ab"), digit).regex, "ab|[0-9]")
    assertEquals(seq(alt(lit("a"), lit("b")), digit.times(1, 3)).regex, "(?:a|b)[0-9]{1,3}")
    assertEquals(Json.print(JsonSchema.node(frac.erased)),
      """{"type":"string","pattern":"^[0-9]+/[0-9]+$","x-kind":"fraction"}""")
    val back = Schema.shape.decode(Schema.shape.encode(dish.erased))
    assertEquals(back, Right(dish.erased))
  }
  test("a schema read from a file keeps the form: loose validation") {
    val loose = Schema.loose(frac.erased)
    assert(loose.decode(Str("3/4")).isRight)
    assert(loose.decode(Str("x")).isLeft)
  }
}
