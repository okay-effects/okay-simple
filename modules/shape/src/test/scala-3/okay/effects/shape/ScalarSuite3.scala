package okay.effects.shape

import okay.effects.json.Json

class ScalarSuite3 extends munit.FunSuite:
  enum Kind:
    case Resistor, Source
  final case class Part(name: String, kind: Kind)
  enum Problem:
    case Circuit(parts: List[Part])
    case Other(note: String)

  given Shape[Kind] = Shape.enumeration[Kind]

  test("an enumeration is a choice of case names; a sum can be keyed by `class`"):
    val shape = Shape.derived[Part]
    assertEquals(shape.encode(Part("R1", Kind.Source)), Json.obj("name" -> Json.Str("R1"), "kind" -> Json.Str("source")))
    assertEquals(shape.decode(Json.obj("name" -> Json.Str("R1"), "kind" -> Json.Str("resistor"))), Right(Part("R1", Kind.Resistor)))
    val p = Shape.derivedBy[Problem]("class")
    val j = p.encode(Problem.Other("x"))
    assertEquals(Json.print(j), """{"class":"other","note":"x"}""")
    assertEquals(p.decode(j), Right(Problem.Other("x")))
    assert(p.decode(Json.obj("type" -> Json.Str("other"), "note" -> Json.Str("x"))).isLeft)
    assertEquals(Schema.shape.decode(Schema.shape.encode(p.erased)), Right(p.erased))
