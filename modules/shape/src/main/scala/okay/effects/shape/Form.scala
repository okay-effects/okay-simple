package okay.effects.shape

/**
 * THE PHYSICAL FORM OF A SCALAR'S TEXT, AS DATA: which strings a value may be written as — a regular language over
 * characters, built of literals, character ranges, sequence, choice and repetition. Data, so that every interpreter
 * reads it its own way: `regex` for JSON Schema and an input pattern, a decoder's quick check, a grammar that lets a
 * model write only texts of the form (a character at a time), a generator of examples.
 */
sealed trait Form {
  def ~(that: Form): Form = Form.Seq(List(this, that))
  def |(that: Form): Form = Form.Alt(List(this, that))
  def * : Form = Form.Rep(this, 0, None)
  def + : Form = Form.Rep(this, 1, None)
  def ? : Form = Form.Rep(this, 0, Some(1))
  def times(min: Int, max: Int): Form = Form.Rep(this, min, Some(max))
  /** this form as a regular expression (`java.util.regex` and ECMAScript read it alike), anchored by the reader */
  def regex: String = Form.render(this)
  /** whether the whole text is of this form */
  def matches(text: String): Boolean = Form.compiled(this).matcher(text).matches()
}
object Form {
  /** exactly this text */
  final case class Lit(text: String) extends Form
  /** one character of the ranges (`'0' -> '9'`) */
  final case class Chars(ranges: List[(Char, Char)]) extends Form
  final case class Seq(parts: List[Form]) extends Form
  final case class Alt(options: List[Form]) extends Form
  final case class Rep(of: Form, min: Int, max: Option[Int]) extends Form

  def lit(text: String): Form = Lit(text)
  def chars(ranges: (Char, Char)*): Form = Chars(ranges.toList)
  def oneOf(cs: String): Form = Chars(cs.toList.map(c => (c, c)))
  val digit: Form = Chars(List(('0', '9')))
  val digits: Form = Rep(digit, 1, None)
  val letter: Form = Chars(List(('a', 'z'), ('A', 'Z')))
  val space: Form = Lit(" ")
  def seq(parts: Form*): Form = Seq(parts.toList)
  def alt(options: Form*): Form = Alt(options.toList)

  private val special = "\\.[]{}()*+?^$|-"
  private def esc(c: Char): String = if (special.indexOf(c) >= 0) "\\" + c else c.toString
  private def paren(f: Form): String = f match {
    case Lit(t) if t.length != 1 => "(?:" + render(f) + ")"
    case Seq(_) | Alt(_) | Rep(_, _, _) => "(?:" + render(f) + ")"
    case _ => render(f)
  }
  def render(f: Form): String = f match {
    case Lit(t) => t.map(esc).mkString
    case Chars(rs) => "[" + rs.map { case (a, b) => if (a == b) esc(a) else esc(a) + "-" + esc(b) }.mkString + "]"
    case Seq(ps) => ps.map(p => p match { case Alt(_) => paren(p); case _ => render(p) }).mkString
    case Alt(os) => os.map(render).mkString("|")
    case Rep(of, 0, Some(1)) => paren(of) + "?"
    case Rep(of, 0, None) => paren(of) + "*"
    case Rep(of, 1, None) => paren(of) + "+"
    case Rep(of, n, None) => paren(of) + "{" + n + ",}"
    case Rep(of, n, Some(m)) if n == m => paren(of) + "{" + n + "}"
    case Rep(of, n, Some(m)) => paren(of) + "{" + n + "," + m + "}"
  }
  private def compiled(f: Form): java.util.regex.Pattern = java.util.regex.Pattern.compile(render(f))
}
