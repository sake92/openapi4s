package ba.sake.openapi4s

import com.typesafe.scalalogging.LazyLogging

import scala.meta.{Term, Type}

object ScalaIdents extends LazyLogging {

  private val identRegex = "[a-zA-Z_][a-zA-Z0-9_]*".r

  // words that cannot be used as plain Scala 3 identifiers
  private val keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "forSome",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "this",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield"
  )

  /** Returns true if raw can be used as a plain Scala 3 identifier. */
  def isValid(raw: String): Boolean =
    raw.nonEmpty && raw != "_" && identRegex.matches(raw) && !keywords.contains(raw)

  /** Backticks raw when it is not a valid plain identifier. The backticks are syntax-only: the identifier string (and
    * thus derived JSON wire keys) stays unchanged.
    */
  def sanitize(raw: String): String =
    if (isValid(raw)) raw else s"`${raw}`"

  // members of Any/AnyRef/Product that cannot be overridden by a case class param or enum case
  private val reservedTermNames = Set(
    "toString",
    "hashCode",
    "productArity",
    "productPrefix",
    "productIterator",
    "wait",
    "notify",
    "clone",
    "finalize"
  )

  def termName(raw: String): Term.Name = {
    val sanitized = if (reservedTermNames(raw)) {
      logger.debug(s"Identifier '${raw}' is reserved in Scala, renaming it to '${raw}_'")
      s"${raw}_"
    } else raw
    Term.Name(sanitized)
  }

  /** A plain identifier for a pattern variable. Backticks cannot be used there: in a pattern, `` `type` `` matches an
    * existing value instead of binding a new variable. So invalid chars become `_` and keywords get a `_` suffix.
    */
  def patVarName(raw: String): Term.Name = {
    val replaced = raw.map(c => if (c.isLetterOrDigit || c == '_') c else '_')
    val prefixed = if (replaced.isEmpty || replaced.head.isDigit) s"_${replaced}" else replaced
    val plain = if (isValid(prefixed)) prefixed else s"${prefixed}_"
    termName(plain)
  }

  /** A camelCase identifier for a method parameter, whose name is not on the wire, e.g. `X-Request-Id` becomes
    * `xRequestId` and `page[size]` becomes `pageSize`. A valid identifier stays as it is.
    */
  def paramName(raw: String): Term.Name =
    if (isValid(raw)) termName(raw)
    else {
      val words = raw.split("[^a-zA-Z0-9]+").toList.filter(_.nonEmpty)
      val camel = words match {
        case Nil          => ""
        case head :: tail => head.head.toLower + head.tail + tail.map(_.capitalize).mkString
      }
      if (camel.isEmpty || camel.head.isDigit) patVarName(raw) else termName(camel)
    }

  def typeName(raw: String): Type.Name = Type.Name(raw)
}
