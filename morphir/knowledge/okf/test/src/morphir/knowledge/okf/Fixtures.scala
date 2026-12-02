package morphir.knowledge.okf

import kyo.*

/** Values that more than one suite needs. Each function throws when its input is not valid, which fails the test. */
object Fixtures:

  def get[E, A](result: Result[E, A]): A =
    result match
      case Result.Success(value) => value
      case other                 => throw IllegalStateException(s"expected a success, got $other")

  def found[A](value: Maybe[A]): A = value.getOrElse(throw IllegalStateException("expected a value"))

  def label(text: String): BundleLabel = get(BundleLabel.parse(text))

  def store(text: String): StorePath = get(StorePath.parse(text))

  def key(bundle: String, path: String): DocKey = DocKey(label(bundle), path)

  def rule(name: String): RuleName = get(RuleName.parse(name))

  def instant(text: String): Instant = get(Instant.parse(text))

  def placed(name: String, root: String, files: (String, String)*): Placed =
    Placed(label(name), store(root), get(Bundle.parse(name, files.toMap)))

  def knowledge(bundles: Placed*): Knowledge = get(Knowledge(Chunk.from(bundles)))

  /** One bundle with the label `acme` at `kb/acme`. */
  def acme(files: (String, String)*): Knowledge = knowledge(placed("acme", "kb/acme", files*))

  def concept(frontmatter: String, body: String = "Body."): String = s"---\n$frontmatter\n---\n\n$body\n"

  /** The running example of the okf-traversal specification. */
  val runningExample: Knowledge = knowledge(
    placed(
      "acme",
      "kb/acme",
      "index.md"     -> "# Acme\n\n* [Orders](orders.md)\n",
      "orders.md"    -> concept("type: Table\ntitle: Orders", "[Customers](customers.md) and [missing](/missing.md)."),
      "customers.md" -> concept("type: Table\ntitle: Customers", "See the [glossary](../shared/glossary.md)."),
      "notes.md"     -> concept("type: Note\ntitle: Notes"),
      "old.md"       -> concept("type: Table\ntitle: Old orders\nstatus: deprecated\nsuperseded_by: orders.md")
    ),
    placed("shared", "kb/shared", "glossary.md" -> concept("type: Glossary\ntitle: Glossary"))
  )
