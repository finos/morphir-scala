package morphir.knowledge.okf

import kyo.*
import kyo.test.*
import morphir.knowledge.okf.Fixtures.*

/** The running example of the okf-registers specification, with one change for each scenario. */
class RegisterTests extends Test[Any]:

  private val register: Register = get(
    Register.of(
      name = "decisions",
      conceptType = "Decision Record",
      states = Chunk("Proposed", "Accepted", "Superseded"),
      supersededStates = Chunk("Superseded"),
      supersedesKey = Present("supersedes")
    )
  )

  private val withPrefixes: Register =
    get(Register.of("decisions", "Decision Record", Chunk("Accepted"), prefixesKey = Present("record_prefixes")))

  private def decision(keys: String*): String = concept(("type: Decision Record" +: keys).mkString("\n"))

  private val useCsv: String =
    decision("state: Superseded", "status: deprecated", "superseded_by: /decisions/0002-use-yaml.md")

  private val useYaml: String = decision("state: Accepted", "supersedes: [\"0001\"]")

  private val example: Map[String, String] =
    Map("decisions/0001-use-csv.md" -> useCsv, "decisions/0002-use-yaml.md" -> useYaml)

  private def bundle(files: Map[String, String]): Placed = placed("acme", "kb/acme", files.toSeq*)

  private def changed(files: (String, String)*): BundleRecords = register.in(bundle(example ++ files))

  private val intentRegister: Register = get(
    Register.of(
      "intents",
      "Intent",
      Chunk("Backlog"),
      prefixesKey = Present("record_prefixes"),
      formerIdsKey = Present("former_ids")
    )
  )

  private def intent(keys: String*): String = concept(("type: Intent" +: keys).mkString("\n"))

  private def intents(files: (String, String)*): BundleRecords = intentRegister.in(bundle(files.toMap))

  private def id(text: String): RecordId = found(intentRegister.readId(text))

  private def ids(records: Chunk[RegisterRecord]): List[String] = records.map(_.show).toList

  private def record(records: BundleRecords, name: String): RegisterRecord =
    found(Maybe.fromOption(records.records.find(_.name == name)))

  private def successor(records: BundleRecords, name: String): RecordReference =
    found(records.successor(record(records, name)))

  private def named(reference: RecordReference): List[String] = reference.target.records.map(_.name).toList

  private def issues(records: BundleRecords): List[String] =
    records.supersessionIssues.map {
      case SupersessionIssue.MissingSuccessor(record)              => s"${record.show} has no successor"
      case SupersessionIssue.UnknownSuccessor(record, reference)   => s"${record.show} -> ${reference.written}?"
      case SupersessionIssue.UnknownPredecessor(record, reference) => s"${record.show} <- ${reference.written}?"
      case SupersessionIssue.OneWay(from, to, missing) => s"${from.show} names ${to.show} without ${missing.value}"
    }.toList

  "the records of a bundle" - {
    "are the concepts of the type, without letter case" in {
      val records = changed(
        "decisions/0003-x.md" -> concept("type: decision record"),
        "decisions/0004-x.md" -> concept("type: Design Note"),
        "decisions/index.md"  -> "# Decisions\n"
      )
      assert(ids(records.records) == List("0001", "0002", "0003"))
    }
    "need the flag that the register names" in {
      val intents = get(Register.of("intents", "Intent", Chunk("Backlog"), bundleFlag = Present("intent")))

      def count(index: String): Int =
        intents.in(bundle(Map("index.md" -> index, "0001-x.md" -> concept("type: Intent")))).records.length

      assert(count("---\nokf_version: \"0.3\"\n---\n") == 0)
      assert(count("---\nintent: false\n---\n") == 0)
      assert(count("---\nintent: true\n---\n") == 1)
      assert(count("---\nintent: \"True\"\n---\n") == 1)
    }
    "are without those that the caller leaves out" in {
      val records = register.in(bundle(example), concept => concept.path != "decisions/0002-use-yaml.md")
      assert(ids(records.records) == List("0001"))
      assert(successor(records, "0001-use-csv").target == ReferenceTarget.Unresolved)
    }
  }

  "a record id" - {
    def idOf(file: String): Maybe[String] =
      val read = register.in(bundle(Map(file -> decision("state: Accepted")))).records
      if read.length == 1 then read(0).id.map(_.show) else throw IllegalStateException(s"$file is not one record")

    "is the number at the start of the file name, with zeros in front" in {
      assert(idOf("decisions/7-use-kyo.md") == Present("0007"))
      assert(idOf("decisions/0007.md") == Present("0007"))
      assert(idOf("decisions/00007-use-kyo.md") == Present("0007"))
      assert(idOf("decisions/12345-use-kyo.md") == Present("12345"))
    }
    "can have a prefix" in {
      assert(idOf("decisions/UI-2-local-web-host.md") == Present("UI-0002"))
      assert(idOf("decisions/K8S-0002.md") == Present("K8S-0002"))
    }
    "is absent for any other file name" in {
      val others = Chunk("ui-0002-x.md", "use-kyo.md", "U-0002-x.md", "UI0002.md", "UI-x.md")
      assert(others.map(name => idOf(s"decisions/$name")) == others.map(_ => Absent))
    }
    "sorts by prefix and then by number" in {
      val records = register.in(bundle(
        Chunk("UI-10", "12345", "KB-0001", "2", "UI-9").map(id => s"$id.md" -> decision("state: Accepted")).toMap
      ))
      val sorted = records.records.flatMap(_.id.toChunk).sorted.map(_.show)
      assert(sorted.toList == List("0002", "12345", "KB-0001", "UI-0009", "UI-0010"))
    }
  }

  "an id prefix" - {
    "is upper-case letters and digits" in {
      assert(Chunk("UI", "KB", "K8S").map(text => get(IdPrefix.parse(text)).value) == Chunk("UI", "KB", "K8S"))
      val rejected = Chunk("", "U", "ui", "Ui", "8S", "U-I", "ÜI")
      assert(rejected.map(IdPrefix.parse(_).failure) == rejected.map(text => Present(OkfError.InvalidIdPrefix(text))))
    }
  }

  "the registered prefixes" - {
    def records(value: String, files: (String, String)*): BundleRecords =
      withPrefixes.in(bundle(Map("index.md" -> s"---\nrecord_prefixes: $value\n---\n") ++ files))

    def read(value: String): (List[(String, String)], List[String]) =
      val prefixes = records(value).prefixes
      (prefixes.meanings.map((prefix, text) => (prefix.value, text)).toList, prefixes.malformed.toList)

    val both = Seq("UI-0001-a.md" -> decision("state: Accepted"), "0001-b.md" -> decision("state: Accepted"))

    "are the entries of a mapping" in
      assert(read("{UI: Screens, KB: The tool}") == (List("UI" -> "Screens", "KB" -> "The tool"), Nil))
    "are listed as malformed when they are not a prefix with a text" in {
      assert(read("{ui: Screens, KB: }") == (Nil, List("ui", "KB")))
      assert(read("{UI: [Screens]}") == (Nil, List("UI")))
      assert(read("[UI]") == (Nil, List("[UI]")))
      assert(read("") == (Nil, Nil))
    }
    "accept the records that have them, and those without a prefix" in
      assert(records("{UI: Screens}", both*).unregistered.isEmpty)
    "do not accept other prefixes" in {
      assert(ids(records("{KB: The tool}", both*).unregistered) == List("UI-0001"))
      assert(ids(withPrefixes.in(bundle(both.toMap)).unregistered) == List("UI-0001"))
    }
    "are those of the bundle of the record" in {
      val other = placed("other", "kb/other", "index.md" -> "---\nrecord_prefixes: {UI: Screens}\n---\n")
      assert(withPrefixes.in(other).prefixes.meanings.length == 1)
      assert(ids(withPrefixes.in(bundle(both.toMap)).unregistered) == List("UI-0001"))
    }
    "are not needed when the register names no key" in
      assert(register.in(bundle(both.toMap)).unregistered.isEmpty)
  }

  "a state" - {
    "is the text as written, and can be unknown" in {
      val records = changed("decisions/0003-x.md" -> decision("state: Done"), "decisions/0004-x.md" -> decision())
      val done    = record(records, "0003-x")
      assert(done.state == Present("Done"))
      assert(records.stateOf(done) == Absent)
      assert(record(records, "0004-x").state == Absent)
    }
    "is known without letter case, hyphens and spaces" in {
      val intents = get(Register.of("intents", "Intent", Chunk("Backlog", "InProgress")))
      val written = Chunk("InProgress", "in-progress", "In Progress", "inprogress")
      assert(written.map(intents.stateOf(_).map(_.value)) == written.map(_ => Present("InProgress")))
      assert(intents.stateOf("progress") == Absent)
    }
  }

  "a register" - {
    "needs superseded states that are states" in
      assert(
        Register.of("r", "R", Chunk("Open", "Closed"), Chunk("Replaced")).failure ==
          Present(OkfError.InvalidRegister("r", "the superseded state `Replaced` is not one of its states"))
      )
    "needs an id width from 1 to 9" in {
      def width(digits: Int) = Register.of("r", "R", Chunk("Open"), idWidth = digits)
      assert(Chunk(1, 9).forall(width(_).isSuccess))
      assert(Chunk(-1, 0, 10).forall(width(_).isFailure))
    }
    "needs valid keys and states" in {
      assert(Register.of("r", "R", Chunk("Open", " ")).isFailure)
      assert(
        Register.of("r", "R", Chunk("Open"), stateKey = "my state").failure ==
          Present(OkfError.InvalidFieldKey("my state"))
      )
    }
  }

  "records that share an id" - {
    "are listed with their id" in {
      val records = changed("decisions/0002-use-json.md" -> decision("state: Accepted"))
      assert(
        records.duplicates.map((id, sharing) => (id.show, sharing.map(_.name).toList)).toList ==
          List(("0002", List("0002-use-json", "0002-use-yaml")))
      )
    }
    "do not have different prefixes" in
      assert(changed("decisions/UI-0002-local-web-host.md" -> decision("state: Accepted")).duplicates.isEmpty)
  }

  "an id that a person writes" - {
    def read(text: String): Maybe[String] = register.readId(text).map(_.show)

    "can have any letter case, and no zeros in front" in {
      assert(Chunk("UI-0002", "ui-2", " Ui-00002 ").map(read) == Chunk.fill(3)(Present("UI-0002")))
      assert(Chunk("0002", "2").map(read) == Chunk.fill(2)(Present("0002")))
    }
    "is nothing more than the id" in {
      val others = Chunk("UI-0002-local-web-host", "0002-use-yaml", "u-2", "UI", "", "-2", "u\u0131-2")
      assert(others.map(read) == others.map(_ => Absent))
    }
    "is read from a file name only as the file name is written" in {
      assert(register.idOfFile("UI-2-local-web-host").map(_.show) == Present("UI-0002"))
      assert(register.idOfFile("ui-0002-local-web-host.md") == Absent)
    }
  }

  "the former ids of a record" - {
    "are those of the key that the register names, in the order as written" in {
      val records = intents("UI-0001-host.md" -> intent("former_ids: [0036, \"KB-2\", next, ui-3]"))
      assert(records.formerIds(record(records, "UI-0001-host")).map(_.show).toList == List("0036", "KB-0002"))
    }
    "are none when the register names no key" in {
      val records = changed("decisions/0003-x.md" -> decision("former_ids: [\"0004\"]"))
      assert(records.formerIds(record(records, "0003-x")).isEmpty)
      assert(records.find("0004") == FoundRecords.NotFound)
    }
    "are no duplicates, and no target of another record" in {
      val records = intents(
        "0001-a.md"       -> intent("superseded_by: 0036"),
        "0002-b.md"       -> intent("superseded_by: 0035"),
        "0036-other.md"   -> intent(),
        "UI-0001-host.md" -> intent("former_ids: [\"0036\", \"0035\"]")
      )
      assert(records.duplicates.isEmpty)
      assert(named(successor(records, "0001-a")) == List("0036-other"))
      assert(successor(records, "0002-b").target == ReferenceTarget.Unresolved)
    }
  }

  "the records that a person means" - {
    val host  = "UI-0001-host.md" -> intent("former_ids: [\"0036\"]")
    val other = "0036-other.md"   -> intent()

    def find(text: String, files: (String, String)*): (String, List[String]) =
      intents(files*).find(text) match
        case FoundRecords.ById(_, records)       => ("id", records.map(_.name).toList)
        case FoundRecords.ByName(records)        => ("name", records.map(_.name).toList)
        case FoundRecords.ByFormerId(_, records) => ("former id", records.map(_.name).toList)
        case FoundRecords.NotFound               => ("nothing", Nil)

    "have the id now" in {
      assert(find("ui-1", host, other) == ("id", List("UI-0001-host")))
      assert(find("36", host, other) == ("id", List("0036-other")))
    }
    "had the id when no record has it now" in
      assert(find("0036", host) == ("former id", List("UI-0001-host")))
    "can have the file name" in {
      assert(find("0036-other", host, other) == ("name", List("0036-other")))
      assert(find("0036-o", host, other) == ("nothing", Nil))
    }
    "can be several" in
      assert(find("0036", other, "0036-more.md" -> intent()) == ("id", List("0036-more", "0036-other")))
    "can be of a type that the host has" in {
      val records = Chunk(("UI-0001-host", Chunk("0036")), ("0002-x", Chunk.empty[String]))
      val found   = intentRegister.find("0036", records)((name, former) => RecordNames(name, former))
      assert(found == FoundRecords.ByFormerId(id("0036"), records.take(1)))
    }
  }

  "the next free id" - {
    def next(prefix: Maybe[String], files: (String, String)*): String =
      intents(files*).nextId(prefix.map(text => get(IdPrefix.parse(text)))).show

    "is the first one when there is none" in {
      assert(next(Present("UI"), "KB-0004-x.md" -> intent(), "0009-x.md" -> intent()) == "UI-0001")
      assert(next(Absent, "KB-0004-x.md" -> intent()) == "0001")
    }
    "is after the highest number of the prefix" in
      assert(next(Present("UI"), "UI-2-x.md" -> intent(), "UI-0010-x.md" -> intent(), "0099-x.md" -> intent()) ==
        "UI-0011")
    "is after an id that a record had" in
      assert(next(Absent, "0001-x.md" -> intent(), "UI-0001-x.md" -> intent("former_ids: [\"0002\"]")) == "0003")
    "can have a number of any length" in
      assert(next(Absent, "99999999999-x.md" -> intent()) == "100000000000")
  }

  "a successor" - {
    "can be a path" in {
      val reference = successor(changed(), "0001-use-csv")
      assert(reference.form == ReferenceForm.ByPath)
      assert(named(reference) == List("0002-use-yaml"))
    }
    "can be relative to the record" in {
      val records = changed("decisions/0001-use-csv.md" -> decision("superseded_by: 0002-use-yaml.md"))
      assert(named(successor(records, "0001-use-csv")) == List("0002-use-yaml"))
    }
    "can be an id, also without quotes" in {
      val records   = changed("decisions/0001-use-csv.md" -> decision("superseded_by: 0002"))
      val reference = successor(records, "0001-use-csv")
      assert(reference.written == "0002")
      assert(reference.form == ReferenceForm.ById)
      assert(named(reference) == List("0002-use-yaml"))
    }
    "is unresolved when it names no record of the register" in {
      def target(written: String): ReferenceTarget =
        val file = "decisions/0001-use-csv.md" -> decision(s"superseded_by: $written")
        successor(changed(file, "notes.md" -> concept("type: Note")), "0001-use-csv").target

      assert(Chunk("/notes.md", "0009", "/x.md", "https://example.com/x", "../../x.md").forall(written =>
        target(written) == ReferenceTarget.Unresolved
      ))
    }
    "is ambiguous only as an id" in {
      def target(written: String): ReferenceTarget =
        val file = "decisions/0001-use-csv.md" -> decision(s"superseded_by: $written")
        successor(changed(file, "decisions/0002-use-json.md" -> decision()), "0001-use-csv").target

      target("0002") match
        case ReferenceTarget.Ambiguous(all) => assert(all.map(_.name).toList == List("0002-use-json", "0002-use-yaml"))
        case other                          => assert(other.toString == "ambiguous")
      target("/decisions/0002-use-yaml.md") match
        case ReferenceTarget.One(one) => assert(one.name == "0002-use-yaml")
        case other                    => assert(other.toString == "one")
    }
  }

  "a predecessor" - {
    def predecessors(supersedes: String, files: (String, String)*): List[(ReferenceForm, List[String])] =
      val newest  = "decisions/0009-newest.md" -> decision(s"supersedes: $supersedes")
      val records = changed((files :+ newest)*)
      records.predecessors(record(records, "0009-newest")).map(reference => (reference.form, named(reference))).toList

    "can be an id with a prefix" in
      assert(
        predecessors("[UI-0002]", "decisions/UI-0002-host.md" -> decision()) ==
          List((ReferenceForm.ById, List("UI-0002-host")))
      )
    "can be a file name" in
      assert(predecessors("[0001-use-csv]") == List((ReferenceForm.ByName, List("0001-use-csv"))))
    "can be one text, and a number without zeros" in
      assert(predecessors("1") == List((ReferenceForm.ById, List("0001-use-csv"))))
    "names nothing when the words are not those of the file" in
      assert(predecessors("[0001-use-json]") == List((ReferenceForm.ByName, Nil)))
  }

  "a supersession problem" - {
    "is not there when both records agree" in
      assert(issues(changed()).isEmpty)
    "is a superseded state without a successor" in {
      val records = register.in(bundle(Map("0001-x.md" -> decision("state: superseded"))))
      assert(issues(records) == List("0001 has no successor"))
    }
    "is a successor that names no record" in
      assert(
        issues(changed("decisions/0003-x.md" -> decision("state: Superseded", "superseded_by: /x.md"))) ==
          List("0003 -> /x.md?")
      )
    "is a pair where only the new record names the old one" in
      assert(
        issues(changed("decisions/0001-use-csv.md" -> decision("state: Accepted"))) ==
          List("0002 names 0001 without superseded_by")
      )
    "is a pair where only the old record names the new one, in any state" in {
      val files = Seq(
        "decisions/0001-use-csv.md"  -> decision("state: Accepted", "superseded_by: 0002-use-yaml.md"),
        "decisions/0002-use-yaml.md" -> decision("state: Accepted")
      )
      assert(issues(changed(files*)) == List("0001 names 0002 without supersedes"))
    }
    "is a predecessor that names no record" in
      assert(
        issues(changed("decisions/0002-use-yaml.md" -> decision("supersedes: [\"0001\", \"0009\"]"))) ==
          List("0002 <- 0009?")
      )
    "does not need back references without a key for predecessors" in {
      val simple = get(Register.of("r", "Decision Record", Chunk("Accepted", "Superseded"), Chunk("Superseded")))
      val files  = example + ("decisions/0002-use-yaml.md" -> decision("state: Accepted"))
      assert(issues(simple.in(bundle(files))).isEmpty)
    }
    "is about each record that shares the id and does not answer" in
      assert(
        issues(changed("decisions/0001-use-tsv.md" -> decision("state: Accepted"))) ==
          List("0002 names 0001 without superseded_by")
      )
  }
