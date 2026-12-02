package morphir.knowledge.okf

import kyo.*
import kyo.test.*

class OkfPathTests extends Test[Any]:

  private val v03 = Present("0.3")

  private def resolve(
      from: String,
      value: String,
      declared: Maybe[String] = v03,
      files: Set[String] = Set.empty
  ): PathResolution =
    OkfPath.resolve(from, value, declared, files.contains)

  "a path field" - {
    "resolves from the directory of its file" in {
      assert(resolve("metrics/margin.md", "gross-margin.md") == PathResolution.InBundle("/metrics/gross-margin.md"))
      assert(resolve("old-orders.md", "orders.md") == PathResolution.InBundle("/orders.md"))
      assert(resolve("a/b/c.md", "./d.md") == PathResolution.InBundle("/a/b/d.md"))
      assert(resolve("a/b/c.md", "../d.md") == PathResolution.InBundle("/a/d.md"))
    }
    "resolves from the bundle root when it starts with a slash" in
      assert(
        resolve("metrics/margin.md", "/metrics/gross-margin.md") == PathResolution.InBundle("/metrics/gross-margin.md")
      )
    "accepts a containing file with a leading slash" in
      assert(resolve("/metrics/margin.md", "gross-margin.md") == PathResolution.InBundle("/metrics/gross-margin.md"))
    "is external when it has a URI scheme" in {
      assert(resolve("a.md", "https://example.test/x") == PathResolution.External("https://example.test/x"))
      assert(resolve("a.md", "mailto:x@example.test") == PathResolution.External("mailto:x@example.test"))
    }
    "escapes when it climbs above the bundle root" in {
      assert(resolve("guides/a.md", "../../shared/b.md") == PathResolution.Escapes("../shared/b.md"))
      assert(resolve("guides/a.md", "../../../b.md") == PathResolution.Escapes("../../b.md"))
      assert(resolve("a.md", "/../b.md") == PathResolution.Escapes("../b.md"))
      assert(resolve("a.md", "../guides/../a.md") == PathResolution.Escapes("../a.md"))
    }
    "is a URI reference, without its query and fragment and percent-decoded" in {
      assert(resolve("a.md", "/my%20notes.md") == PathResolution.InBundle("/my notes.md"))
      assert(resolve("a.md", "caf%C3%A9.md#menu") == PathResolution.InBundle("/café.md"))
      assert(resolve("a.md", "b.md?x=1#y") == PathResolution.InBundle("/b.md"))
      assert(resolve("a.md", "café%20%F0%9F%98%80.md") == PathResolution.InBundle("/café 😀.md"))
      assert(resolve("guides/a.md", "#part") == PathResolution.InBundle("/guides/a.md"))
    }
    "keeps a percent sign that encodes nothing" in {
      assert(resolve("a.md", "100%.md") == PathResolution.InBundle("/100%.md"))
      assert(resolve("a.md", "%zz.md") == PathResolution.InBundle("/%zz.md"))
    }
    "cannot hide an escape behind percent-encoding" in {
      assert(resolve("a.md", "%2e%2e/b.md") == PathResolution.Escapes("../b.md"))
      assert(resolve("a.md", "x/..%2f..%2fb.md") == PathResolution.Escapes("../b.md"))
    }
  }

  "the v0.2 root fallback" - {
    val files = Set("/metrics/new.md")

    "applies in a bundle that declares 0.2 or earlier" in {
      val fallback = PathResolution.RootFallback("/metrics/new.md")
      assert(resolve("guides/a.md", "metrics/new.md", Present("0.2"), files) == fallback)
      assert(resolve("guides/a.md", "metrics/new.md", Present("0.1"), files) == fallback)
    }
    "applies in a bundle that declares no version" in
      assert(
        resolve("guides/a.md", "metrics/new.md", Absent, files) == PathResolution.RootFallback("/metrics/new.md")
      )
    "does not apply in a later or unknown version" in {
      val inBundle = PathResolution.InBundle("/guides/metrics/new.md")
      assert(resolve("guides/a.md", "metrics/new.md", Present("0.3"), files) == inBundle)
      assert(resolve("guides/a.md", "metrics/new.md", Present("0.10"), files) == inBundle)
      assert(resolve("guides/a.md", "metrics/new.md", Present("1.0"), files) == inBundle)
      assert(resolve("guides/a.md", "metrics/new.md", Present("draft"), files) == inBundle)
    }
    "does not apply when the file exists from the directory" in
      assert(
        resolve("guides/a.md", "metrics/new.md", Absent, files + "/guides/metrics/new.md") ==
          PathResolution.InBundle("/guides/metrics/new.md")
      )
    "does not apply when the file does not exist from the root" in
      assert(
        resolve("guides/a.md", "metrics/gone.md", Absent, files) == PathResolution.InBundle("/guides/metrics/gone.md")
      )
    "does not apply to a value with a leading slash" in
      assert(resolve("guides/a.md", "/new.md", Absent, files) == PathResolution.InBundle("/new.md"))
  }
