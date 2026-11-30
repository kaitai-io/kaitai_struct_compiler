package io.kaitai.struct.languages

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers._

class PythonCompiler$Test extends AnyFunSpec {
  import PythonCompiler.escapeDocstring

  describe("PythonCompiler.escapeDocstring") {
    it("leaves plain text and paired quotes alone") {
      escapeDocstring("") should be("")
      escapeDocstring("Magic \"PK\", or \"\" if none.\nNext line.") should be(
        "Magic \"PK\", or \"\" if none.\nNext line."
      )
    }

    it("doubles backslashes") {
      escapeDocstring("""Matches \d+ in C:\path\n, ends with \""") should be(
        """Matches \\d+ in C:\\path\\n, ends with \\"""
      )
    }

    it("escapes CR and NUL") {
      escapeDocstring("a\r\nb\u0000c") should be("a\\r\nb\\x00c")
    }

    it("escapes the first quote of every triple quote") {
      escapeDocstring("a \"\"\" b") should be("a \\\"\"\" b")
      escapeDocstring("a \"\"\"\" b") should be("a \\\"\\\"\"\" b")
      escapeDocstring("\\\"\"\" b") should be("\\\\\\\"\"\" b")
    }

    it("escapes every quote of a trailing run") {
      escapeDocstring("x \"") should be("x \\\"")
      escapeDocstring("x \"\"") should be("x \\\"\\\"")
    }
  }
}
