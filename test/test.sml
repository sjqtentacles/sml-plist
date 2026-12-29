(* Tests for sml-plist: XML property-list value model, parser, and
   serializer.

   Two kinds of vectors, per the task spec:
   1. Round-trip checks: hand-built `Plist.value` ASTs (covering every
      variant, including nested dict/array) serialized with `toXmlString`
      and re-parsed with `parseXml`, checked equal (via `Plist.eq`, since
      plain `=` does not typecheck on `value` -- `real` is not an equality
      type).
   2. A fixed XML-plist document (written out by hand, modeling the format
      documented at Apple's "About Property Lists" developer docs / the
      `plist(5)` man page / the Wikipedia "Property list" article) decoded
      and checked against the expected `Plist.value`. *)

structure Tests =
struct
  open Harness
  open Plist

  fun showValue (PDict kvs) =
        "{" ^ String.concatWith "," (List.map (fn (k, v) => k ^ ":" ^ showValue v) kvs) ^ "}"
    | showValue (PArray vs) = "[" ^ String.concatWith "," (List.map showValue vs) ^ "]"
    | showValue (PString s) = "\"" ^ s ^ "\""
    | showValue (PInt n) = "PInt " ^ IntInf.toString n
    | showValue (PReal r) = "PReal " ^ Real.toString r
    | showValue (PBool b) = "PBool " ^ Bool.toString b
    | showValue (PData v) =
        "PData[" ^ String.concatWith "," (List.map (Word8.toString) (Word8Vector.foldr op:: [] v)) ^ "]"
    | showValue (PDate s) = "PDate " ^ s

  fun checkValueEq name (expected, actual) =
    if Plist.eq (expected, actual) then Harness.check name true
    else
      Harness.check
        (name ^ " (expected " ^ showValue expected ^ " but got " ^ showValue actual ^ ")")
        false

  (* round trip: parseXml (toXmlString v) reproduces v *)
  fun checkRoundTrip name v =
    case parseXml (toXmlString v) of
        NONE => Harness.check (name ^ " (parse failed)") false
      | SOME v' => checkValueEq name (v, v')

  fun runAll () =
    let
      val () = section "Round trip: scalars"
      val () = checkRoundTrip "empty string" (PString "")
      val () = checkRoundTrip "plain string" (PString "hello world")
      val () = checkRoundTrip "string needing escaping" (PString "<tag> & \"quoted\" 'apos'")
      val () = checkRoundTrip "string with newline/tab" (PString "line1\nline2\ttabbed")
      val () = checkRoundTrip "zero int" (PInt 0)
      val () = checkRoundTrip "positive int" (PInt 42)
      val () = checkRoundTrip "negative int" (PInt ~17)
      val () = checkRoundTrip "big int (beyond 32-bit)" (PInt 123456789012345678901234567890)
      val () = checkRoundTrip "negative big int" (PInt ~987654321098765432109876543210)
      val () = checkRoundTrip "real pi-ish" (PReal 3.14)
      val () = checkRoundTrip "real negative" (PReal ~2.5)
      val () = checkRoundTrip "real zero" (PReal 0.0)
      val () = checkRoundTrip "real large" (PReal 1234567.891)
      val () = checkRoundTrip "bool true" (PBool true)
      val () = checkRoundTrip "bool false" (PBool false)
      val () = checkRoundTrip "date" (PDate "2011-11-11T11:11:11Z")

      val () = section "Round trip: data (base64)"
      val () = checkRoundTrip "empty data" (PData (Word8Vector.fromList []))
      val () = checkRoundTrip "data ABC"
                 (PData (Word8Vector.fromList [0wx41, 0wx42, 0wx43]))
      val () = checkRoundTrip "data with all byte values 0..255"
                 (PData (Word8Vector.tabulate (256, fn i => Word8.fromInt i)))
      val () = checkRoundTrip "data one byte" (PData (Word8Vector.fromList [0wxFF]))
      val () = checkRoundTrip "data two bytes" (PData (Word8Vector.fromList [0wx00, 0wx7F]))

      val () = section "Round trip: array"
      val () = checkRoundTrip "empty array" (PArray [])
      val () = checkRoundTrip "array of strings" (PArray [PString "a", PString "b", PString "c"])
      val () = checkRoundTrip "array of mixed scalars"
                 (PArray [PInt 1, PReal 2.5, PBool true, PString "x", PDate "2020-01-01T00:00:00Z"])
      val () = checkRoundTrip "nested array"
                 (PArray [PArray [PInt 1, PInt 2], PArray [], PArray [PArray [PInt 3]]])

      val () = section "Round trip: dict"
      val () = checkRoundTrip "empty dict" (PDict [])
      val () = checkRoundTrip "flat dict"
                 (PDict [("Name", PString "John"), ("Age", PInt 30), ("Active", PBool true)])
      val () = checkRoundTrip "dict with duplicate keys preserved"
                 (PDict [("k", PInt 1), ("k", PInt 2)])
      val () = checkRoundTrip "nested dict/array"
                 (PDict [("Name", PString "John Doe"),
                         ("Age", PInt 42),
                         ("Height", PReal 1.83),
                         ("IsEmployed", PBool true),
                         ("IsRetired", PBool false),
                         ("Tags", PArray [PString "engineer", PString "musician"]),
                         ("Address", PDict [("City", PString "Cupertino"),
                                             ("Zip", PString "95014")]),
                         ("Photo", PData (Word8Vector.fromList [0wx41, 0wx42, 0wx43])),
                         ("Birthday", PDate "1983-04-12T00:00:00Z")])
      val () = checkRoundTrip "deeply nested"
                 (PDict [("a", PArray [PDict [("b", PArray [PDict [("c", PInt 1)]])]])])

      val () = section "Parse: fixed hand-written XML plist document"
      (* Modeled on the format documented at Apple's "About Property Lists"
         developer docs / the plist(5) man page / Wikipedia's "Property list"
         article: <?xml?> prolog, <!DOCTYPE plist ...>, <plist version="1.0">
         wrapping a <dict>. "QUJD" base64-decodes to the bytes for "ABC". *)
      val fixedXml =
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n" ^
        "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n" ^
        "<plist version=\"1.0\">\n" ^
        "<dict>\n" ^
        "\t<key>Name</key>\n" ^
        "\t<string>John Doe</string>\n" ^
        "\t<key>Age</key>\n" ^
        "\t<integer>42</integer>\n" ^
        "\t<key>Height</key>\n" ^
        "\t<real>1.83</real>\n" ^
        "\t<key>IsEmployed</key>\n" ^
        "\t<true/>\n" ^
        "\t<key>IsRetired</key>\n" ^
        "\t<false/>\n" ^
        "\t<key>Tags</key>\n" ^
        "\t<array>\n" ^
        "\t\t<string>engineer</string>\n" ^
        "\t\t<string>musician</string>\n" ^
        "\t</array>\n" ^
        "\t<key>Address</key>\n" ^
        "\t<dict>\n" ^
        "\t\t<key>City</key>\n" ^
        "\t\t<string>Cupertino</string>\n" ^
        "\t\t<key>Zip</key>\n" ^
        "\t\t<string>95014</string>\n" ^
        "\t</dict>\n" ^
        "\t<key>Photo</key>\n" ^
        "\t<data>\n\tQUJD\n\t</data>\n" ^
        "\t<key>Birthday</key>\n" ^
        "\t<date>1983-04-12T00:00:00Z</date>\n" ^
        "</dict>\n" ^
        "</plist>\n"

      val expected =
        PDict [("Name", PString "John Doe"),
               ("Age", PInt 42),
               ("Height", PReal 1.83),
               ("IsEmployed", PBool true),
               ("IsRetired", PBool false),
               ("Tags", PArray [PString "engineer", PString "musician"]),
               ("Address", PDict [("City", PString "Cupertino"),
                                   ("Zip", PString "95014")]),
               ("Photo", PData (Word8Vector.fromList [0wx41, 0wx42, 0wx43])),
               ("Birthday", PDate "1983-04-12T00:00:00Z")]

      val () =
        case parseXml fixedXml of
            NONE => Harness.check "fixed document parses" false
          | SOME v => checkValueEq "fixed document decodes to expected value" (expected, v)

      val () = section "Parse: minimal documents / edge cases"
      val () =
        case parseXml "<plist version=\"1.0\"><string>hi</string></plist>" of
            SOME (PString "hi") => Harness.check "minimal plist, no prolog/doctype" true
          | _ => Harness.check "minimal plist, no prolog/doctype" false
      val () =
        case parseXml "<?xml version=\"1.0\" encoding=\"UTF-8\"?><plist version=\"1.0\"><array/></plist>" of
            SOME (PArray []) => Harness.check "self-closing empty array tag" true
          | _ => Harness.check "self-closing empty array tag" false
      val () =
        case parseXml "<?xml version=\"1.0\"?><plist version=\"1.0\"><dict/></plist>" of
            SOME (PDict []) => Harness.check "self-closing empty dict tag" true
          | _ => Harness.check "self-closing empty dict tag" false
      val () = Harness.check "malformed XML returns NONE"
                 (not (isSome (parseXml "<plist version=\"1.0\"><string>unterminated</plist>")))
      val () = Harness.check "empty input returns NONE" (not (isSome (parseXml "")))
      val () = Harness.check "unknown tag returns NONE"
                 (not (isSome (parseXml "<plist version=\"1.0\"><bogus/></plist>")))
      val () = Harness.check "bad base64 returns NONE"
                 (not (isSome (parseXml "<plist version=\"1.0\"><data>not-valid-base64!!</data></plist>")))
      val () =
        case parseXml "<plist version=\"1.0\"><string>a &amp; b &lt;c&gt; &quot;d&quot; &apos;e&apos;</string></plist>" of
            SOME (PString "a & b <c> \"d\" 'e'") => Harness.check "entity unescaping" true
          | _ => Harness.check "entity unescaping" false

      fun inPlist body = parseXml ("<plist version=\"1.0\">" ^ body ^ "</plist>")
      fun checkString name (body, want) =
        case inPlist body of
            SOME (PString s) => Harness.checkString name (want, s)
          | _ => Harness.check name false
      fun checkNone name body = Harness.check name (not (isSome (inPlist body)))
      (* exact, unlike Plist.eq *)
      fun checkExact name (body, want) =
        case inPlist ("<real>" ^ body ^ "</real>") of
            SOME (PReal r) =>
              Harness.check name (Real.== (r, want) andalso Real.signBit r = Real.signBit want)
          | _ => Harness.check name false
      fun checkRealTrip name r =
        case parseXml (toXmlString (PReal r)) of
            SOME (PReal r') =>
              Harness.check name
                ((Real.isNan r andalso Real.isNan r')
                 orelse (Real.== (r, r') andalso Real.signBit r = Real.signBit r'))
          | _ => Harness.check name false

      val () = section "Parse: numeric character references"
      val () = checkString "hex reference" ("<string>&#x41;&#x6a;&#x6A;</string>", "Ajj")
      val () = checkString "decimal reference" ("<string>&#65;</string>", "A")
      val () = checkString "1-byte/2-byte boundary"
                 ("<string>&#x7F;&#x80;</string>", "\127\194\128")
      val () = checkString "2-byte/3-byte boundary"
                 ("<string>&#x7FF;&#x800;</string>", "\223\191\224\160\128")
      val () = checkString "em dash is UTF-8" ("<string>&#8212;</string>", "\226\128\148")
      val () = checkString "4-byte limits"
                 ("<string>&#x10000;&#x10FFFF;</string>", "\240\144\128\128\244\143\191\191")
      val () = checkNone "past U+10FFFF" "<string>&#x110000;</string>"
      val () = checkNone "past 32-bit int" "<string>&#9999999999;</string>"
      val () = checkNone "surrogate" "<string>&#xD800;</string>"
      val () = checkNone "NUL reference" "<string>&#0;</string>"
      val () = checkNone "non-hex digit" "<string>&#x4G;</string>"
      val () = checkNone "hex digit in decimal reference" "<string>&#4A;</string>"
      val () = checkString "leading zeros" ("<string>&#x0000000000000041;</string>", "A")
      val () = checkNone "unknown entity" "<string>x&bogus;y</string>"
      val () = checkNone "entity names are case-sensitive" "<string>&AMP;</string>"
      val () = checkNone "bare ampersand" "<string>a & b</string>"
      val () = checkNone "unterminated entity" "<string>&amp</string>"
      val () = checkNone "empty entity" "<string>&;</string>"
      val () = checkNone "empty numeric reference" "<string>&#;</string>"
      val () = checkNone "unknown entity in a key" "<dict><key>&bogus;</key><true/></dict>"
      val () = checkNone "unknown entity in a date" "<date>&bogus;</date>"
      val () = checkNone "bad reference in a key" "<dict><key>&#0;</key><true/></dict>"

      val () = section "Comments, processing instructions and CDATA"
      val () =
        case inPlist "<!-- a --><dict><!-- b --><key>a</key><?pi x?><array><!-- c --><true/><!-- d --></array><!-- e --></dict><!-- f -->" of
            SOME (PDict [("a", PArray [PBool true])]) => Harness.check "between elements" true
          | _ => Harness.check "between elements" false
      val () = Harness.check "after the root element"
                 (isSome (parseXml "<plist><true/></plist>\n<!-- end --><?pi?>\n"))
      val () = checkNone "unterminated comment" "<array><!-- <true/></array>"
      val () = checkString "CDATA is literal"
                 ("<string>x &lt; <![CDATA[a<b &amp; </string>]]> y</string>", "x < a<b &amp; </string> y")
      val () = checkNone "unterminated CDATA" "<string><![CDATA[a</string>"
      val () = checkString "comment inside a string is dropped" ("<string>a<!-- </string> -->b</string>", "ab")
      val () =
        case inPlist "<dict><key><![CDATA[a&b]]></key><false/></dict>" of
            SOME (PDict [("a&b", PBool false)]) => Harness.check "CDATA in a key" true
          | _ => Harness.check "CDATA in a key" false

      val () = section "Reals: exact round trip"
      val () = checkRealTrip "1e-10" 1E~10
      val () = checkRealTrip "one third" (1.0 / 3.0)
      val () = checkRealTrip "0.1 + 0.2" (0.1 + 0.2)
      val () = checkRealTrip "1e22" 1E22
      val () = checkRealTrip "largest finite" Real.maxFinite
      val () = checkRealTrip "smallest subnormal" Real.minPos
      val () = checkRealTrip "negative zero" (Real.~ 0.0)
      val () = checkRealTrip "infinity" Real.posInf
      val () = checkRealTrip "negative infinity" Real.negInf
      val () = checkRealTrip "NaN" (Real.posInf - Real.posInf)
      val () = Harness.check "short reals keep the 9-decimal form"
                 (String.isSubstring "<real>-4.500000000</real>" (toXmlString (PReal ~4.5)))
      val () = Harness.check "other reals use the fewest digits"
                 (String.isSubstring "<real>1.5e-10</real>" (toXmlString (PReal 1.5E~10)))
      val () = Harness.check "infinity spelling"
                 (String.isSubstring "<real>+infinity</real>" (toXmlString (PReal Real.posInf)))

      val () = section "Byte-order mark"
      fun isTrue (SOME (PBool true)) = true
        | isTrue _ = false
      val bom = "\239\187\191"
      val () = Harness.check "skipped at the start"
                 (isTrue (parseXml (bom ^ "<plist><true/></plist>")))
      val () = Harness.check "skipped before the prolog"
                 (isTrue (parseXml (bom ^ toXmlString (PBool true))))
      val () = Harness.check "only one, and only at the start"
                 (not (Option.isSome (parseXml (bom ^ bom ^ "<plist><true/></plist>")))
                  andalso not (Option.isSome (parseXml (" " ^ bom ^ "<plist><true/></plist>"))))

      val () = section "Text that XML cannot carry"
      val () = Harness.check "carriage return is written as a reference"
                 (String.isSubstring "<string>a&#13;\nb</string>" (toXmlString (PString "a\r\nb")))
      fun trips v =
        case parseXml (toXmlString v) of SOME v' => eq (v, v') | NONE => false
      val () = Harness.check "carriage return round-trips"
                 (List.all trips [PString "a\r\nb", PDict [("k\r", PBool true)], PDate "a\rb & c"])
      val () = checkString "CR LF is read as a line feed" ("<string>a\r\nb</string>", "a\nb")
      val () = checkString "lone CR is read as a line feed" ("<string>\ra\r\r\nb\r</string>", "\na\n\nb\n")
      val () = checkString "CR LF in CDATA" ("<string><![CDATA[a\r\nb]]></string>", "a\nb")
      val () = checkString "CR written as a reference" ("<string>a&#13;\r\nb</string>", "a\r\nb")
      val () = Harness.check "a CR LF file gains no carriage returns when rewritten"
                 (case parseXml "<plist>\r\n<string>a\r\nb</string>\r\n</plist>\r\n" of
                      SOME v => String.isSubstring "<string>a\nb</string>" (toXmlString v)
                    | NONE => false)
      fun writes name v = Harness.check name (toXml v = SOME (toXmlString v))
      fun refuses name v = Harness.check name (toXml v = NONE)
      val () = writes "tab, line feed and carriage return" (PString "\t\n\r ~\127")
      val () = writes "1- to 4-byte UTF-8" (PString
                 "A\194\128\223\191\224\160\128\237\159\191\238\128\128\239\191\189\240\144\128\128\244\143\191\191")
      val () = writes "nested value" (PDict [("k", PArray [PInt 1, PReal 0.5, PDate "d"])])
      val () = refuses "NUL" (PString "\000")
      val () = refuses "control character in a key" (PDict [("a\031", PBool true)])
      val () = refuses "control character in a nested date" (PArray [PDict [("d", PDate "\011")]])
      val () = refuses "stray continuation byte" (PString "\128")
      val () = refuses "truncated sequence" (PString "a\226\128")
      val () = refuses "sequence cut by ASCII" (PString "\226\128a")
      val () = refuses "overlong 2-byte form" (PString "\193\191")
      val () = refuses "overlong 3-byte form" (PString "\224\159\191")
      val () = refuses "overlong 4-byte form" (PString "\240\143\191\191")
      val () = refuses "UTF-8 surrogate" (PString "\237\160\128")
      val () = refuses "U+FFFE" (PString "\239\191\190")
      val () = refuses "past U+10FFFF" (PString "\244\144\128\128")
      val () = refuses "byte F8" (PString "\248\136\128\128\128")

      val () = section "Reals: correctly rounded parsing"
      val () = checkExact "8.41e21" ("8.41e21", 8410.0 * 1E18)
      val () = checkExact "smallest subnormal" ("4.9e-324", Real.minPos)
      val () = checkExact "400 fraction digits"
                 ("0." ^ String.implode (List.tabulate (400, fn _ => #"1")), 1.0 / 9.0)
      (* 2^53 + 1 lies halfway between two doubles: ties go to even *)
      val () = checkExact "tie to even" ("9007199254740993", 9007199254740992.0)
      fun zeros n = String.implode (List.tabulate (n, fn _ => #"0"))
      val () = checkExact "tie to even, 900 trailing zeros"
                 ("9007199254740993." ^ zeros 900, 9007199254740992.0)
      val () = checkExact "tie to even, 900 trailing zeros and an exponent"
                 ("9007199254740993" ^ zeros 900 ^ "e-900", 9007199254740992.0)
      val () = checkExact "just above the tie"
                 ("9007199254740993." ^ String.implode (List.tabulate (900, fn _ => #"0")) ^ "1",
                  9007199254740994.0)
      val () = checkExact "above the largest finite" ("1e309", Real.posInf)
      val () = checkExact "below the smallest subnormal" ("1e-330", 0.0)
      val () = checkExact "huge exponent" ("-1e9999999999", Real.negInf)
      val () = checkExact "huge negative exponent" ("1e-99999999999999999999", 0.0)
      val () = checkExact "zero with a huge exponent" ("0e2000000000", 0.0)
    in
      Harness.run ()
    end

  val run = runAll
end
