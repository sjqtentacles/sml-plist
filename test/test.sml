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
    in
      Harness.run ()
    end

  val run = runAll
end
