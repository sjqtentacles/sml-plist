(* demo.sml - build a plist value and serialize it to XML, then parse a fixed
   XML plist document and print its decoded structure. Deterministic:
   identical output on every run and both compilers. *)

structure P = Plist

(* Build a small "app config" plist by hand. *)
val config =
  P.PDict
    [("AppName", P.PString "Widget Manager"),
     ("Version", P.PInt 7),
     ("LaunchesToday", P.PInt 3),
     ("Rating", P.PReal 4.5),
     ("AutoUpdate", P.PBool true),
     ("Beta", P.PBool false),
     ("RecentFiles",
      P.PArray [P.PString "report.txt", P.PString "notes.txt"]),
     ("Icon", P.PData (Word8Vector.fromList [0wx41, 0wx42, 0wx43])),
     ("Installed", P.PDate "2024-01-15T09:30:00Z")]

val () = print "Serialized config plist:\n"
val () = print (P.toXmlString config)

(* A small indenting pretty-printer over `value`, for display only (not part
   of the library's public API). *)
fun indent n = String.implode (List.tabulate (n * 2, fn _ => #" "))

fun showValue (depth, P.PDict kvs) =
      "{\n"
      ^ String.concat
          (List.map
             (fn (k, v) => indent (depth + 1) ^ k ^ " = " ^ showValue (depth + 1, v) ^ "\n")
             kvs)
      ^ indent depth ^ "}"
  | showValue (depth, P.PArray vs) =
      "[\n"
      ^ String.concat
          (List.map (fn v => indent (depth + 1) ^ showValue (depth + 1, v) ^ "\n") vs)
      ^ indent depth ^ "]"
  | showValue (_, P.PString s) = "\"" ^ s ^ "\""
  | showValue (_, P.PInt n) = IntInf.toString n
  | showValue (_, P.PReal r) = Real.fmt (StringCvt.FIX (SOME 2)) r
  | showValue (_, P.PBool b) = Bool.toString b
  | showValue (_, P.PData bytes) = "<data:" ^ Int.toString (Word8Vector.length bytes) ^ " bytes>"
  | showValue (_, P.PDate s) = "date:" ^ s

val () = print "\n\nParsing a fixed XML plist document:\n"

val fixedXml =
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n" ^
  "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n" ^
  "<plist version=\"1.0\">\n" ^
  "<dict>\n" ^
  "\t<key>Host</key>\n" ^
  "\t<string>example.com</string>\n" ^
  "\t<key>Port</key>\n" ^
  "\t<integer>8443</integer>\n" ^
  "\t<key>Secure</key>\n" ^
  "\t<true/>\n" ^
  "\t<key>Aliases</key>\n" ^
  "\t<array>\n" ^
  "\t\t<string>www.example.com</string>\n" ^
  "\t\t<string>api.example.com</string>\n" ^
  "\t</array>\n" ^
  "</dict>\n" ^
  "</plist>\n"

val () =
  case P.parseXml fixedXml of
      NONE => print "  parse failed\n"
    | SOME v => print (showValue (0, v) ^ "\n")
