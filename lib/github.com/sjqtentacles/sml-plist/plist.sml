(* plist.sml - XML property list ("plist") value model, hand-written parser,
   and serializer.

   No external XML library is used: plist's XML subset is small (eight tag
   names, no namespaces, no processing instructions besides the prolog) so a
   focused recursive-descent scanner over the raw string is simpler than
   pulling in a general XML parser. All scanning is bounds-checked; malformed
   input yields `NONE` rather than raising.

   Base64 (for `<data>`) and a fixed-decimal real formatter/parser are
   implemented locally (arithmetic only, no bitwise ops on `int`, per this
   fleet's MLton-32-bit-int convention) so encode/decode is identical on
   MLton and Poly/ML. *)

structure Plist :> PLIST =
struct
  datatype value =
      PDict of (string * value) list
    | PArray of value list
    | PString of string
    | PInt of IntInf.int
    | PReal of real
    | PBool of bool
    | PData of Word8Vector.vector
    | PDate of string

  (* ---------------------------------------------------------------- *)
  (* small string helpers *)

  fun isWsChar c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"

  fun trim s =
    let
      val n = String.size s
      fun findStart i = if i >= n then i
                         else if isWsChar (String.sub (s, i)) then findStart (i + 1)
                         else i
      fun findEnd i = if i < 0 then i
                       else if isWsChar (String.sub (s, i)) then findEnd (i - 1)
                       else i
      val lo = findStart 0
      val hi = findEnd (n - 1)
    in if lo > hi then "" else String.substring (s, lo, hi - lo + 1) end

  fun escapeText s =
    String.translate
      (fn c => case c of
                   #"&" => "&amp;"
                 | #"<" => "&lt;"
                 | #">" => "&gt;"
                 | _ => String.str c)
      s

  fun unescapeText s =
    let
      val len = String.size s
      fun go (i, acc) =
        if i >= len then String.concat (List.rev acc)
        else if String.sub (s, i) <> #"&" then go (i + 1, String.str (String.sub (s, i)) :: acc)
        else
          let
            fun findSemi j =
              if j >= len orelse j - i > 12 then NONE
              else if String.sub (s, j) = #";" then SOME j
              else findSemi (j + 1)
          in
            case findSemi (i + 1) of
                NONE => go (i + 1, "&" :: acc)
              | SOME j =>
                  let val ent = String.substring (s, i + 1, j - i - 1)
                  in
                    case ent of
                        "amp" => go (j + 1, "&" :: acc)
                      | "lt" => go (j + 1, "<" :: acc)
                      | "gt" => go (j + 1, ">" :: acc)
                      | "quot" => go (j + 1, "\"" :: acc)
                      | "apos" => go (j + 1, "'" :: acc)
                      | _ =>
                          if String.size ent > 1 andalso String.sub (ent, 0) = #"#" then
                            let
                              val numPart = String.extract (ent, 1, NONE)
                              val codeOpt =
                                if String.size numPart > 0
                                   andalso (String.sub (numPart, 0) = #"x"
                                            orelse String.sub (numPart, 0) = #"X")
                                then Int.fromString ("0x" ^ String.extract (numPart, 1, NONE))
                                else Int.fromString numPart
                            in
                              case codeOpt of
                                  SOME code =>
                                    if code >= 0 andalso code < 256
                                    then go (j + 1, String.str (Char.chr code) :: acc)
                                    else go (j + 1, "?" :: acc)
                                | NONE => go (j + 1, "&" :: acc)
                            end
                          else go (j + 1, "&" :: acc)
                  end
          end
    in go (0, []) end

  (* ---------------------------------------------------------------- *)
  (* base64, used for <data>...</data> *)

  val b64Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

  fun toBase64 (v : Word8Vector.vector) : string =
    let
      val len = Word8Vector.length v
      fun byteAt i = Word8.toInt (Word8Vector.sub (v, i))
      fun loop (i, acc) =
        if i >= len then String.implode (List.rev acc)
        else
          let
            val b0 = byteAt i
            val b1 = if i + 1 < len then byteAt (i + 1) else 0
            val b2 = if i + 2 < len then byteAt (i + 2) else 0
            val n = b0 * 65536 + b1 * 256 + b2
            val c0 = String.sub (b64Alphabet, n div 262144)
            val c1 = String.sub (b64Alphabet, (n div 4096) mod 64)
            val c2 = if i + 1 < len then String.sub (b64Alphabet, (n div 64) mod 64) else #"="
            val c3 = if i + 2 < len then String.sub (b64Alphabet, n mod 64) else #"="
          in loop (i + 3, c3 :: c2 :: c1 :: c0 :: acc) end
    in loop (0, []) end

  (* index of c in the alphabet (0..63), 64 for '=', ~1 for anything else *)
  fun b64Val c =
    if c = #"=" then 64
    else
      let fun find i = if i >= 64 then ~1
                        else if String.sub (b64Alphabet, i) = c then i
                        else find (i + 1)
      in find 0 end

  fun fromBase64 (s : string) : Word8Vector.vector option =
    let
      val chars = List.filter (fn c => not (isWsChar c)) (String.explode s)
      val n = List.length chars
    in
      if n = 0 then SOME (Word8Vector.fromList [])
      else if n mod 4 <> 0 then NONE
      else
        let
          fun groups [] = SOME []
            | groups (a :: b :: c :: d :: rest) =
                let
                  val va = b64Val a and vb = b64Val b and vc = b64Val c and vd = b64Val d
                in
                  if va < 0 orelse va = 64 orelse vb < 0 orelse vb = 64 then NONE
                  else if vc = ~1 orelse vd = ~1 then NONE
                  else if vc = 64 andalso vd <> 64 then NONE
                  else if (vc = 64 orelse vd = 64) andalso not (List.null rest) then NONE
                  else
                    let val b0 = va * 4 + vb div 16
                    in
                      if vc = 64 then SOME [Word8.fromInt b0]
                      else
                        let val b1 = (vb mod 16) * 16 + vc div 4
                        in
                          if vd = 64 then SOME [Word8.fromInt b0, Word8.fromInt b1]
                          else
                            let val b2 = (vc mod 4) * 64 + vd
                            in
                              case groups rest of
                                  NONE => NONE
                                | SOME restBytes =>
                                    SOME (Word8.fromInt b0 :: Word8.fromInt b1 :: Word8.fromInt b2 :: restBytes)
                            end
                        end
                    end
                end
            | groups _ = NONE
        in
          case groups chars of
              NONE => NONE
            | SOME bytes => SOME (Word8Vector.fromList bytes)
        end
    end

  (* ---------------------------------------------------------------- *)
  (* number formatting (mirrors the fleet's fmtReal convention: fixed
     decimal, always a '.', leading '-' rather than '~') *)

  fun fmtReal r =
    let val s = Real.fmt (StringCvt.FIX (SOME 9)) r
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  fun fmtInt (n : IntInf.int) =
    let val s = IntInf.toString n
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  (* ---------------------------------------------------------------- *)
  (* equality (real is not an SML equality type, so `value` cannot use `=`) *)

  fun eq (PDict a, PDict b) =
        List.length a = List.length b
        andalso ListPair.all (fn ((k1, v1), (k2, v2)) => k1 = k2 andalso eq (v1, v2)) (a, b)
    | eq (PArray a, PArray b) =
        List.length a = List.length b andalso ListPair.all eq (a, b)
    | eq (PString a, PString b) = a = b
    | eq (PInt a, PInt b) = a = b
    | eq (PReal a, PReal b) = Real.== (a, b) orelse Real.abs (a - b) <= 1E~6
    | eq (PBool a, PBool b) = a = b
    | eq (PData a, PData b) = a = b
    | eq (PDate a, PDate b) = a = b
    | eq (_, _) = false

  (* ---------------------------------------------------------------- *)
  (* serialization *)

  fun valueToXml (PDict kvs) =
        "<dict>"
        ^ String.concat (List.map (fn (k, v) => "<key>" ^ escapeText k ^ "</key>" ^ valueToXml v) kvs)
        ^ "</dict>"
    | valueToXml (PArray vs) = "<array>" ^ String.concat (List.map valueToXml vs) ^ "</array>"
    | valueToXml (PString s) = "<string>" ^ escapeText s ^ "</string>"
    | valueToXml (PInt n) = "<integer>" ^ fmtInt n ^ "</integer>"
    | valueToXml (PReal r) = "<real>" ^ fmtReal r ^ "</real>"
    | valueToXml (PBool true) = "<true/>"
    | valueToXml (PBool false) = "<false/>"
    | valueToXml (PData bytes) = "<data>" ^ toBase64 bytes ^ "</data>"
    | valueToXml (PDate s) = "<date>" ^ escapeText s ^ "</date>"

  fun toXmlString v =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    ^ "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
    ^ "<plist version=\"1.0\">" ^ valueToXml v ^ "</plist>\n"

  (* ---------------------------------------------------------------- *)
  (* parsing *)

  fun parseXml (input : string) : value option =
    let
      exception PErr
      val len = String.size input
      val pos = ref 0
      fun atEnd () = !pos >= len
      fun cur () = String.sub (input, !pos)
      fun advance () = pos := !pos + 1
      fun isNameChar c = Char.isAlphaNum c orelse c = #"-" orelse c = #"_"

      fun skipWs () = while not (atEnd ()) andalso isWsChar (cur ()) do advance ()

      fun startsWith lit =
        let val n = String.size lit
        in !pos + n <= len andalso String.substring (input, !pos, n) = lit end

      fun expectLit lit =
        if startsWith lit then pos := !pos + String.size lit else raise PErr

      fun findLit lit from =
        let
          val n = String.size lit
          fun go i = if i + n > len then NONE
                     else if String.substring (input, i, n) = lit then SOME i
                     else go (i + 1)
        in go from end

      (* skip <?xml ...?>, <!DOCTYPE ...>/<!-- ... -->, and whitespace *)
      fun skipMisc () =
        let val () = skipWs ()
        in
          if startsWith "<?" then
            (case findLit "?>" (!pos) of
                 NONE => raise PErr
               | SOME i => (pos := i + 2; skipMisc ()))
          else if startsWith "<!--" then
            (case findLit "-->" (!pos) of
                 NONE => raise PErr
               | SOME i => (pos := i + 3; skipMisc ()))
          else if startsWith "<!" then
            (case findLit ">" (!pos) of
                 NONE => raise PErr
               | SOME i => (pos := i + 1; skipMisc ()))
          else ()
        end

      (* reads "<name ...>" or "<name .../>"; returns (name, selfClosing) *)
      fun readOpenTag () =
        let
          val () = expectLit "<"
          val startN = !pos
          val () = while not (atEnd ()) andalso isNameChar (cur ()) do advance ()
          val name = String.substring (input, startN, !pos - startN)
          val () = if name = "" then raise PErr else ()
          fun skipAttrs () =
            let val () = skipWs ()
            in
              if atEnd () then raise PErr
              else if startsWith "/>" then (pos := !pos + 2; true)
              else if startsWith ">" then (pos := !pos + 1; false)
              else
                let
                  val () =
                    while not (atEnd ()) andalso cur () <> #"=" andalso not (isWsChar (cur ()))
                          andalso cur () <> #">" andalso cur () <> #"/"
                    do advance ()
                  val () = skipWs ()
                in
                  if not (atEnd ()) andalso cur () = #"=" then
                    let
                      val () = advance ()
                      val () = skipWs ()
                      val () = if atEnd () then raise PErr else ()
                      val q = cur ()
                      val () = if q = #"\"" orelse q = #"'" then advance () else raise PErr
                      val () = while not (atEnd ()) andalso cur () <> q do advance ()
                      val () = if atEnd () then raise PErr else advance ()
                    in skipAttrs () end
                  else skipAttrs ()
                end
            end
          val selfClosing = skipAttrs ()
        in (name, selfClosing) end

      fun expectCloseTag name =
        let
          val () = skipWs ()
          val () = expectLit ("</" ^ name)
          val () = skipWs ()
        in expectLit ">" end

      fun readTextUntilClose name =
        let val closeTag = "</" ^ name ^ ">"
        in
          case findLit closeTag (!pos) of
              NONE => raise PErr
            | SOME i =>
                let val text = String.substring (input, !pos, i - !pos)
                in pos := i + String.size closeTag; text end
        end

      fun parseIntInf str =
        let
          val s = trim str
          val (neg, digits) =
            if String.size s > 0 andalso String.sub (s, 0) = #"-"
            then (true, String.extract (s, 1, NONE))
            else (false, s)
        in
          if digits = "" orelse not (List.all Char.isDigit (String.explode digits))
          then raise PErr
          else
            let
              val v =
                List.foldl
                  (fn (c, acc) => acc * 10 + IntInf.fromInt (Char.ord c - Char.ord #"0"))
                  (0 : IntInf.int) (String.explode digits)
            in if neg then ~v else v end
        end

      fun parseReal str =
        let
          val s = trim str
          val n = String.size s
          val neg = n > 0 andalso String.sub (s, 0) = #"-"
          val start0 = if neg then 1 else 0
          fun digitsEnd i = if i < n andalso Char.isDigit (String.sub (s, i))
                             then digitsEnd (i + 1) else i
          val intEnd = digitsEnd start0
          val hasFrac = intEnd < n andalso String.sub (s, intEnd) = #"."
          val fracStart = if hasFrac then intEnd + 1 else intEnd
          val fracEnd = if hasFrac then digitsEnd fracStart else fracStart
          val hasExp = fracEnd < n andalso (String.sub (s, fracEnd) = #"e" orelse String.sub (s, fracEnd) = #"E")
          val expSignPos = if hasExp then fracEnd + 1 else fracEnd
          val (expNeg, expDigStart) =
            if hasExp andalso expSignPos < n
               andalso (String.sub (s, expSignPos) = #"-" orelse String.sub (s, expSignPos) = #"+")
            then (String.sub (s, expSignPos) = #"-", expSignPos + 1)
            else (false, expSignPos)
          val expDigEnd = if hasExp then digitsEnd expDigStart else expDigStart
          val intDigits = String.substring (s, start0, intEnd - start0)
          val fracDigits = if hasFrac then String.substring (s, fracStart, fracEnd - fracStart) else ""
          val expDigits = if hasExp then String.substring (s, expDigStart, expDigEnd - expDigStart) else ""
          val validEnd = if hasExp then expDigEnd else fracEnd
        in
          if intDigits = "" orelse validEnd <> n
             orelse (hasFrac andalso fracDigits = "")
             orelse (hasExp andalso expDigits = "")
          then raise PErr
          else
            let
              fun digitsToReal ds =
                List.foldl (fn (c, acc) => acc * 10.0 + Real.fromInt (Char.ord c - Char.ord #"0"))
                           0.0 (String.explode ds)
              val mantissa = digitsToReal (intDigits ^ fracDigits)
              val fracLen = String.size fracDigits
              fun pow10 k = if k <= 0 then 1.0 else 10.0 * pow10 (k - 1)
              val scaled = mantissa / pow10 fracLen
              val expVal = if hasExp then
                             (case Int.fromString expDigits of SOME e => e | NONE => raise PErr)
                           else 0
              val signedExp = if expNeg then ~expVal else expVal
              val withExp = if signedExp >= 0 then scaled * pow10 signedExp
                            else scaled / pow10 (~signedExp)
            in if neg then ~withExp else withExp end
        end

      fun parseValue () =
        let
          val () = skipWs ()
          val (name, selfClosing) = readOpenTag ()
        in
          case name of
              "dict" =>
                if selfClosing then PDict []
                else
                  let
                    fun loop acc =
                      let val () = skipWs ()
                      in
                        if startsWith "</dict>" then
                          (pos := !pos + String.size "</dict>"; PDict (List.rev acc))
                        else
                          let
                            val (kname, kself) = readOpenTag ()
                            val () = if kname <> "key" then raise PErr else ()
                            val keyText = if kself then "" else readTextUntilClose "key"
                            val key = unescapeText keyText
                            val v = parseValue ()
                          in loop ((key, v) :: acc) end
                      end
                  in loop [] end
            | "array" =>
                if selfClosing then PArray []
                else
                  let
                    fun loop acc =
                      let val () = skipWs ()
                      in
                        if startsWith "</array>" then
                          (pos := !pos + String.size "</array>"; PArray (List.rev acc))
                        else loop (parseValue () :: acc)
                      end
                  in loop [] end
            | "string" =>
                if selfClosing then PString "" else PString (unescapeText (readTextUntilClose "string"))
            | "integer" =>
                if selfClosing then raise PErr else PInt (parseIntInf (readTextUntilClose "integer"))
            | "real" =>
                if selfClosing then raise PErr else PReal (parseReal (readTextUntilClose "real"))
            | "true" =>
                (if not selfClosing then ignore (readTextUntilClose "true") else (); PBool true)
            | "false" =>
                (if not selfClosing then ignore (readTextUntilClose "false") else (); PBool false)
            | "data" =>
                if selfClosing then PData (Word8Vector.fromList [])
                else
                  (case fromBase64 (readTextUntilClose "data") of
                       NONE => raise PErr
                     | SOME bytes => PData bytes)
            | "date" =>
                if selfClosing then raise PErr else PDate (trim (readTextUntilClose "date"))
            | _ => raise PErr
        end
    in
      (let
         val () = skipMisc ()
         val (name, selfClosing) = readOpenTag ()
         val () = if name <> "plist" then raise PErr else ()
         val v =
           if selfClosing then raise PErr
           else
             let
               val v = parseValue ()
               val () = skipWs ()
               val () = expectCloseTag "plist"
               val () = skipWs ()
             in if atEnd () then v else raise PErr end
       in SOME v end)
      handle _ => NONE
    end
end
