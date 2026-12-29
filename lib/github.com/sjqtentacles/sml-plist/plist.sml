(* plist.sml - XML property list ("plist") value model, hand-written parser,
   and serializer.

   No external XML library is used: plist's XML subset is small (eight tag
   names, no namespaces) so a
   focused recursive-descent scanner over the raw string is simpler than
   pulling in a general XML parser. All scanning is bounds-checked; malformed
   input yields `NONE` rather than raising.

   Base64 (for `<data>`) and an exact decimal real formatter/parser are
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
                 | #"\r" => "&#13;"  (* a raw one is read back as a line feed *)
                 | _ => String.str c)
      s

  exception BadRef

  (* the XML 1.0 `Char` production *)
  fun isXmlChar code =
    code = 9 orelse code = 10 orelse code = 13
    orelse (code >= 32 andalso code < 0xD800)
    orelse (code >= 0xE000 andalso code < 0xFFFE)
    orelse (code >= 0x10000 andalso code <= 0x10FFFF)

  (* is s well-formed UTF-8 made only of characters XML 1.0 allows? *)
  fun isXmlText s =
    let
      val n = String.size s
      fun byte i = Char.ord (String.sub (s, i))
      (* k continuation bytes from i; `least` excludes overlong forms *)
      fun tail (i, 0, acc, least) =
            acc >= least andalso isXmlChar acc andalso go i
        | tail (i, k, acc, least) =
            i < n andalso byte i div 64 = 2
            andalso tail (i + 1, k - 1, acc * 64 + byte i mod 64, least)
      and go i =
        i >= n orelse
        let val b = byte i
        in
          if b < 0x80 then isXmlChar b andalso go (i + 1)
          else if b < 0xC0 then false
          else if b < 0xE0 then tail (i + 1, 1, b - 0xC0, 0x80)
          else if b < 0xF0 then tail (i + 1, 2, b - 0xE0, 0x800)
          else b < 0xF8 andalso tail (i + 1, 3, b - 0xF0, 0x10000)
        end
    in go 0 end

  (* UTF-8 encoding of a code point; raises BadRef unless isXmlChar *)
  fun utf8 code =
    let
      fun chr n = String.str (Char.chr n)
      fun tail n = chr (128 + n mod 64)
    in
      if not (isXmlChar code) then raise BadRef
      else if code < 0x80 then chr code
      else if code < 0x800 then chr (0xC0 + code div 64) ^ tail code
      else if code < 0x10000 then
        chr (0xE0 + code div 4096) ^ tail (code div 64) ^ tail code
      else
        chr (0xF0 + code div 262144) ^ tail (code div 4096)
        ^ tail (code div 64) ^ tail code
    end

  (* the text of a numeric reference after '#', e.g. "65" or "x41". The
     accumulator stops at the first value past 10FFFF, so it never overflows
     a 32-bit int. *)
  fun decodeCharRef s =
    let
      val hex = String.isPrefix "x" s orelse String.isPrefix "X" s
      val digits = if hex then String.extract (s, 1, NONE) else s
      val base = if hex then 16 else 10
      fun digit c =
        if Char.isDigit c then Char.ord c - Char.ord #"0"
        else if hex andalso Char.isHexDigit c
        then Char.ord (Char.toLower c) - Char.ord #"a" + 10
        else raise BadRef
      fun step (c, acc) =
        let val n = acc * base + digit c
        in if n > 0x10FFFF then raise BadRef else n end
    in
      if digits = "" then raise BadRef
      else utf8 (List.foldl step 0 (String.explode digits))
    end

  (* raises BadRef on an unknown entity, an invalid numeric character reference
     or an `&` that starts neither *)
  fun unescapeText s =
    let
      val len = String.size s
      fun go (i, acc) =
        if i >= len then String.concat (List.rev acc)
        else if String.sub (s, i) <> #"&" then go (i + 1, String.str (String.sub (s, i)) :: acc)
        else
          let
            fun findSemi j =
              if j >= len then NONE
              else if String.sub (s, j) = #";" then SOME j
              else findSemi (j + 1)
          in
            case findSemi (i + 1) of
                NONE => raise BadRef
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
                            go (j + 1, decodeCharRef (String.extract (ent, 1, NONE)) :: acc)
                          else raise BadRef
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
  (* real numbers: exact decimal -> double conversion, and a formatter whose
     output always converts back to the same double *)

  (* `digits` (decimal digits only) scaled by 10^exp10, correctly rounded
     (half to even). Overflow gives infinity, underflow gives zero. *)
  fun decimalToReal (digits, exp10 : IntInf.int) : real =
    let
      val sig0 = Substring.dropl (fn c => c = #"0") (Substring.full digits)
      val nd = Substring.size sig0
      val magnitude = exp10 + IntInf.fromInt nd  (* value < 10^magnitude *)
    in
      if nd = 0 orelse magnitude < ~330 then 0.0
      else if magnitude > 310 then Real.posInf
      else
        let
          (* A midpoint between two doubles has fewer than 800 significant
             digits, so later ones only matter if one of them is nonzero; a
             single extra 1 then stands for them all. *)
          val keep = 800
          val (ds, e) =
            if nd <= keep then (Substring.string sig0, exp10)
            else
              let
                val (kept, dropped) = Substring.splitAt (sig0, keep)
                val zeros =
                  Substring.isEmpty (Substring.dropl (fn c => c = #"0") dropped)
              in
                (Substring.string kept ^ (if zeros then "0" else "1"),
                 exp10 + IntInf.fromInt (nd - keep - 1))
              end
          val m =
            List.foldl
              (fn (c, acc) => acc * 10 + IntInf.fromInt (Char.ord c - Char.ord #"0"))
              (0 : IntInf.int) (String.explode ds)
          fun pow (b : IntInf.int, k) = IntInf.pow (b, IntInf.toInt k)
          val (num, den) =
            if e >= 0 then (m * pow (10, e), 1 : IntInf.int) else (m, pow (10, ~e))
          val two53 = IntInf.pow (2, 53)
          (* round num/den to q * 2^k, with q <= 2^53 and k >= ~1074 *)
          fun scale k =
            let
              val (n, d) =
                if k >= 0 then (num, den * IntInf.pow (2, k))
                else (num * IntInf.pow (2, ~k), den)
              val (q, r) = IntInf.divMod (n, d)
            in
              if q >= two53 then scale (k + 1)
              else if 2 * r > d orelse (2 * r = d andalso q mod 2 = 1) then (q + 1, k)
              else (q, k)
            end
          val (q, k) =
            scale (Int.max (~1074, IntInf.log2 num - IntInf.log2 den - 53))
          fun pow2 k =
            let
              val base = if k < 0 then 0.5 else 2.0
              fun go (0, acc) = acc
                | go (i, acc) = go (i - 1, acc * base)
            in go (Int.abs k, 1.0) end
        in Real.fromLargeInt q * pow2 k end
    end

  (* Fixed 9-decimal form when that is exact enough to read back as the same
     double, otherwise the fewest significant digits (at most 17) that are.
     Always a leading '-' rather than '~'. *)
  fun fmtReal r =
    if Real.isNan r then "nan"
    else if Real.== (r, Real.posInf) then "+infinity"
    else if Real.== (r, Real.negInf) then "-infinity"
    else
      let
        val a = Real.abs r
        (* a * 10^9 to the nearest integer, computed exactly: the Basis FIX
           output for very large reals is not the same on every compiler *)
        val {man, exp} = Real.toManExp a
        val m = Real.toLargeInt IEEEReal.TO_ZERO (man * 9007199254740992.0) * 1000000000
        val nano =
          if exp >= 53 then m * IntInf.pow (2, exp - 53)
          else let val d = IntInf.pow (2, 53 - exp) in (2 * m + d) div (2 * d) end
        val nanoDigits = IntInf.toString nano
        val padded = StringCvt.padLeft #"0" 10 nanoDigits
        val whole = String.size padded - 9
        val fixed = String.substring (padded, 0, whole) ^ "." ^ String.extract (padded, whole, NONE)
        fun shortest n =
          let
            val s = Real.fmt (StringCvt.SCI (SOME (n - 1))) a
            val (mant, ex) = Substring.splitl (fn c => c <> #"E") (Substring.full s)
            val mant = Substring.string mant
            val ex = valOf (Int.fromString (Substring.string (Substring.triml 1 ex)))
            val digits = String.translate (fn #"." => "" | c => String.str c) mant
          in
            if n >= 17
               orelse Real.== (decimalToReal (digits, IntInf.fromInt (ex - (n - 1))), a)
            then
              mant ^ (if n = 1 then ".0" else "") ^ "e"
              ^ (if ex < 0 then "-" else "") ^ Int.toString (Int.abs ex)
            else shortest (n + 1)
          end
        val body = if Real.== (decimalToReal (nanoDigits, ~9), a) then fixed else shortest 1
      in if Real.signBit r then "-" ^ body else body end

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

  fun isXmlValue (PDict kvs) =
        List.all (fn (k, v) => isXmlText k andalso isXmlValue v) kvs
    | isXmlValue (PArray vs) = List.all isXmlValue vs
    | isXmlValue (PString s) = isXmlText s
    | isXmlValue (PDate s) = isXmlText s
    | isXmlValue _ = true

  fun toXmlString v =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    ^ "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
    ^ "<plist version=\"1.0\">" ^ valueToXml v ^ "</plist>\n"

  fun toXml v = if isXmlValue v then SOME (toXmlString v) else NONE

  (* ---------------------------------------------------------------- *)
  (* parsing *)

  (* XML 1.0 section 2.11: CR LF and a lone CR in the document both stand for a
     line feed; a carriage return in the data is written &#13; *)
  fun normalizeNewlines s =
    let
      fun go (#"\r" :: #"\n" :: rest, acc) = go (rest, #"\n" :: acc)
        | go (#"\r" :: rest, acc) = go (rest, #"\n" :: acc)
        | go (c :: rest, acc) = go (rest, c :: acc)
        | go ([], acc) = String.implode (List.rev acc)
    in
      if CharVector.exists (fn c => c = #"\r") s then go (String.explode s, []) else s
    end

  fun parseXml (document : string) : value option =
    let
      val input = normalizeNewlines document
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

      (* at `opening`: move past the next `closing` *)
      fun skipPast (opening, closing) =
        case findLit closing (!pos + String.size opening) of
            NONE => raise PErr
          | SOME i => pos := i + String.size closing

      (* skip whitespace, comments and processing instructions *)
      fun skipSpace () =
        let val () = skipWs ()
        in
          if startsWith "<?" then (skipPast ("<?", "?>"); skipSpace ())
          else if startsWith "<!--" then (skipPast ("<!--", "-->"); skipSpace ())
          else ()
        end

      (* as skipSpace, and also <!DOCTYPE ...> *)
      fun skipMisc () =
        let val () = skipSpace ()
        in
          if startsWith "<!" then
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
          val () = skipSpace ()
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

      (* character data of <string> and <key>: references are decoded, CDATA
         sections are taken literally, comments and PIs are dropped *)
      fun readCharData name =
        let
          val closeTag = "</" ^ name ^ ">"
          fun upTo from = unescapeText (String.substring (input, from, !pos - from))
          fun go (from, acc) =
            if atEnd () then raise PErr
            else if cur () <> #"<" then (advance (); go (from, acc))
            else if startsWith closeTag then
              let val text = upTo from
              in pos := !pos + String.size closeTag; String.concat (List.rev (text :: acc)) end
            else if startsWith "<![CDATA[" then
              let
                val text = upTo from
                val start = !pos + 9
                val () = skipPast ("<![CDATA[", "]]>")
                val raw = String.substring (input, start, !pos - 3 - start)
              in go (!pos, raw :: text :: acc) end
            else if startsWith "<!--" then
              let val text = upTo from
              in skipPast ("<!--", "-->"); go (!pos, text :: acc) end
            else if startsWith "<?" then
              let val text = upTo from
              in skipPast ("<?", "?>"); go (!pos, text :: acc) end
            else (advance (); go (from, acc))
        in go (!pos, []) end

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
          if s = "nan" then Real.posInf - Real.posInf
          else if s = "+infinity" then Real.posInf
          else if s = "-infinity" then Real.negInf
          else if intDigits = "" orelse validEnd <> n
             orelse (hasFrac andalso fracDigits = "")
             orelse (hasExp andalso expDigits = "")
          then raise PErr
          else
            let
              (* An exponent of more than 10 digits swamps any input's length;
                 decimalToReal turns it into zero or infinity. *)
              val sigExp = Substring.dropl (fn c => c = #"0") (Substring.full expDigits)
              val expVal =
                if Substring.size sigExp > 10 then IntInf.pow (10, 10)
                else Option.getOpt (IntInf.fromString (Substring.string sigExp), 0)
              val signedExp = if expNeg then ~expVal else expVal
              val v = decimalToReal (intDigits ^ fracDigits,
                                     signedExp - IntInf.fromInt (String.size fracDigits))
            in if neg then ~v else v end
        end

      fun parseValue () =
        let
          val () = skipSpace ()
          val (name, selfClosing) = readOpenTag ()
        in
          case name of
              "dict" =>
                if selfClosing then PDict []
                else
                  let
                    fun loop acc =
                      let val () = skipSpace ()
                      in
                        if startsWith "</dict>" then
                          (pos := !pos + String.size "</dict>"; PDict (List.rev acc))
                        else
                          let
                            val (kname, kself) = readOpenTag ()
                            val () = if kname <> "key" then raise PErr else ()
                            val key = if kself then "" else readCharData "key"
                            val v = parseValue ()
                          in loop ((key, v) :: acc) end
                      end
                  in loop [] end
            | "array" =>
                if selfClosing then PArray []
                else
                  let
                    fun loop acc =
                      let val () = skipSpace ()
                      in
                        if startsWith "</array>" then
                          (pos := !pos + String.size "</array>"; PArray (List.rev acc))
                        else loop (parseValue () :: acc)
                      end
                  in loop [] end
            | "string" =>
                if selfClosing then PString "" else PString (readCharData "string")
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
                if selfClosing then raise PErr else PDate (unescapeText (trim (readTextUntilClose "date")))
            | _ => raise PErr
        end
    in
      (let
         (* a UTF-8 byte-order mark *)
         val () = if startsWith "\239\187\191" then pos := 3 else ()
         val () = skipMisc ()
         val (name, selfClosing) = readOpenTag ()
         val () = if name <> "plist" then raise PErr else ()
         val v =
           if selfClosing then raise PErr
           else
             let
               val v = parseValue ()
               val () = expectCloseTag "plist"
               val () = skipSpace ()
             in if atEnd () then v else raise PErr end
       in SOME v end)
      handle _ => NONE
    end
end
