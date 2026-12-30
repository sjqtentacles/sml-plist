(* plist.sig

   Apple property list ("plist") value model and XML-plist codec, in pure
   Standard ML.

   `value` mirrors the eight plist primitive types documented in the
   `plist(5)` man page / Apple's "About Property Lists" developer
   documentation / the Wikipedia "Property list" article: dictionaries,
   arrays, strings, integers, reals, booleans, base64 binary blobs ("data"),
   and dates. Dictionaries and arrays keep their members in source/insertion
   order (a plist `<dict>` is an ordered sequence of key/value pairs, not a
   sorted map); duplicate keys are preserved verbatim rather than merged.

   Dates are kept as opaque ISO-8601 strings (the literal text inside
   `<date>...</date>`) rather than decoded into a calendar/clock type -- this
   library does no date arithmetic and stays free of wall-clock or timezone
   dependencies.

   `parseXml` accepts the standard XML-plist envelope (optional `<?xml ...?>`
   prolog, optional `<!DOCTYPE plist ...>`, `<plist version="...">` wrapping a
   single value) and returns `NONE` on any malformed input instead of raising.
   `toXmlString` serializes a `value` back to that same XML form; a
   `parseXml o toXmlString` round trip reproduces the original value.

   Binary plist (`bplist00`) is NOT implemented by this library -- see the
   README for rationale and scope. This module handles the XML plist format
   only. *)

signature PLIST =
sig
  datatype value =
      PDict of (string * value) list
    | PArray of value list
    | PString of string
    | PInt of IntInf.int
    | PReal of real
    | PBool of bool
    | PData of Word8Vector.vector
    | PDate of string  (* opaque ISO 8601 text, e.g. "2011-11-11T11:11:11Z" *)

  (* Structural equality that is safe for `value` (plain `=` does not work:
     `real` is not an SML equality type, so `value` isn't one either). Reals
     are compared with a small epsilon; `PData` byte-for-byte. *)
  val eq : value * value -> bool

  (* Parse a full XML plist document (prolog/DOCTYPE optional) into a value.
     NONE on any malformed input -- unknown tags, mismatched open/close tags,
     unknown entities, an `&` that starts no reference, unparseable numbers,
     invalid base64 in a <data> element, etc. A leading UTF-8 byte-order mark
     is skipped. CR LF and a lone CR are read as a line feed, as XML requires;
     `&#13;` gives a carriage return. *)
  val parseXml : string -> value option

  (* Serialize a value as a complete XML plist document, including the
     `<?xml ...?>` prolog, the `<!DOCTYPE plist ...>` line, and the
     `<plist version="1.0">` wrapper. Strings, keys and dates are written as
     they are, so the result is well-formed XML only if they are valid UTF-8
     without the characters XML 1.0 forbids (most control characters);
     `toXml` checks that. *)
  val toXmlString : value -> string

  (* `toXmlString`, or NONE if a string, key or date cannot be written as
     well-formed XML. *)
  val toXml : value -> string option
end
