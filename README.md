# sml-plist

[![CI](https://github.com/sjqtentacles/sml-plist/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-plist/actions/workflows/ci.yml)

Apple property list ("plist") value model, parser, and serializer for the
**XML plist** format, in pure Standard ML.

No external XML library, no FFI, no threads, no clock, no randomness: the
same inputs always produce the same outputs under **MLton** and **Poly/ML**.
plist's XML subset is small enough (eight tag names, no namespaces) that this
library hand-parses it directly rather than depending on a general XML
parser.

## Scope

- **XML plist: fully implemented.** Parsing (`parseXml`) and serialization
  (`toXmlString`) of the complete plist value model: `dict`, `array`,
  `string`, `integer`, `real`, `true`/`false`, `data` (base64), and `date`.
  This is the primary, complete deliverable.
- **Binary plist (`bplist00`): NOT implemented.** Apple's binary format
  (magic header, object table, offset table, trailer -- see
  `CFBinaryPList.c` in Apple's open-source CoreFoundation) is meaningfully
  more complex than the XML form and is out of scope for this v1. Feeding a
  binary plist's bytes to `parseXml` returns `NONE` (it fails the XML
  scan); it is not silently misinterpreted. Binary plist decoding is
  possible future work.

## Value model

```sml
datatype value =
    PDict of (string * value) list   (* key/value pairs, order preserved *)
  | PArray of value list
  | PString of string
  | PInt of IntInf.int               (* arbitrary precision *)
  | PReal of real
  | PBool of bool
  | PData of Word8Vector.vector      (* base64 blob, decoded to raw bytes *)
  | PDate of string                  (* opaque ISO 8601 text, not parsed *)
```

`PDict` and `PArray` preserve source order; `PDict` also preserves duplicate
keys verbatim (a plist `<dict>` is an ordered sequence of key/value pairs,
not a sorted map, and this library does not deduplicate or reorder). Dates
are kept as the literal text inside `<date>...</date>` -- no calendar/clock
system is built, so there is no timezone or wall-clock dependency.

`PInt` uses `IntInf.int` (arbitrary precision) rather than the fleet's
default fixed-width `int`, so integers parse identically under MLton's
32-bit `int` and Poly/ML's 63-bit `int` regardless of magnitude.

## API

```sml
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
    | PDate of string

  val eq : value * value -> bool        (* safe equality; real isn't an eqtype *)
  val parseXml : string -> value option (* NONE on any malformed input *)
  val toXmlString : value -> string     (* full document, prolog + DOCTYPE + <plist> *)
  val toXml : value -> string option    (* NONE if a string, key or date has a character
                                           XML 1.0 forbids, or is not UTF-8 *)
end
```

`eq` exists because plain `=` does not typecheck on `value`: `real` is not
an SML equality type, so a datatype with a `PReal of real` arm isn't one
either. `eq` compares reals with a small epsilon and everything else
structurally.

## Example

```sml
val cfg = Plist.PDict [("Name", Plist.PString "Widget"), ("Count", Plist.PInt 3)]
val xml = Plist.toXmlString cfg
val SOME cfg' = Plist.parseXml xml
val true = Plist.eq (cfg, cfg')
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Serialized config plist:
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict><key>AppName</key><string>Widget Manager</string><key>Version</key><integer>7</integer><key>LaunchesToday</key><integer>3</integer><key>Rating</key><real>4.500000000</real><key>AutoUpdate</key><true/><key>Beta</key><false/><key>RecentFiles</key><array><string>report.txt</string><string>notes.txt</string></array><key>Icon</key><data>QUJD</data><key>Installed</key><date>2024-01-15T09:30:00Z</date></dict></plist>


Parsing a fixed XML plist document:
{
  Host = "example.com"
  Port = 8443
  Secure = true
  Aliases = [
    "www.example.com"
    "api.example.com"
  ]
}
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both + byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-plist
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-plist/plist.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest (no dependencies)
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-plist/
  plist.sig    PLIST signature
  plist.sml    value model, hand-written XML parser, base64, serializer
  sources.mlb  ordered source list
  plist.mlb    public basis
examples/
  demo.sml     build + serialize a value; parse a fixed XML plist document
test/
  harness.sml  shared assertion harness
  test.sml     round-trip + fixed-document + edge-case vectors (119 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

119 deterministic checks: round-trip (`parseXml` after `toXmlString`, compared
with `eq`) over hand-built `value` trees covering every variant -- scalars,
`data` (base64, including all 256 byte values and edge-length inputs),
nested arrays/dicts, duplicate dict keys, and big `IntInf` integers beyond
32-bit range; a fixed hand-written XML plist document (modeled on the format
documented at Apple's "About Property Lists" developer docs / the `plist(5)`
man page / Wikipedia's "Property list" article) decoded and checked against
the expected `value`; and edge cases (missing prolog/DOCTYPE, self-closing
empty containers, unterminated tags, empty input, unknown tags, invalid
base64, entity unescaping, numeric character references, comments and
CDATA); and exact round trips and correct rounding for reals. Run `make all-tests` to verify identical
output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
