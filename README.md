# sml-uri

[![CI](https://github.com/sjqtentacles/sml-uri/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-uri/actions/workflows/ci.yml)

RFC 3986 URIs and `application/x-www-form-urlencoded` queries for Standard ML:
percent codec with per-component encode sets, generic URI parse/serialize,
strict validation, authority (userinfo/host/port) access, reference resolution,
normalization and comparison, path and query editing, and a small CLI.

Pure Standard ML over the Basis library -- no dependencies. The URI parser is
a direct, total implementation of the RFC 3986 Appendix B decomposition and
the section 5.2 reference-resolution algorithm (no parser-combinator
dependency), so the whole library is self-contained and deterministic.
Verified on **MLton** and **Poly/ML** against all 42 RFC 3986 section 5.4
resolution examples.

## Modules

| Structure | Spec | Purpose |
| --- | --- | --- |
| `Percent` | RFC 3986 section 2 | `encode`/`decode`, per-component encoders, strict `decodeOpt`, form `+`-encoding, `normalize` |
| `Query`   | WHATWG urlencoded | parse/build/get/getAll/add/set/remove over ordered pairs |
| `Uri`     | RFC 3986 | parse, validate, toString, authority parts, resolve, normalize, compare, path and query editing |

## API

```sml
structure Percent : sig
  val encode : string -> string        val decode : string -> string
  val encodeForm : string -> string    val decodeForm : string -> string
  val normalize : string -> string
  val encodeWith : (char -> bool) -> string -> string   (* predicate = kept *)
  val encodePathSegment : string -> string
  val encodePath : string -> string    val encodeQuery : string -> string
  val encodeFragment : string -> string
  val encodeUserinfo : string -> string
  val encodeFormStrict : string -> string
  val isValid : string -> bool         val decodeOpt : string -> string option
end

structure Query : sig
  type query = (string * string) list
  val parse : string -> query          val build : query -> string
  val get : query -> string -> string option
  val getAll : query -> string -> string list
  val member : query -> string -> bool
  val add : query -> string * string -> query
  val set : query -> string * string -> query
  val remove : query -> string -> query
  val parseRaw : string -> (string * string option) list
end

structure Uri : sig
  type uri =
    { scheme : string option, authority : string option, path : string
    , query : string option, fragment : string option }
  val parse : string -> uri            val toString : uri -> string
  val resolve : uri -> uri -> uri      val resolveStr : string -> string -> string
  val removeDotSegments : string -> string
  val normalize : uri -> uri           val relativize : uri -> uri -> uri
  val withPath : uri -> string -> uri  val withQuery : uri -> string -> uri
  val withFragment : uri -> string -> uri
  val withoutQuery : uri -> uri        val withoutFragment : uri -> uri
  val queryParams : uri -> (string * string) list

  (* authority *)
  type authority = { userinfo : string option, host : string, port : string option }
  val splitAuthority : string -> authority
  val authorityToString : authority -> string
  val authority : uri -> authority option
  val userinfo : uri -> string option  val host : uri -> string option
  val port : uri -> int option         val effectivePort : uri -> int option
  val withScheme : uri -> string -> uri
  val withUserinfo : uri -> string -> uri
  val withHost : uri -> string -> uri  val withPort : uri -> int option -> uri
  val withoutUserinfo : uri -> uri

  (* strict validation *)
  datatype error =
      BadScheme | BadUserinfo of int | BadHost of int | BadPort of int
    | BadPath of int | BadQuery of int | BadFragment of int | BadEscape of int
  val validate : string -> error option
  val parseStrict : string -> uri option
  val errorToString : error -> string

  (* path and query editing *)
  val segments : uri -> string list    val withSegments : uri -> string list -> uri
  val appendSegment : uri -> string -> uri
  val parent : uri -> uri              val basename : uri -> string
  val extension : uri -> string option
  val withQueryParams : uri -> (string * string) list -> uri
  val addParam : uri -> string * string -> uri
  val setParam : uri -> string * string -> uri
  val removeParam : uri -> string -> uri

  (* scheme-based normalization and comparison *)
  val normalizeScheme : uri -> uri
  val equal : uri * uri -> bool        val compare : uri * uri -> order
  val equivalent : uri * uri -> bool
  val isAbsolute : uri -> bool         val isRelativeRef : uri -> bool
  val hasAuthority : uri -> bool
end
```

URI components are stored *raw* (still percent-encoded), so `toString o parse`
is the exact identity; decode individual pieces with `Percent.decode`.
`Percent.decode` is lenient: a `%` that is not followed by two hex digits is
kept as a literal. `Percent.decodeOpt` returns `NONE` for such input instead.

### Example

```sml
val u = Uri.parse "http://example.com/path?a=1&b=2#frag"
val () = print (#path u ^ "\n")                       (* /path *)
val q = Uri.queryParams u                              (* [("a","1"),("b","2")] *)
val abs = Uri.resolveStr "http://a/b/c/d;p?q" "../g"   (* http://a/b/g *)
```

### Normalization, relativization & setters

`Uri.normalize` applies RFC 3986 section 6 *syntax-based normalization*:
lowercases the scheme and host, drops the default port for the scheme (http
80, https 443, ftp 21, ws 80, wss 443), normalizes percent-encoding (uppercase
hex digits, decode unreserved bytes), and removes dot segments from the path. A
relative reference keeps the leading `..` segments it needs (`a/../../b` becomes
`../b`).
`Percent.normalize` exposes the percent-encoding part on its own.
Neither merges malformed input into something else: text after the `]` of an
IP literal stays part of the host (`http://[::1]x/` is not `http://[::1]/`), and
`Percent.normalize` never completes a broken escape (`%2%35` stays as it is).

`relativize base target` is the inverse of `resolve`: when both share a scheme
and authority and base's path is a prefix of target's, it yields a relative
reference such that `resolve base (relativize base target) = target` (otherwise
the target is returned unchanged, as it is when no relative reference exists,
e.g. from `http://a?q` to `http://a`). The `with*` helpers return a copy with one
component replaced or dropped.

```sml
Uri.toString (Uri.normalize (Uri.parse "HTTP://Example.COM:80/a/./b/../c"))
  (* "http://example.com/a/c" *)
Uri.removeDotSegments "/a/b/c/./../../g"            (* "/a/g" *)
Percent.normalize "%7e"                              (* "~" *)
Uri.toString (Uri.withoutFragment (Uri.parse "http://h/p#frag"))  (* "http://h/p" *)
val rel = Uri.relativize (Uri.parse "http://a/b/") (Uri.parse "http://a/b/c/d")
  (* Uri.toString rel = "c/d" *)
```

### Authority: userinfo, host and port

The record keeps the authority as one raw string. `Uri.splitAuthority` and the
accessors take it apart: the userinfo ends at the first `@`, and the port
starts at the first `:` after it (or after the closing `]` of an IP literal).

```sml
val u = Uri.parse "https://user:secret@[2001:db8::7]:8443/x"
Uri.host u                                   (* SOME "2001:db8::7", no brackets *)
Uri.port u                                   (* SOME 8443 *)
Uri.userinfo u                               (* SOME "user:secret" *)
Uri.toString (Uri.withoutUserinfo u)         (* "https://[2001:db8::7]:8443/x" *)
Uri.effectivePort (Uri.parse "http://h/")    (* SOME 80 *)
Uri.port (Uri.parse "http://h:99999")        (* NONE: above 65535 *)
Uri.toString (Uri.withPort (Uri.withHost (Uri.parse "http://h/") "::1") (SOME 8080))
  (* "http://[::1]:8080/" *)
```

`port` never raises: it accepts digits only and returns `NONE` above 65535, on
MLton's 32-bit `int` as well.

### Strict validation

`Uri.parse` is total and accepts any string. `Uri.validate` checks a string
against the RFC 3986 grammar (a URI or a relative reference) and reports the
first error with its byte offset; `Uri.parseStrict` parses only valid input.

```sml
Uri.validate "http://h:8080/a?b#c"      (* NONE *)
Uri.validate "http://h:1:2/"            (* SOME (BadPort 10) *)
Uri.validate "http://[::1/x"            (* SOME (BadHost 7) *)
Uri.validate "/a b"                     (* SOME (BadPath 2) *)
Uri.validate "/%zz"                     (* SOME (BadEscape 1) *)
Uri.parseStrict "1a:b"                  (* NONE: BadScheme *)
Option.map Uri.errorToString (Uri.validate "/a b")
  (* SOME "invalid character in path at offset 2" *)
```

Hosts may be reg-names, IPv4 addresses, or bracketed `IPv6address` and
`IPvFuture` literals. Zone identifiers (RFC 6874) are rejected, and the port is
any run of digits, as in the grammar.

### Encoding one component

`Percent.encode` escapes everything but unreserved characters, which suits a
single value. The per-component encoders keep the delimiters their component
allows:

```sml
Percent.encode            "a/b c"      (* "a%2Fb%20c" *)
Percent.encodePathSegment "a/b c"      (* "a%2Fb%20c" *)
Percent.encodePath        "/a b/c?d"   (* "/a%20b/c%3Fd" *)
Percent.encodeQuery       "a=1&b=x y"  (* "a=1&b=x%20y" *)
Percent.encodeUserinfo    "me:p@ss"    (* "me:p%40ss" *)
Percent.encodeWith Char.isAlpha "a-b"  (* "a%2Db": the predicate says what to keep *)
Percent.encodeFormStrict  "a b*~"      (* "a+b*%7E", the exact WHATWG set *)
Percent.encodeForm        "a b*~"      (* "a+b%2A~" *)
```

### Editing paths and queries

```sml
val u = Uri.parse "http://example.com/files/a.tar.gz?x=1"
Uri.segments u                                  (* ["files", "a.tar.gz"] *)
Uri.basename u                                  (* "a.tar.gz" *)
Uri.extension u                                 (* SOME "gz" *)
Uri.toString (Uri.parent u)                     (* "http://example.com/files/" *)
Uri.toString (Uri.appendSegment (Uri.parse "http://h/a") "b/c d")
  (* "http://h/a/b%2Fc%20d" *)
Uri.toString (Uri.withSegments u ["my docs", "x"])
  (* "http://example.com/my%20docs/x?x=1" *)
Uri.toString (Uri.addParam u ("q", "x y"))      (* "...a.tar.gz?x=1&q=x+y" *)
Uri.toString (Uri.setParam u ("x", "2"))        (* "...a.tar.gz?x=2" *)
Uri.toString (Uri.removeParam u "x")            (* "...a.tar.gz" *)
Query.parseRaw "a&b="                           (* [("a", NONE), ("b", SOME "")] *)
```

`addParam` appends to the existing query text; `setParam` and `removeParam`
rewrite the query in form-encoding. `parent` drops the query and fragment.

### Equivalence

`Uri.normalizeScheme` adds the scheme-based rules of RFC 3986 section 6.2.3 to
`normalize`: leading zeros are stripped from the port, and an empty path
becomes `/` for http, https, ws, wss and ftp. `Uri.equivalent` compares after
that normalization; `Uri.equal` and `Uri.compare` compare the components as
they are.

```sml
Uri.toString (Uri.normalizeScheme (Uri.parse "HTTP://Example.com:080"))
  (* "http://example.com/" *)
Uri.equivalent (Uri.parse "example://a/b/c/%7Bfoo%7D",
                Uri.parse "eXAMPLE://a/./b/../b/%63/%7bfoo%7d")   (* true *)
Uri.equal (Uri.parse "HTTP://h/", Uri.parse "http://h/")           (* false *)
```

## CLI

```sh
make cli
./bin/uri parse     "http://h/a?b=c#d"            # five lines, "scheme: http" ...
./bin/uri resolve   "http://a/b/c/d;p?q" "../g"   # http://a/b/g
./bin/uri normalize "HTTP://Example.COM:80/a/./b" # http://example.com/a/b
./bin/uri query     "http://h/p?a=1&b=x+y"        # a=1 and b=x y, one per line
./bin/uri encode    "hello world/&"               # hello%20world%2F%26
./bin/uri decode    "%2F"                         # /
```

Each result is printed on its own line. Wrong usage prints a summary to stderr
and exits with status 1. The sources are `bin/uri.sml` and `bin/uri.mlb`.

## Build & test

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make cli         # build ./bin/uri
make example     # build + run the demo
make clean
```

## Demo

[`examples/demo.sml`](examples/demo.sml) parses a fixed URI into its components,
round-trips and normalizes it, resolves a relative reference, runs the
percent codec, and then shows the authority accessors, strict validation and
the path and query editors. It is pure string processing, so the output is identical on every
run and on both compilers. Run it with:

```
$ make example
parse https://User@Example.COM:443/a/./b/../c?x=1&y=2#frag
  scheme    = "https"
  authority = "User@Example.COM:443"
  path      = "/a/./b/../c"
  query     = "x=1&y=2"
  fragment  = "frag"
  toString roundtrip = https://User@Example.COM:443/a/./b/../c?x=1&y=2#frag
  normalized         = https://User@example.com/a/c?x=1&y=2#frag

queryParams: x=1, y=2

resolve "http://a/b/c/d;p?q" "../../g" = http://a/g
removeDotSegments "/a/b/c/./../../g" = /a/g

Percent.encode "a b/c?" = a%20b%2Fc%3F
Percent.decode "a%20b%2Fc" = a b/c

parse https://user:secret@[2001:db8::7]:8443/files/a.tar.gz?x=1
  host            = "2001:db8::7"
  port            = 8443
  userinfo        = "user:secret"
  withoutUserinfo = https://[2001:db8::7]:8443/files/a.tar.gz?x=1
  basename        = a.tar.gz
  extension       = "gz"
  parent          = https://user:secret@[2001:db8::7]:8443/files/
effectivePort http://example.com = 80

validate "http://h:8080/a?b#c" = ok
validate "http://h:1:2/" = invalid character in port at offset 10
validate "http://[::1/x" = invalid host at offset 7
validate "/a b" = invalid character in path at offset 2
validate "/%zz" = malformed percent-escape at offset 1

appendSegment + addParam = http://example.com/my%20docs/a%2Fb.txt?q=x+y%26z
segments = ["my docs", "a/b.txt"]
normalizeScheme "HTTP://Example.com:080" = http://example.com/
equivalent to "http://example.com/": true
Percent.encodePath "/a b/c?d" = /a%20b/c%3Fd
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-uri
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-uri/sml-uri.mlb` from your own
`.mlb`, or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Tests

614 deterministic checks: percent codec edge cases and per-component encode
sets, form `+`-encoding, query parse/build/edit, URI round-trips, component
extraction, all 42 RFC 3986 section 5.4 reference-resolution examples (23
normal, 19 abnormal), the section 6.2.2 and 6.2.3 equivalence examples,
authority splitting and port bounds, a corpus of valid and invalid URIs for
the strict validator (including the section 1.1.2 examples), path and query
editing, and 42 property tests over generated input. Run `make all-tests`.

## License

MIT. See [LICENSE](LICENSE).
