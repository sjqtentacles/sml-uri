(* Tests for sml-uri. Reference-resolution vectors are from RFC 3986 5.4. *)

structure UriTests =
struct
  open Harness

  fun run () =
    let
      val () = section "percent codec"
      val () = checkString "decode %2F" ("/", Percent.decode "%2F")
      val () = checkString "decode lowercase hex" ("/", Percent.decode "%2f")
      val () = checkString "encode space" ("%20", Percent.encode " ")
      val () = checkString "encode unreserved untouched" ("aZ9-._~", Percent.encode "aZ9-._~")
      val () = checkString "encode reserved" ("a%2Fb%3Fc", Percent.encode "a/b?c")
      val () = checkString "roundtrip" ("hello world/&=", Percent.decode (Percent.encode "hello world/&="))
      val () = checkString "lone percent left literal" ("%", Percent.decode "%")
      val () = checkString "short percent left literal" ("%2", Percent.decode "%2")
      val () = checkString "form encode space -> +" ("a+b", Percent.encodeForm "a b")
      val () = checkString "form decode + -> space" ("a b", Percent.decodeForm "a+b")

      val () = section "query"
      val () = checkBool "parse pairs"
                 (true, Query.parse "a=1&b=2" = [("a","1"),("b","2")])
      val () = checkBool "parse decodes"
                 (true, Query.parse "name=John+Doe&city=N%2FA" = [("name","John Doe"),("city","N/A")])
      val () = checkBool "bare key" (true, Query.parse "flag" = [("flag","")])
      val () = checkBool "empty -> []" (true, Query.parse "" = [])
      val () = checkString "build" ("a=1&b=hello+world", Query.build [("a","1"),("b","hello world")])
      val () = checkBool "get first" (true, Query.get (Query.parse "x=1&x=2") "x" = SOME "1")
      val () = checkBool "getAll" (true, Query.getAll (Query.parse "x=1&x=2&y=3") "x" = ["1","2"])

      val () = checkBool "trailing & ignored" (true, Query.parse "a=1&" = [("a","1")])
      val () = checkBool "leading & ignored" (true, Query.parse "&a=1" = [("a","1")])
      val () = checkBool "doubled & ignored"
                 (true, Query.parse "a=1&&b=2" = [("a","1"),("b","2")])
      val () = checkBool "only & -> []" (true, Query.parse "&&" = [])
      val () = checkBool "lone = is a pair" (true, Query.parse "=" = [("","")])

      val () = section "uri parse / toString round-trip"
      fun roundtrips s = Uri.toString (Uri.parse s) = s
      val () = checkBool "full uri" (true, roundtrips "http://h/a?b=c#d")
      val () = checkBool "with userinfo+port" (true, roundtrips "https://user@host:8443/p/q?x#y")
      val () = checkBool "mailto (no authority)" (true, roundtrips "mailto:a@b.com")
      val () = checkBool "relative path only" (true, roundtrips "../a/b")
      val () = checkBool "absolute path only" (true, roundtrips "/a/b/c")
      val () = checkBool "query only" (true, roundtrips "?just=query")
      val () = checkBool "fragment only" (true, roundtrips "#frag")
      val () = checkBool "scheme empty path" (true, roundtrips "foo:")

      val () = section "uri component extraction"
      val u = Uri.parse "http://example.com:80/path?a=1&b=2#sec"
      val () = checkBool "scheme" (true, #scheme u = SOME "http")
      val () = checkBool "authority" (true, #authority u = SOME "example.com:80")
      val () = checkString "path" ("/path", #path u)
      val () = checkBool "query" (true, #query u = SOME "a=1&b=2")
      val () = checkBool "fragment" (true, #fragment u = SOME "sec")
      val () = checkBool "queryParams" (true, Uri.queryParams u = [("a","1"),("b","2")])

      val () = section "reference resolution (RFC 3986 5.4 examples)"
      val base = "http://a/b/c/d;p?q"
      fun res r = Uri.resolveStr base r
      val () = checkString "g" ("http://a/b/c/g", res "g")
      val () = checkString "./g" ("http://a/b/c/g", res "./g")
      val () = checkString "g/" ("http://a/b/c/g/", res "g/")
      val () = checkString "/g" ("http://a/g", res "/g")
      val () = checkString "?y" ("http://a/b/c/d;p?y", res "?y")
      val () = checkString "g?y" ("http://a/b/c/g?y", res "g?y")
      val () = checkString "#s" ("http://a/b/c/d;p?q#s", res "#s")
      val () = checkString "../g" ("http://a/b/g", res "../g")
      val () = checkString "../../g" ("http://a/g", res "../../g")
      val () = checkString "../.." ("http://a/", res "../..")
      val () = checkString "." ("http://a/b/c/", res ".")
      val () = checkString "absolute ref" ("https://x/y", res "https://x/y")
      val () = checkString "empty -> base" ("http://a/b/c/d;p?q", res "")

      val () = section "percent normalization (RFC 3986 6.2.2)"
      val () = checkString "decode unreserved %7e -> ~" ("~", Percent.normalize "%7e")
      val () = checkString "uppercase reserved %2f -> %2F" ("%2F", Percent.normalize "%2f")
      val () = checkString "mixed" ("a~b%2F", Percent.normalize "a%7eb%2f")
      val () = checkString "lone percent left literal" ("%", Percent.normalize "%")

      val () = section "remove_dot_segments"
      (* RFC 3986 5.2.4's own worked example. *)
      val () = checkString "canonical" ("/a/g", Uri.removeDotSegments "/a/b/c/./../../g")
      val () = checkString "one-up" ("/a/b/g", Uri.removeDotSegments "/a/b/c/./../g")
      val () = checkString "trailing dot" ("/a/b/", Uri.removeDotSegments "/a/b/c/..")

      val () = section "syntax-based normalization (RFC 3986 section 6)"
      fun norm s = Uri.toString (Uri.normalize (Uri.parse s))
      val () = checkString "scheme+host+port+path"
                 ("http://example.com/a/c", norm "HTTP://Example.COM:80/a/./b/../c")
      val () = checkString "keeps non-default port"
                 ("http://example.com:8080/", norm "HTTP://Example.COM:8080/")
      val () = checkString "https default port dropped"
                 ("https://example.com/", norm "HTTPS://Example.COM:443/")
      val () = checkString "percent in path decoded"
                 ("http://h/~x", norm "http://h/%7ex")

      val () = checkString "host escapes upper-cased" ("http://a%2Fb/", norm "http://A%2fB/")
      val () = checkString "host unreserved escapes decoded" ("http://h~/", norm "http://h%7e/")
      val () = checkString "decoded host letters lower-cased" ("http://ab/", norm "http://%41B:80/")
      val () = checkString "malformed host escape kept" ("http://a%zz/", norm "http://A%zZ/")
      val () = checkString "userinfo case kept" ("http://Me%2F@h/", norm "http://Me%2f@H/")

      val () = checkString "relative ../ kept" ("../g", norm "../g")
      val () = checkString "relative climb past start" ("../b", norm "a/../../b")
      val () = checkString "relative inner dots removed" ("a/c?q#f", norm "./a/./b/../c?q#f")
      val () = checkString "relative stays relative before empty segment" (".//b", norm "a/..//b")
      val () = checkString "relative directory" ("./", norm "a/..")
      val () = checkString "relative dot" ("./", norm ".")
      val () = checkString "relative dot-dot" ("../", norm "..")
      val () = checkString "relative colon segment" ("./a:b", norm "./a:b")
      val () = checkString "empty path unchanged" ("?q", norm "?q")
      val () = checkString "absolute path still clamped" ("/g", norm "/../g")
      (* Normalizing a reference must not change what it resolves to. *)
      val segs = ["", ".", "..", "a", "b:c"]
      val refPaths =
        List.concat (List.map (fn x => List.concat (List.map (fn y => List.concat
          (List.map (fn z => [x ^ "/" ^ y ^ "/" ^ z, y ^ "/" ^ z, z]) segs)) segs)) segs)
      val () = checkBool "normalize preserves resolution"
        (true,
         List.all (fn b => List.all (fn r =>
             Uri.resolveStr b (norm r) = Uri.resolveStr b r) refPaths)
           ["http://h/x/y/z", "http://h/x/", "http://h"])

      val () = section "toString keeps components apart"
      fun reparses u = Uri.toString (Uri.parse (Uri.toString u)) = Uri.toString u
      val () = checkString "rootless path after authority"
                 ("http://h/new", Uri.toString (Uri.withPath (Uri.parse "http://h/p") "new"))
      val () = checkString "empty path after authority"
                 ("http://h", Uri.toString (Uri.withPath (Uri.parse "http://h/p") ""))
      val slashes = Uri.resolve (Uri.parse "foo:/a") (Uri.parse "..//b")
      val () = checkString "path starting with // and no authority"
                 ("foo:/.//b", Uri.toString slashes)
      val () = checkBool "which reads back without an authority"
                 (true, #authority (Uri.parse (Uri.toString slashes)) = NONE)
      val () = checkString "relative path that looks like a scheme"
                 ("./a:b", Uri.toString (Uri.withPath (Uri.parse "x") "a:b"))
      val () = checkString "colon that cannot end a scheme"
                 ("1a:b", Uri.toString (Uri.withPath (Uri.parse "x") "1a:b"))
      val () = checkString "colon after a scheme"
                 ("s:a:b", Uri.toString (Uri.withPath (Uri.parse "s:x") "a:b"))
      val () = checkBool "all shapes round-trip"
        (true,
         List.all (fn sch => List.all (fn au => List.all (fn p =>
             let val u = {scheme = sch, authority = au, path = p, query = NONE, fragment = NONE}
                 val u' = Uri.parse (Uri.toString u)
             in reparses u andalso #scheme u' = sch andalso #authority u' = au end)
             ("" :: "a" :: "/a" :: "//a" :: "a:b" :: refPaths))
           [NONE, SOME "h"]) [NONE, SOME "s"])

      val () = section "component setters"
      val u2 = Uri.parse "http://h/p?q=1#frag"
      val () = checkString "withoutFragment drops #frag" ("http://h/p?q=1", Uri.toString (Uri.withoutFragment u2))
      val () = checkString "withoutQuery drops ?q" ("http://h/p#frag", Uri.toString (Uri.withoutQuery u2))
      val () = checkString "withPath" ("http://h/new?q=1#frag", Uri.toString (Uri.withPath u2 "/new"))
      val () = checkString "withQuery" ("http://h/p?z=9#frag", Uri.toString (Uri.withQuery u2 "z=9"))
      val () = checkString "withFragment" ("http://h/p?q=1#top", Uri.toString (Uri.withFragment u2 "top"))

      val () = section "relativize (inverse of resolve)"
      val rb = Uri.parse "http://a/b/"
      val rt = Uri.parse "http://a/b/c/d"
      val () = checkString "relative path" ("c/d", Uri.toString (Uri.relativize rb rt))
      val () = checkBool "round-trips through resolve"
                 (true, Uri.toString (Uri.resolve rb (Uri.relativize rb rt)) = Uri.toString rt)
      val () = checkBool "different authority -> target unchanged"
                 (true, Uri.relativize rb (Uri.parse "http://z/x") = Uri.parse "http://z/x")

      fun relStr b t = Uri.toString (Uri.relativize (Uri.parse b) (Uri.parse t))
      fun relOk (b, t) = Uri.resolveStr b (relStr b t) = t
      val () = checkString "sibling with a common prefix" ("bc", relStr "http://a/b" "http://a/bc")
      val () = checkString "below a non-directory base" ("b/c", relStr "http://a/b" "http://a/b/c")
      val () = checkString "same path, base query dropped" ("b", relStr "http://a/b?q" "http://a/b")
      val () = checkString "same directory, base query dropped" ("./", relStr "http://a/b/?q" "http://a/b/")
      val () = checkString "same path, new query" ("?r#f", relStr "http://a/b?q" "http://a/b?r#f")
      val () = checkString "same URI" ("", relStr "http://a/b" "http://a/b")
      val () = checkString "empty segment" (".//c", relStr "http://a/b/" "http://a/b//c")
      val () = checkString "colon in first segment" ("./x:y", relStr "http://a/b/" "http://a/b/x:y")
      val () = checkString "base without a path" ("/c", relStr "http://a" "http://a/c")
      val () = checkString "no relative form -> target" ("http://a", relStr "http://a?q" "http://a")
      val () = checkString "path not under base -> target"
                 ("http://a/c", relStr "http://a/b" "http://a/c")
      val () =
        let
          val paths = ["", "/", "/b", "/b/", "/bc", "/b/c", "/b/c/", "/b//", "/b//c", "//", "//b",
                       "/b/x:y", "/b/x:y/z", "/:"]
          val uris = List.concat (List.map (fn p => ["http://a" ^ p, "http://a" ^ p ^ "?q"]) paths)
        in
          checkBool "resolve base (relativize base target) = target"
            (true, List.all (fn b => List.all (fn t => relOk (b, t)) (uris @ ["foo:x", "http://z/b"]))
                     uris)
        end
      val () = checkBool "and for URIs without an authority"
        (true, List.all relOk [("foo:a/b", "foo:a/bc"), ("foo:a?q", "foo:a"), ("foo:?q", "foo:"),
                               ("foo:", "foo:b:c"), ("foo:/a", "foo:/a/b")])

      val () = section "sml-check properties"

      (* Arbitrary-byte generator: percent-encoding operates on raw bytes,
         not text, so we exercise the full 0..255 range. *)
      val genByte = Check.charRange (Char.chr 0, Char.chr 255)
      val genBytesStr = Check.stringOf genByte

      (* prop: Percent.decode (Percent.encode s) = s for arbitrary bytes. *)
      val () =
        Harness.check "prop: Percent.decode (Percent.encode s) = s"
          (case Check.quickCheck
                  (Check.forAll genBytesStr (fn s => s)
                     (fn s => Percent.decode (Percent.encode s) = s)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: Percent.decodeForm (Percent.encodeForm s) = s for arbitrary
         bytes (space <-> '+' handling doesn't disturb the round trip). *)
      val () =
        Harness.check "prop: Percent.decodeForm (Percent.encodeForm s) = s"
          (case Check.quickCheck
                  (Check.forAll genBytesStr (fn s => s)
                     (fn s => Percent.decodeForm (Percent.encodeForm s) = s)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: Query.parse (Query.build pairs) = pairs for generated
         key/value pairs drawn from the full non-NUL byte range (form
         encoding must escape anything that would otherwise be ambiguous,
         e.g. '&', '=', '+', '%'). *)
      val genQueryByte = Check.charRange (Char.chr 1, Char.chr 255)
      val genQueryStr = Check.stringOf genQueryByte
      val genQueryPairs = Check.listOf (Check.tuple2 (genQueryStr, genQueryStr))
      fun showPairs ps =
        "[" ^ String.concatWith "," (List.map (fn (k, v) => k ^ "=" ^ v) ps) ^ "]"
      val () =
        Harness.check "prop: Query.parse (Query.build pairs) = pairs"
          (case Check.quickCheck
                  (Check.forAll genQueryPairs showPairs
                     (fn ps => Query.parse (Query.build ps) = ps)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prop: for a generated well-formed URI string (safe alnum
         scheme/authority/path/query/fragment, needing no percent-encoding),
         toString o parse is the identity -- generalizing the fixed
         "roundtrips" vectors above to random shapes. *)
      val genAlnumChar = Check.oneof [Check.charRange (#"a", #"z"), Check.charRange (#"0", #"9")]
      val genAlnum = Check.nonEmptyListOf genAlnumChar
      fun implodeGen g = Check.map String.implode g
      val genScheme = implodeGen (Check.nonEmptyListOf (Check.charRange (#"a", #"z")))
      val genAuthority = implodeGen genAlnum
      val genSeg = implodeGen genAlnum
      val genPath = Check.map (fn segs => "/" ^ String.concatWith "/" segs) (Check.listOf genSeg)
      val genQueryOpt =
        Check.option
          (Check.map
             (fn kvs => String.concatWith "&" (List.map (fn (k, v) => k ^ "=" ^ v) kvs))
             (Check.listOf (Check.tuple2 (genSeg, genSeg))))
      val genFragOpt = Check.option genSeg
      val genUriStr =
        Check.bind genScheme (fn sch =>
        Check.bind genAuthority (fn auth =>
        Check.bind genPath (fn path =>
        Check.bind genQueryOpt (fn q =>
        Check.map
          (fn f =>
             sch ^ "://" ^ auth ^ path
             ^ (case q of NONE => "" | SOME qs => "?" ^ qs)
             ^ (case f of NONE => "" | SOME fs => "#" ^ fs))
          genFragOpt))))
      val () =
        Harness.check "prop: Uri.toString (Uri.parse s) = s for safe URI strings"
          (case Check.quickCheck
                  (Check.forAll genUriStr (fn s => s)
                     (fn s => Uri.toString (Uri.parse s) = s)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* ------------------------------------------------------------------
         Helpers for the sections below. *)
      val P = Uri.parse
      val S = Uri.toString
      fun prop name p =
        Harness.check name
          (case Check.quickCheck p of Check.Passed _ => true | Check.Failed _ => false)
      fun optStr NONE = "NONE"
        | optStr (SOME s) = "SOME \"" ^ s ^ "\""
      fun checkOpt name (expected, actual) = checkString name (optStr expected, optStr actual)
      fun optInt NONE = "NONE"
        | optInt (SOME n) = "SOME " ^ Int.toString n
      fun checkOptInt name (expected, actual) = checkString name (optInt expected, optInt actual)
      fun errStr NONE = "valid"
        | errStr (SOME e) = Uri.errorToString e
      fun checkErr name (expected, s) = checkString name (errStr expected, errStr (Uri.validate s))

      val () = section "reference resolution: all of RFC 3986 5.4.1 (normal)"
      val () =
        List.app (fn (r, want) => checkString ("\"" ^ r ^ "\"") (want, res r))
          [ ("g:h", "g:h"), ("g", "http://a/b/c/g"), ("./g", "http://a/b/c/g")
          , ("g/", "http://a/b/c/g/"), ("/g", "http://a/g"), ("//g", "http://g")
          , ("?y", "http://a/b/c/d;p?y"), ("g?y", "http://a/b/c/g?y")
          , ("#s", "http://a/b/c/d;p?q#s"), ("g#s", "http://a/b/c/g#s")
          , ("g?y#s", "http://a/b/c/g?y#s"), (";x", "http://a/b/c/;x")
          , ("g;x", "http://a/b/c/g;x"), ("g;x?y#s", "http://a/b/c/g;x?y#s")
          , ("", "http://a/b/c/d;p?q"), (".", "http://a/b/c/"), ("./", "http://a/b/c/")
          , ("..", "http://a/b/"), ("../", "http://a/b/"), ("../g", "http://a/b/g")
          , ("../..", "http://a/"), ("../../", "http://a/"), ("../../g", "http://a/g") ]

      val () = section "reference resolution: all of RFC 3986 5.4.2 (abnormal)"
      val abnormal =
          [ ("../../../g", "http://a/g"), ("../../../../g", "http://a/g")
          , ("/./g", "http://a/g"), ("/../g", "http://a/g")
          , ("g.", "http://a/b/c/g."), (".g", "http://a/b/c/.g")
          , ("g..", "http://a/b/c/g.."), ("..g", "http://a/b/c/..g")
          , ("./../g", "http://a/b/g"), ("./g/.", "http://a/b/c/g/")
          , ("g/./h", "http://a/b/c/g/h"), ("g/../h", "http://a/b/c/h")
          , ("g;x=1/./y", "http://a/b/c/g;x=1/y"), ("g;x=1/../y", "http://a/b/c/y")
          , ("g?y/./x", "http://a/b/c/g?y/./x"), ("g?y/../x", "http://a/b/c/g?y/../x")
          , ("g#s/./x", "http://a/b/c/g#s/./x"), ("g#s/../x", "http://a/b/c/g#s/../x")
          , ("http:g", "http:g") ]
      val () = List.app (fn (r, want) => checkString ("\"" ^ r ^ "\"") (want, res r)) abnormal
      (* The record-level `resolve` agrees with the string convenience. *)
      val () = checkBool "resolve agrees with resolveStr"
        (true, List.all (fn (r, want) => S (Uri.resolve (P base) (P r)) = want) abnormal)

      val () = section "parse edge vectors"
      fun comps s =
        let val {scheme, authority, path, query, fragment} = P s in
          String.concatWith " | " [optStr scheme, optStr authority, "\"" ^ path ^ "\"",
                                   optStr query, optStr fragment]
        end
      val () = checkString "empty authority"
                 ("SOME \"file\" | SOME \"\" | \"/etc\" | NONE | NONE", comps "file:///etc")
      val () = checkString "IPv6 literal with port"
                 ("SOME \"http\" | SOME \"[::1]:8080\" | \"/x\" | NONE | NONE", comps "http://[::1]:8080/x")
      val () = checkString "? inside a fragment"
                 ("SOME \"http\" | SOME \"h\" | \"/p\" | NONE | SOME \"a?b\"", comps "http://h/p#a?b")
      val () = checkString "foo: has a scheme and an empty path"
                 ("SOME \"foo\" | NONE | \"\" | NONE | NONE", comps "foo:")
      val () = checkString "foo is a path"
                 ("NONE | NONE | \"foo\" | NONE | NONE", comps "foo")
      val () = checkString "scheme-like first segment is a path"
                 ("NONE | NONE | \"1a:b\" | NONE | NONE", comps "1a:b")
      val () = checkString "only the first colon ends the scheme"
                 ("SOME \"a\" | NONE | \"b:c\" | NONE | NONE", comps "a:b:c")
      val () = checkString "authority then query"
                 ("SOME \"http\" | SOME \"h\" | \"\" | SOME \"q\" | NONE", comps "http://h?q")
      val () = checkString "network-path reference"
                 ("NONE | SOME \"h\" | \"\" | NONE | NONE", comps "//h")
      val () = checkString "empty query and fragment are present"
                 ("NONE | NONE | \"\" | SOME \"\" | SOME \"\"", comps "?#")
      val () = checkString "empty string"
                 ("NONE | NONE | \"\" | NONE | NONE", comps "")
      val () = checkString "RFC 3986 section 3 example"
                 ("SOME \"foo\" | SOME \"example.com:8042\" | \"/over/there\" | SOME \"name=ferret\" | SOME \"nose\"",
                  comps "foo://example.com:8042/over/there?name=ferret#nose")
      val () = checkString "RFC 3986 section 3 urn example"
                 ("SOME \"urn\" | NONE | \"example:animal:ferret:nose\" | NONE | NONE",
                  comps "urn:example:animal:ferret:nose")

      val () = section "remove_dot_segments on relative input"
      val () = checkString "RFC 3986 5.2.4 second example" ("mid/6", Uri.removeDotSegments "mid/content=5/../6")
      val () = checkString "empty" ("", Uri.removeDotSegments "")
      val () = checkString "lone dot" ("", Uri.removeDotSegments ".")
      val () = checkString "lone dot-dot" ("", Uri.removeDotSegments "..")
      val () = checkString "leading ../ dropped" ("a", Uri.removeDotSegments "../a")
      val () = checkString "leading ./ dropped" ("a", Uri.removeDotSegments "./a")
      val () = checkString "inner dot" ("a/b", Uri.removeDotSegments "a/./b")
      val () = checkString "inner dot-dot" ("a/c", Uri.removeDotSegments "a/b/../c")
      val () = checkString "dots inside names kept" ("/a./.b/..c/d..", Uri.removeDotSegments "/a./.b/..c/d..")

      val () = section "normalization equivalence (RFC 3986 6.2.2, 6.2.3)"
      val () = checkString "6.2.2 example, first form"
                 ("example://a/b/c/%7Bfoo%7D", norm "example://a/b/c/%7Bfoo%7D")
      val () = checkString "6.2.2 example, second form"
                 ("example://a/b/c/%7Bfoo%7D", norm "eXAMPLE://a/./b/../b/%63/%7bfoo%7d")
      val () = checkString "6.2.2.1 case" ("http://www.example.com/", norm "HTTP://www.EXAMPLE.com/")
      val () = checkString "normalize leaves the empty path alone" ("http://example.com", norm "http://example.com")
      fun normS s = S (Uri.normalizeScheme (P s))
      val () =
        List.app (fn s => checkString ("6.2.3: " ^ s) ("http://example.com/", normS s))
          [ "http://example.com", "http://example.com/", "http://example.com:/"
          , "http://example.com:80/" ]
      val () = checkString "leading zeros, then default port" ("http://example.com/", normS "HTTP://Example.com:080")
      val () = checkString "https 0443" ("https://h/x", normS "https://h:0443/x")
      val () = checkString "zeros stripped, port kept" ("http://h:8080/", normS "http://h:0008080/")
      val () = checkString "port zero stays one digit" ("http://h:0/", normS "http://h:000/")
      val () = checkString "ftp" ("ftp://h/", normS "ftp://h")
      val () = checkString "ws" ("ws://h/", normS "ws://h:80")
      val () = checkString "wss with query" ("wss://h/?q", normS "wss://h:443?q")
      val () = checkString "IPv6 host" ("http://[::1]/", normS "http://[::1]:0080")
      val () = checkString "other scheme: no slash added" ("foo://h", normS "foo://h")
      val () = checkString "other scheme: zeros still stripped" ("foo://h:7", normS "foo://h:007")
      val () = checkString "no authority: no slash added" ("http:", normS "http:")
      val () = checkString "no scheme: no slash added" ("//h", normS "//h")
      val () = checkString "non-numeric port untouched" ("http://h:08a/", normS "http://h:08a")
      val () = checkString "mailto untouched" ("mailto:A@B", normS "mailto:A@B")
      val () = checkString "relative reference keeps .." ("../a", normS "../a")
      val () = checkString "userinfo kept" ("http://U@h/", normS "http://U@H:80")

      val () = section "equal / compare / equivalent"
      fun equiv (a, b) = Uri.equivalent (P a, P b)
      val () = checkBool "6.2.2 pair equivalent"
                 (true, equiv ("example://a/b/c/%7Bfoo%7D", "eXAMPLE://a/./b/../b/%63/%7bfoo%7d"))
      val () = checkBool "empty path and default port" (true, equiv ("HTTP://Example.com:80", "http://example.com/"))
      val () = checkBool "reflexive" (true, equiv ("http://h/p?q#f", "http://h/p?q#f"))
      val () = checkBool "path case matters" (false, equiv ("http://h/a", "http://h/A"))
      val () = checkBool "scheme matters" (false, equiv ("http://h/", "https://h/"))
      val () = checkBool "empty query is not absent query" (false, equiv ("http://h/?", "http://h/"))
      val () = checkBool "fragment matters" (false, equiv ("http://h/#a", "http://h/"))
      val () = checkBool "reserved escape is not its character" (false, equiv ("http://h/a%2Fb", "http://h/a/b"))
      val () = checkBool "equal: same" (true, Uri.equal (P "http://h/p?q#f", P "http://h/p?q#f"))
      val () = checkBool "equal: is not equivalence" (false, Uri.equal (P "HTTP://h/", P "http://h/"))
      val () = checkBool "equal: absent vs empty query" (false, Uri.equal (P "http://h/?", P "http://h/"))
      fun ordStr LESS = "LESS" | ordStr EQUAL = "EQUAL" | ordStr GREATER = "GREATER"
      fun cmp (a, b) = ordStr (Uri.compare (P a, P b))
      val () = checkString "compare: same" ("EQUAL", cmp ("http://h/p?q#f", "http://h/p?q#f"))
      val () = checkString "compare: scheme first" ("LESS", cmp ("a://z/z", "b://a/a"))
      val () = checkString "compare: no scheme before a scheme" ("LESS", cmp ("x", "a:x"))
      val () = checkString "compare: authority" ("GREATER", cmp ("http://b/", "http://a/z"))
      val () = checkString "compare: no authority before empty authority" ("LESS", cmp ("s:/p", "s:///p"))
      val () = checkString "compare: path" ("LESS", cmp ("http://h/a", "http://h/b"))
      val () = checkString "compare: prefix path is smaller" ("LESS", cmp ("http://h/a", "http://h/a/"))
      val () = checkString "compare: absent query before empty" ("LESS", cmp ("http://h/a", "http://h/a?"))
      val () = checkString "compare: query" ("GREATER", cmp ("http://h/a?b", "http://h/a?a"))
      val () = checkString "compare: fragment" ("LESS", cmp ("http://h/a?b", "http://h/a?b#"))
      val () = checkString "compare: bytewise, upper before lower" ("LESS", cmp ("/B", "/a"))
      val cmpCorpus =
        List.map P ["", "a", "b", "/a", "a:", "a:b", "//h", "//h/", "s://h/p", "s://h/p?", "s://h/p?q",
                    "s://h/p#", "s://h/p?q#f", "s://H/p", "t:", "?", "#", "?#"]
      fun flip LESS = GREATER | flip GREATER = LESS | flip EQUAL = EQUAL
      val () = checkBool "compare is antisymmetric and EQUAL exactly when equal"
        (true, List.all (fn a => List.all (fn b =>
                 Uri.compare (a, b) = flip (Uri.compare (b, a))
                 andalso (Uri.compare (a, b) = EQUAL) = Uri.equal (a, b)) cmpCorpus) cmpCorpus)
      val () = checkBool "compare is transitive"
        (true, List.all (fn a => List.all (fn b => List.all (fn c =>
                 not (Uri.compare (a, b) = LESS andalso Uri.compare (b, c) = LESS)
                 orelse Uri.compare (a, c) = LESS) cmpCorpus) cmpCorpus) cmpCorpus)
      val () = checkBool "isAbsolute: scheme" (true, Uri.isAbsolute (P "http://h"))
      val () = checkBool "isAbsolute: scheme with fragment" (true, Uri.isAbsolute (P "a:b#f"))
      val () = checkBool "isAbsolute: network-path reference" (false, Uri.isAbsolute (P "//h"))
      val () = checkBool "isAbsolute: empty" (false, Uri.isAbsolute (P ""))
      val () = checkBool "isRelativeRef: path" (true, Uri.isRelativeRef (P "../g"))
      val () = checkBool "isRelativeRef: scheme" (false, Uri.isRelativeRef (P "mailto:x"))
      val () = checkBool "hasAuthority: yes" (true, Uri.hasAuthority (P "//h"))
      val () = checkBool "hasAuthority: empty authority" (true, Uri.hasAuthority (P "file:///x"))
      val () = checkBool "hasAuthority: mailto" (false, Uri.hasAuthority (P "mailto:x@y"))
      val () = checkBool "hasAuthority: empty" (false, Uri.hasAuthority (P ""))

      val () = section "percent: per-component encoders"
      val () = checkString "encodeWith nothing kept" ("%61%25%20", Percent.encodeWith (fn _ => false) "a% ")
      val () = checkString "encodeWith everything kept" ("a b%/", Percent.encodeWith (fn _ => true) "a b%/")
      val () = checkString "encodeWith custom set" ("a%2Db", Percent.encodeWith Char.isAlpha "a-b")
      val () = checkString "encodeWith empty" ("", Percent.encodeWith (fn _ => false) "")
      val () = checkString "encodeWith bytes 0 and 255" ("%00%FF", Percent.encodeWith (fn _ => false) "\000\255")
      val subDelims = "!$&'()*+,;="
      val () = checkString "segment: slash, space, ?, # escaped" ("a%2Fb%20c%3F%23", Percent.encodePathSegment "a/b c?#")
      val () = checkString "segment: sub-delims : @ kept" (subDelims ^ ":@", Percent.encodePathSegment (subDelims ^ ":@"))
      val () = checkString "segment: percent escaped" ("100%25", Percent.encodePathSegment "100%")
      val () = checkString "segment: high bytes" ("caf%C3%A9", Percent.encodePathSegment "caf\195\169")
      val () = checkString "path: slashes kept" ("/a%20b/c%3Fd%23e", Percent.encodePath "/a b/c?d#e")
      val () = checkString "path: empty" ("", Percent.encodePath "")
      val () = checkString "query: / ? & = + kept" ("a=1&b=x%20y/?+%23%25", Percent.encodeQuery "a=1&b=x y/?+#%")
      val () = checkString "fragment: / ? kept, # escaped" ("sec%201/?%23", Percent.encodeFragment "sec 1/?#")
      val () = checkString "userinfo: colon kept, @ and / escaped" ("user:p%40ss%2Fw", Percent.encodeUserinfo "user:p@ss/w")
      val () = checkString "brackets escaped everywhere" ("%5B%5D|%5B%5D|%5B%5D",
                 Percent.encodePath "[]" ^ "|" ^ Percent.encodeQuery "[]" ^ "|" ^ Percent.encodeUserinfo "[]")
      val () = checkString "encodeFormStrict: * kept, ~ escaped" ("a+b*%7E-._", Percent.encodeFormStrict "a b*~-._")
      val () = checkString "encodeForm unchanged: * escaped, ~ kept" ("a+b%2A~-._", Percent.encodeForm "a b*~-._")
      val () = checkString "encodeFormStrict: reserved" ("%26%3D%2B%25%2F", Percent.encodeFormStrict "&=+%/")
      val () = checkString "encodeFormStrict: empty" ("", Percent.encodeFormStrict "")

      val () = section "percent: isValid / decodeOpt"
      val () = checkBool "isValid: empty" (true, Percent.isValid "")
      val () = checkBool "isValid: no escapes" (true, Percent.isValid "abc/+ ")
      val () = checkBool "isValid: escapes of both cases" (true, Percent.isValid "%41%aF%Fa")
      val () = checkBool "isValid: non-hex" (false, Percent.isValid "%zz")
      val () = checkBool "isValid: second digit non-hex" (false, Percent.isValid "%4g")
      val () = checkBool "isValid: lone percent" (false, Percent.isValid "%")
      val () = checkBool "isValid: short at end" (false, Percent.isValid "a%4")
      val () = checkBool "isValid: percent before an escape" (false, Percent.isValid "%%41")
      val () = checkBool "isValid: trailing percent" (false, Percent.isValid "%41%")
      val () = checkBool "isValid: escaped percent" (true, Percent.isValid "%25zz")
      val () = checkOpt "decodeOpt: escapes" (SOME "A/", Percent.decodeOpt "%41%2f")
      val () = checkOpt "decodeOpt: empty" (SOME "", Percent.decodeOpt "")
      val () = checkOpt "decodeOpt: plus is literal" (SOME "a+b", Percent.decodeOpt "a+b")
      val () = checkOpt "decodeOpt: NUL byte" (SOME "\000", Percent.decodeOpt "%00")
      val () = checkOpt "decodeOpt: non-hex" (NONE, Percent.decodeOpt "%zz")
      val () = checkOpt "decodeOpt: lone percent" (NONE, Percent.decodeOpt "50%")
      val () = checkOpt "decodeOpt: short" (NONE, Percent.decodeOpt "%4")
      val () = checkString "decode stays lenient" ("%zz", Percent.decode "%zz")

      val () = section "query: parseRaw / member / add / set / remove"
      fun rawStr ps =
        String.concatWith "," (List.map (fn (k, v) => k ^ ":" ^ optStr v) ps)
      fun pairStr ps = String.concatWith "," (List.map (fn (k, v) => k ^ "=" ^ v) ps)
      val () = checkString "parseRaw: bare key vs empty value"
                 ("a:NONE,b:SOME \"\",c:SOME \"1\"", rawStr (Query.parseRaw "a&b=&c=1"))
      val () = checkString "parseRaw: empty" ("", rawStr (Query.parseRaw ""))
      val () = checkString "parseRaw: empty fields skipped" ("a:NONE", rawStr (Query.parseRaw "&&a&"))
      val () = checkString "parseRaw: lone =" (":SOME \"\"", rawStr (Query.parseRaw "="))
      val () = checkString "parseRaw: = inside the value" ("a:SOME \"b=c\"", rawStr (Query.parseRaw "a=b=c"))
      val () = checkString "parseRaw: decodes key and value" ("a b:SOME \"/\"", rawStr (Query.parseRaw "a+b=%2F"))
      val () = checkString "parseRaw: undecodable escape kept" ("a:SOME \"%zz\"", rawStr (Query.parseRaw "a=%zz"))
      val () = checkString "parse: = inside the value" ("a=b=c", pairStr (Query.parse "a=b=c"))
      val () = checkString "parse: undecodable escapes kept" ("k=%zz,%=1,x=%4", pairStr (Query.parse "k=%zz&%=1&x=%4"))
      val () = checkString "parse: both collapse to empty" ("a=,a=", pairStr (Query.parse "a&a="))
      val q3 = [("a","1"),("b","2"),("a","3")]
      val () = checkBool "member: present" (true, Query.member q3 "a")
      val () = checkBool "member: absent" (false, Query.member q3 "z")
      val () = checkBool "member: empty query" (false, Query.member [] "a")
      val () = checkBool "member: empty key" (true, Query.member [("", "x")] "")
      val () = checkString "add: appends, keeps duplicates" ("a=1,b=2,a=3,a=9", pairStr (Query.add q3 ("a","9")))
      val () = checkString "add: to empty" ("k=v", pairStr (Query.add [] ("k","v")))
      val () = checkString "set: first takes the value, rest dropped" ("a=9,b=2", pairStr (Query.set q3 ("a","9")))
      val () = checkString "set: keeps position" ("a=1,b=7,a=3", pairStr (Query.set q3 ("b","7")))
      val () = checkString "set: absent key appended" ("a=1,b=2,a=3,z=0", pairStr (Query.set q3 ("z","0")))
      val () = checkString "set: on empty" ("k=v", pairStr (Query.set [] ("k","v")))
      val () = checkString "remove: all occurrences" ("b=2", pairStr (Query.remove q3 "a"))
      val () = checkString "remove: absent key" ("a=1,b=2,a=3", pairStr (Query.remove q3 "z"))
      val () = checkString "remove: from empty" ("", pairStr (Query.remove [] "a"))

      val () = section "authority"
      fun authStr a =
        let val {userinfo, host, port} = Uri.splitAuthority a
        in optStr userinfo ^ " | \"" ^ host ^ "\" | " ^ optStr port end
      val () = checkString "split: all three" ("SOME \"user:pw\" | \"host\" | SOME \"8080\"", authStr "user:pw@host:8080")
      val () = checkString "split: host only" ("NONE | \"host\" | NONE", authStr "host")
      val () = checkString "split: empty" ("NONE | \"\" | NONE", authStr "")
      val () = checkString "split: empty port" ("NONE | \"host\" | SOME \"\"", authStr "host:")
      val () = checkString "split: empty userinfo" ("SOME \"\" | \"h\" | NONE", authStr "@h")
      val () = checkString "split: IPv6 with port" ("NONE | \"[::1]\" | SOME \"80\"", authStr "[::1]:80")
      val () = checkString "split: IPv6 without port" ("NONE | \"[2001:db8::7]\" | NONE", authStr "[2001:db8::7]")
      val () = checkString "split: userinfo and IPv6" ("SOME \"u\" | \"[::1]\" | SOME \"\"", authStr "u@[::1]:")
      val () = checkString "split: userinfo ends at the first @" ("SOME \"a\" | \"b@c\" | SOME \"1\"", authStr "a@b@c:1")
      val () = checkString "split: port starts at the first colon" ("NONE | \"h\" | SOME \"1:2\"", authStr "h:1:2")
      val () = checkString "split: unclosed bracket" ("NONE | \"[::1\" | NONE", authStr "[::1")
      val () = checkString "split: text after the bracket stays in the host" ("NONE | \"[::1]x:1\" | NONE", authStr "[::1]x:1")
      val () = checkString "authorityToString" ("u@h:1",
                 Uri.authorityToString {userinfo = SOME "u", host = "h", port = SOME "1"})
      val () = checkString "authorityToString: host only" ("h",
                 Uri.authorityToString {userinfo = NONE, host = "h", port = NONE})
      val () = checkBool "authority: none" (true, Uri.authority (P "mailto:a@b") = NONE)
      val () = checkBool "authority: split"
                 (true, Uri.authority (P "http://u@h:1/p") = SOME {userinfo = SOME "u", host = "h", port = SOME "1"})
      val () = checkOpt "host: reg-name, raw" (SOME "Example.COM", Uri.host (P "http://Example.COM/"))
      val () = checkOpt "host: brackets stripped" (SOME "2001:db8::7", Uri.host (P "ldap://[2001:db8::7]/c=GB?objectClass?one"))
      val () = checkOpt "host: brackets stripped before a port" (SOME "::1", Uri.host (P "http://[::1]:8080/"))
      val () = checkOpt "host: without userinfo and port" (SOME "h", Uri.host (P "http://u:p@h:81/"))
      val () = checkOpt "host: empty authority" (SOME "", Uri.host (P "file:///etc"))
      val () = checkOpt "host: no authority" (NONE, Uri.host (P "mailto:a@b"))
      val () = checkOpt "host: unclosed bracket left alone" (SOME "[::1", Uri.host (P "http://[::1/"))
      val () = checkOpt "userinfo: present" (SOME "u:p", Uri.userinfo (P "http://u:p@h"))
      val () = checkOpt "userinfo: absent" (NONE, Uri.userinfo (P "http://h"))
      val () = checkOpt "userinfo: empty" (SOME "", Uri.userinfo (P "http://@h"))
      val () = checkOpt "userinfo: no authority" (NONE, Uri.userinfo (P "mailto:a@b"))
      val () = checkOptInt "port: number" (SOME 8080, Uri.port (P "http://h:8080/"))
      val () = checkOptInt "port: absent" (NONE, Uri.port (P "http://h/"))
      val () = checkOptInt "port: empty" (NONE, Uri.port (P "http://h:/"))
      val () = checkOptInt "port: zero" (SOME 0, Uri.port (P "http://h:0"))
      val () = checkOptInt "port: leading zeros" (SOME 80, Uri.port (P "http://h:00080"))
      val () = checkOptInt "port: 65535" (SOME 65535, Uri.port (P "http://h:65535"))
      val () = checkOptInt "port: 65536 is out of range" (NONE, Uri.port (P "http://h:65536"))
      val () = checkOptInt "port: past 32-bit int" (NONE, Uri.port (P "http://h:4294967376"))
      val () = checkOptInt "port: 40 digits" (NONE, Uri.port (P "http://h:9999999999999999999999999999999999999999"))
      val () = checkOptInt "port: many zeros then digits" (SOME 443, Uri.port (P "http://h:0000000000000000000000000443"))
      val () = checkOptInt "port: letters" (NONE, Uri.port (P "http://h:8a"))
      val () = checkOptInt "port: sign" (NONE, Uri.port (P "http://h:-1"))
      val () = checkOptInt "port: SML negative sign" (NONE, Uri.port (P "http://h:~1"))
      val () = checkOptInt "port: after IPv6" (SOME 8080, Uri.port (P "http://[::1]:8080/"))
      val () = checkOptInt "port: IPv6 colons are not a port" (NONE, Uri.port (P "http://[::1]/"))
      val () = checkOptInt "port: no authority" (NONE, Uri.port (P "mailto:a:1"))
      val () = checkOptInt "effectivePort: http" (SOME 80, Uri.effectivePort (P "http://h/"))
      val () = checkOptInt "effectivePort: https" (SOME 443, Uri.effectivePort (P "https://h"))
      val () = checkOptInt "effectivePort: ftp" (SOME 21, Uri.effectivePort (P "ftp://h"))
      val () = checkOptInt "effectivePort: ws" (SOME 80, Uri.effectivePort (P "ws://h"))
      val () = checkOptInt "effectivePort: wss" (SOME 443, Uri.effectivePort (P "wss://h"))
      val () = checkOptInt "effectivePort: scheme case" (SOME 443, Uri.effectivePort (P "HTTPS://h"))
      val () = checkOptInt "effectivePort: explicit wins" (SOME 8080, Uri.effectivePort (P "http://h:8080"))
      val () = checkOptInt "effectivePort: empty port" (SOME 80, Uri.effectivePort (P "http://h:"))
      val () = checkOptInt "effectivePort: unknown scheme" (NONE, Uri.effectivePort (P "foo://h"))
      val () = checkOptInt "effectivePort: unknown scheme, explicit" (SOME 9, Uri.effectivePort (P "foo://h:9"))
      val () = checkOptInt "effectivePort: no authority" (NONE, Uri.effectivePort (P "http:/p"))
      val () = checkOptInt "effectivePort: no scheme" (NONE, Uri.effectivePort (P "//h"))
      val () = checkOptInt "effectivePort: malformed port" (NONE, Uri.effectivePort (P "http://h:x"))
      val () = checkOptInt "effectivePort: out of range" (NONE, Uri.effectivePort (P "http://h:70000"))

      val () = section "authority setters"
      val () = checkString "withScheme: add" ("https://h/p", S (Uri.withScheme (P "//h/p") "https"))
      val () = checkString "withScheme: replace" ("ftp://h/p?q#f", S (Uri.withScheme (P "http://h/p?q#f") "ftp"))
      val () = checkString "withHost: keeps userinfo and port" ("http://u@new:81/p", S (Uri.withHost (P "http://u@old:81/p") "new"))
      val () = checkString "withHost: IPv6 gets brackets" ("http://[::1]/", S (Uri.withHost (P "http://h/") "::1"))
      val () = checkString "withHost: bracketed stays" ("http://[::1]:8/", S (Uri.withHost (P "http://h:8/") "[::1]"))
      val () = checkString "withHost: replaces an IPv6 host" ("http://h:8/", S (Uri.withHost (P "http://[::1]:8/") "h"))
      val () = checkString "withHost: creates an authority" ("//h/p", S (Uri.withHost (P "/p") "h"))
      val () = checkString "withHost: empty" ("http://:8/", S (Uri.withHost (P "http://h:8/") ""))
      val () = checkString "withUserinfo: add" ("http://me@h:1/", S (Uri.withUserinfo (P "http://h:1/") "me"))
      val () = checkString "withUserinfo: replace" ("http://me@h/", S (Uri.withUserinfo (P "http://you:pw@h/") "me"))
      val () = checkString "withUserinfo: creates an authority" ("//me@/p", S (Uri.withUserinfo (P "/p") "me"))
      val () = checkString "withPort: add" ("http://h:8080/", S (Uri.withPort (P "http://h/") (SOME 8080)))
      val () = checkString "withPort: replace" ("http://u@h:1/", S (Uri.withPort (P "http://u@h:80/") (SOME 1)))
      val () = checkString "withPort: zero" ("http://h:0/", S (Uri.withPort (P "http://h/") (SOME 0)))
      val () = checkString "withPort: remove" ("http://h/", S (Uri.withPort (P "http://h:80/") NONE))
      val () = checkString "withPort: negative removes" ("http://h/", S (Uri.withPort (P "http://h:80/") (SOME ~1)))
      val () = checkString "withPort: IPv6 host kept" ("http://[::1]:9/", S (Uri.withPort (P "http://[::1]:8/") (SOME 9)))
      val () = checkString "withPort: NONE without authority" ("/p", S (Uri.withPort (P "/p") NONE))
      val () = checkString "withPort: creates an authority" ("//:80/p", S (Uri.withPort (P "/p") (SOME 80)))
      val () = checkString "withoutUserinfo: drops credentials"
                 ("https://h:8443/p?q", S (Uri.withoutUserinfo (P "https://user:secret@h:8443/p?q")))
      val () = checkString "withoutUserinfo: nothing to drop" ("https://h/p", S (Uri.withoutUserinfo (P "https://h/p")))
      val () = checkString "withoutUserinfo: no authority" ("mailto:a@b", S (Uri.withoutUserinfo (P "mailto:a@b")))
      val () = checkString "withoutUserinfo: empty userinfo" ("http://h", S (Uri.withoutUserinfo (P "http://@h")))

      val () = section "strict validation: valid"
      val validCorpus =
        [ (* RFC 3986 section 1.1.2 *)
          "ftp://ftp.is.co.za/rfc/rfc1808.txt", "http://www.ietf.org/rfc/rfc2396.txt"
        , "ldap://[2001:db8::7]/c=GB?objectClass?one", "mailto:John.Doe@example.com"
        , "news:comp.infosystems.www.servers.unix", "tel:+1-816-555-1212"
        , "telnet://192.0.2.16:80/", "urn:oasis:names:specification:docbook:dtd:xml:4.1.2"
          (* RFC 3986 section 3 *)
        , "foo://example.com:8042/over/there?name=ferret#nose", "urn:example:animal:ferret:nose"
          (* RFC 3986 section 6.2.2 *)
        , "example://a/b/c/%7Bfoo%7D", "eXAMPLE://a/./b/../b/%63/%7bfoo%7d"
          (* shapes *)
        , "", "#", "?", "/", "a", "//", "http://", "http://h:", "http://h:80", "http://u:p@h"
        , "http://@h", "http://h:000000000000000000000000080/", "a/b:c", "./a:b", "x:a:b", "/a:b"
        , "?a:b", "#a:b", "http://h/p?q?r/#f/?", "http://h/;x=1", "http://h/a@b:c"
        , "http://%41%7e/", "http://a!$&'()*+,;=b/", "http://999.1.1.1/", "http://u!$&'()*+,;=:@h"
        , "a+b-c.d1:x", "http://h/!$&'()*+,;=:@-._~"
          (* IP literals *)
        , "http://[::]", "http://[::1]", "http://[1::]", "http://[1:2:3:4:5:6:7:8]"
        , "http://[1:2:3:4:5:6:1.2.3.4]", "http://[::ffff:192.0.2.1]:80/", "http://[::255.255.255.255]"
        , "http://[1::8]", "http://[1:2:3:4:5:6:7::]", "http://[::2:3:4:5:6:7:8]"
        , "http://[1:2:3:4:5::1.2.3.4]", "http://[ABCD:ef01::0]", "http://[v7.a:b]", "http://[V1F.x]"
        , "http://u@[::1]:8080/p?q#f" ]
      val () = List.app (fn s => checkErr ("valid: " ^ s) (NONE, s)) validCorpus
      val () = checkBool "every RFC 3986 5.4 reference is valid"
        (true, List.all (fn (r, _) => Uri.validate r = NONE) abnormal
               andalso List.all (fn r => Uri.validate r = NONE)
                 ["g:h", "g", "./g", "g/", "/g", "//g", "?y", "g?y", "#s", "g#s", "g?y#s", ";x",
                  "g;x", "g;x?y#s", "", ".", "./", "..", "../", "../g", "../..", "../../", "../../g",
                  base])
      val () = checkBool "parseStrict agrees with parse on valid input"
        (true, List.all (fn s => Uri.parseStrict s = SOME (P s)) validCorpus)
      val () = checkBool "normalizing these valid URIs keeps them valid"
        (true, List.all (fn s => Uri.validate (norm s) = NONE andalso Uri.validate (normS s) = NONE)
                 validCorpus)

      val () = section "strict validation: invalid"
      val E = SOME
      val invalidCorpus =
        [ ("two ports", "http://h:1:2/", Uri.BadPort 10)
        , ("letters in port", "http://h:8a/", Uri.BadPort 10)
        , ("signed port", "http://h:-1/", Uri.BadPort 9)
        , ("port after IPv6", "http://[::1]:8x/", Uri.BadPort 14)
        , ("unclosed bracket", "http://[::1/x", Uri.BadHost 7)
        , ("text after bracket", "http://[::1]x/", Uri.BadHost 12)
        , ("space in host", "http://h ost/", Uri.BadHost 8)
        , ("second @", "http://a@b@c/", Uri.BadHost 10)
        , ("bracket inside reg-name", "http://h[1]/", Uri.BadHost 8)
        , ("empty IP literal", "http://[]/", Uri.BadHost 7)
        , ("three colons", "http://[:::]/", Uri.BadHost 7)
        , ("seven pieces", "http://[1:2:3:4:5:6:7]/", Uri.BadHost 7)
        , ("nine pieces", "http://[1:2:3:4:5:6:7:8:9]/", Uri.BadHost 7)
        , ("two elisions", "http://[1::2::3]/", Uri.BadHost 7)
        , ("five hex digits", "http://[12345::]/", Uri.BadHost 7)
        , ("non-hex piece", "http://[g::]/", Uri.BadHost 7)
        , ("IPv4 not last", "http://[1.2.3.4::]/", Uri.BadHost 7)
        , ("IPv4 octet 256", "http://[::1.2.3.256]/", Uri.BadHost 7)
        , ("IPv4 leading zero", "http://[::01.2.3.4]/", Uri.BadHost 7)
        , ("IPv4 three octets", "http://[::1.2.3]/", Uri.BadHost 7)
        , ("elision with eight pieces", "http://[1:2:3:4:5:6:7::8]/", Uri.BadHost 7)
        , ("elision, six pieces and IPv4", "http://[1:2:3:4:5:6::1.2.3.4]/", Uri.BadHost 7)
        , ("seven pieces and IPv4", "http://[1:2:3:4:5:6:7:1.2.3.4]/", Uri.BadHost 7)
        , ("leading single colon", "http://[:1:2:3:4:5:6:7]/", Uri.BadHost 7)
        , ("trailing single colon", "http://[1:2:3:4:5:6:7:]/", Uri.BadHost 7)
        , ("bare IPv4 in brackets", "http://[1.2.3.4]/", Uri.BadHost 7)
        , ("IPvFuture without version", "http://[v.a]/", Uri.BadHost 7)
        , ("IPvFuture without address", "http://[v1.]/", Uri.BadHost 7)
        , ("IPvFuture non-hex version", "http://[vg.a]/", Uri.BadHost 7)
        , ("IPvFuture without dot", "http://[v1]/", Uri.BadHost 7)
        , ("zone identifier", "http://[fe80::1%25en0]/", Uri.BadHost 7)
        , ("IP literal after userinfo", "http://u@[x]/", Uri.BadHost 9)
        , ("space in userinfo", "http://u ser@h/", Uri.BadUserinfo 8)
        , ("slash-free bracket in userinfo", "http://u[@h/", Uri.BadUserinfo 8)
        , ("space in path", "http://h/a b", Uri.BadPath 10)
        , ("newline in path", "http://h/\n", Uri.BadPath 9)
        , ("NUL in path", "/\000", Uri.BadPath 1)
        , ("high byte in path", "http://h/\233", Uri.BadPath 9)
        , ("bracket in path", "http://h/[", Uri.BadPath 9)
        , ("caret in rootless path", "s:a^", Uri.BadPath 3)
        , ("backslash in relative path", "a\\b", Uri.BadPath 1)
        , ("quote in path", "/\"", Uri.BadPath 1)
        , ("angle bracket in path", "/<", Uri.BadPath 1)
        , ("space in query", "http://h/p?a b", Uri.BadQuery 12)
        , ("bracket in query", "?[", Uri.BadQuery 1)
        , ("second # in fragment", "http://h/p#a#b", Uri.BadFragment 12)
        , ("space in fragment", "#a b", Uri.BadFragment 2)
        , ("non-hex escape in path", "http://h/%zz", Uri.BadEscape 9)
        , ("short escape in path", "http://h/%4", Uri.BadEscape 9)
        , ("lone percent in path", "http://h/%", Uri.BadEscape 9)
        , ("escape cut by the query", "http://h/%2?x", Uri.BadEscape 9)
        , ("escape in query", "http://h/p?%2", Uri.BadEscape 11)
        , ("escape in fragment", "#%", Uri.BadEscape 1)
        , ("escape in host", "http://%zz/", Uri.BadEscape 7)
        , ("escape cut by the @", "http://u%@h", Uri.BadEscape 8)
        , ("digit-led scheme", "1a:b", Uri.BadScheme)
        , ("empty scheme", ":x", Uri.BadScheme)
        , ("space in scheme", "a b:c", Uri.BadScheme)
        , ("underscore in scheme", "a_b://h", Uri.BadScheme)
        , ("first error wins", "http://h /a b?c d", Uri.BadHost 8) ]
      val () = List.app (fn (name, s, e) => checkErr name (E e, s)) invalidCorpus
      val () = checkBool "parseStrict rejects them all"
        (true, List.all (fn (_, s, _) => Uri.parseStrict s = NONE) invalidCorpus)
      val () = checkBool "parse still accepts them all"
        (true, List.all (fn (_, s, _) => S (P s) = s) invalidCorpus)
      val () = checkString "errorToString: scheme" ("invalid scheme", Uri.errorToString Uri.BadScheme)
      val () = checkString "errorToString: userinfo" ("invalid character in userinfo at offset 8", Uri.errorToString (Uri.BadUserinfo 8))
      val () = checkString "errorToString: host" ("invalid host at offset 7", Uri.errorToString (Uri.BadHost 7))
      val () = checkString "errorToString: port" ("invalid character in port at offset 10", Uri.errorToString (Uri.BadPort 10))
      val () = checkString "errorToString: path" ("invalid character in path at offset 0", Uri.errorToString (Uri.BadPath 0))
      val () = checkString "errorToString: query" ("invalid character in query at offset 12", Uri.errorToString (Uri.BadQuery 12))
      val () = checkString "errorToString: fragment" ("invalid character in fragment at offset 2", Uri.errorToString (Uri.BadFragment 2))
      val () = checkString "errorToString: escape" ("malformed percent-escape at offset 9", Uri.errorToString (Uri.BadEscape 9))

      val () = section "path editing"
      fun segs s = Uri.segments (P s)
      val () = checkStringList "segments: decoded" (["a", "b c"], segs "http://h/a/b%20c")
      val () = checkStringList "segments: empty path" ([], segs "http://h")
      val () = checkStringList "segments: root" ([""], segs "http://h/")
      val () = checkStringList "segments: trailing slash" (["a", ""], segs "/a/")
      val () = checkStringList "segments: relative" (["a", "b"], segs "a/b")
      val () = checkStringList "segments: empty segment" (["", "a"], segs "//h//a")
      val () = checkStringList "segments: escaped slash stays inside" (["a/b"], segs "/a%2Fb")
      val () = checkStringList "segments: rootless" (["x@y"], segs "mailto:x@y")
      val () = checkStringList "segments: query ignored" (["p"], segs "/p?a/b#c/d")
      val u3 = P "http://h/old?q#f"
      val () = checkString "withSegments: escapes each" ("http://h/a%20b/c%2Fd/100%25?q#f",
                 S (Uri.withSegments u3 ["a b", "c/d", "100%"]))
      val () = checkString "withSegments: [] empties the path" ("http://h?q#f", S (Uri.withSegments u3 []))
      val () = checkString "withSegments: [\"\"] is the root" ("http://h/?q#f", S (Uri.withSegments u3 [""]))
      val () = checkString "withSegments: trailing empty segment" ("http://h/a/?q#f", S (Uri.withSegments u3 ["a", ""]))
      val () = checkString "withSegments: authority with empty path" ("http://h/a", S (Uri.withSegments (P "http://h") ["a"]))
      val () = checkString "withSegments: absolute stays absolute" ("/a/b", S (Uri.withSegments (P "/x") ["a", "b"]))
      val () = checkString "withSegments: relative stays relative" ("a/b", S (Uri.withSegments (P "x/y") ["a", "b"]))
      val () = checkString "withSegments: colon in a relative first segment" ("./a:b", S (Uri.withSegments (P "x") ["a:b"]))
      val () = checkString "appendSegment: empty path after authority" ("http://h/a", S (Uri.appendSegment (P "http://h") "a"))
      val () = checkString "appendSegment: escapes" ("http://h/a/b%20c", S (Uri.appendSegment (P "http://h/a") "b c"))
      val () = checkString "appendSegment: after a trailing slash" ("http://h/a/b", S (Uri.appendSegment (P "http://h/a/") "b"))
      val () = checkString "appendSegment: keeps query and fragment" ("http://h/a/b?q#f", S (Uri.appendSegment (P "http://h/a?q#f") "b"))
      val () = checkString "appendSegment: empty reference" ("a", S (Uri.appendSegment (P "") "a"))
      val () = checkString "appendSegment: slash inside" ("x/y%2Fz", S (Uri.appendSegment (P "x") "y/z"))
      val () = checkString "appendSegment: empty segment" ("/a/", S (Uri.appendSegment (P "/a") ""))
      fun par s = S (Uri.parent (P s))
      val () = checkString "parent: file" ("http://h/a/", par "http://h/a/b?q#f")
      val () = checkString "parent: directory" ("/a/", par "/a/b/")
      val () = checkString "parent: top level" ("/", par "/a")
      val () = checkString "parent: root" ("/", par "/")
      val () = checkString "parent: empty" ("", par "")
      val () = checkString "parent: empty path after authority" ("http://h", par "http://h")
      val () = checkString "parent: relative, one segment" ("", par "a")
      val () = checkString "parent: relative" ("a/", par "a/b")
      val () = checkString "parent: same as resolving ." (Uri.resolveStr "http://h/a/b/c" ".", par "http://h/a/b/c")
      fun bn s = Uri.basename (P s)
      val () = checkString "basename: file" ("b.txt", bn "/a/b.txt")
      val () = checkString "basename: directory" ("b", bn "/a/b/")
      val () = checkString "basename: root" ("", bn "/")
      val () = checkString "basename: empty" ("", bn "")
      val () = checkString "basename: decoded" ("b c", bn "http://h/a/b%20c?q")
      val () = checkString "basename: single relative segment" ("x", bn "x")
      fun ext s = Uri.extension (P s)
      val () = checkOpt "extension: last one" (SOME "gz", ext "/a/x.tar.gz")
      val () = checkOpt "extension: dot file" (NONE, ext "/.profile")
      val () = checkOpt "extension: trailing dot" (NONE, ext "/x.")
      val () = checkOpt "extension: none" (NONE, ext "/x")
      val () = checkOpt "extension: dot in a directory only" (NONE, ext "/a.b/c")
      val () = checkOpt "extension: escaped" (SOME "txt", ext "/x.%74xt")
      val () = checkOpt "extension: query ignored" (SOME "html", ext "http://h/i.html?v=1.2")
      val () = checkOpt "extension: dot-dot" (NONE, ext "/..")
      val () = checkOpt "extension: empty path" (NONE, ext "http://h")

      val () = section "query editing"
      val () = checkString "withQueryParams: replaces, form-encoded" ("http://h/p?a=1&b+c=d%26e#f",
                 S (Uri.withQueryParams (P "http://h/p?old#f") [("a", "1"), ("b c", "d&e")]))
      val () = checkString "withQueryParams: [] removes the query" ("http://h/p#f",
                 S (Uri.withQueryParams (P "http://h/p?old#f") []))
      val () = checkString "addParam: first" ("http://h/p?a=1", S (Uri.addParam (P "http://h/p") ("a", "1")))
      val () = checkString "addParam: existing text untouched" ("http://h/p?x=%7e&y&a=b+c#f",
                 S (Uri.addParam (P "http://h/p?x=%7e&y#f") ("a", "b c")))
      val () = checkString "addParam: empty query" ("http://h/p?a=1", S (Uri.addParam (P "http://h/p?") ("a", "1")))
      val () = checkString "addParam: duplicate key kept" ("?a=1&a=1", S (Uri.addParam (P "?a=1") ("a", "1")))
      val () = checkString "setParam: replaces all" ("http://h/p?a=9&b=2", S (Uri.setParam (P "http://h/p?a=1&b=2&a=3") ("a", "9")))
      val () = checkString "setParam: appends" ("http://h/p?a=1&z=0#f", S (Uri.setParam (P "http://h/p?a=1#f") ("z", "0")))
      val () = checkString "setParam: no query yet" ("/p?k=v", S (Uri.setParam (P "/p") ("k", "v")))
      val () = checkString "removeParam: all occurrences" ("http://h/p?b=2", S (Uri.removeParam (P "http://h/p?a=1&b=2&a=3") "a"))
      val () = checkString "removeParam: last one removes the query" ("http://h/p#f", S (Uri.removeParam (P "http://h/p?a=1#f") "a"))
      val () = checkString "removeParam: absent key leaves the text" ("http://h/p?x=%7e&&y", S (Uri.removeParam (P "http://h/p?x=%7e&&y") "a"))
      val () = checkString "removeParam: no query" ("/p", S (Uri.removeParam (P "/p") "a"))

      val () = section "more properties"
      val genBytesList = Check.listOf genBytesStr
      fun showList l = String.concatWith "|" l

      val () = prop "prop: toString (parse s) = s for arbitrary bytes"
                 (Check.forAll genBytesStr (fn s => s) (fn s => S (P s) = s))
      (* The same over strings made only of URI punctuation, where the
         delimiters are dense. *)
      val genPunctStr = Check.stringOf (Check.elements (String.explode ":/?#@[]%a1.+"))
      val () = prop "prop: toString (parse s) = s for delimiter-heavy strings"
                 (Check.forAll genPunctStr (fn s => s) (fn s => S (P s) = s))
      val () = prop "prop: validate is total and agrees with parseStrict"
                 (Check.forAll genPunctStr (fn s => s)
                    (fn s => (Uri.validate s = NONE) = (Uri.parseStrict s = SOME (P s))))
      (* Independent reference: a valid URI uses only the RFC 3986 alphabet. *)
      fun inUriAlphabet c =
        Char.isAlphaNum c orelse Char.contains "-._~:/?#[]@!$&'()*+,;=%" c
      val () = prop "prop: a string that validates uses only URI characters"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => Uri.validate s <> NONE orelse List.all inUriAlphabet (String.explode s)))
      val () = prop "prop: generated well-formed URIs validate"
                 (Check.forAll genUriStr (fn s => s) (fn s => Uri.validate s = NONE))
      val () = prop "prop: a space anywhere makes one invalid"
                 (Check.forAll (Check.tuple2 (genUriStr, Check.choose (0, 1000))) (fn (s, _) => s)
                    (fn (s, k) =>
                       let val i = k mod (String.size s + 1)
                       in Uri.validate (String.substring (s, 0, i) ^ " " ^ String.extract (s, i, NONE)) <> NONE
                       end))

      (* Each encoder's output decodes back and is valid in its component. *)
      val () = prop "prop: encodePathSegment round-trips and validates"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val e = Percent.encodePathSegment s in
                               Percent.decodeOpt e = SOME s andalso Uri.validate ("/" ^ e) = NONE
                               andalso Uri.segments (P ("/" ^ e)) = [s] end))
      val () = prop "prop: encodePath round-trips and validates"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val e = Percent.encodePath s in
                               Percent.decodeOpt e = SOME s andalso Uri.validate ("/x/" ^ e) = NONE
                               andalso #path (P ("/x/" ^ e)) = "/x/" ^ e end))
      val () = prop "prop: encodeQuery round-trips and validates"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val e = Percent.encodeQuery s in
                               Percent.decodeOpt e = SOME s andalso Uri.validate ("?" ^ e) = NONE
                               andalso #query (P ("?" ^ e)) = SOME e end))
      val () = prop "prop: encodeFragment round-trips and validates"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val e = Percent.encodeFragment s in
                               Percent.decodeOpt e = SOME s andalso Uri.validate ("#" ^ e) = NONE
                               andalso #fragment (P ("#" ^ e)) = SOME e end))
      val () = prop "prop: encodeUserinfo round-trips and validates"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val e = Percent.encodeUserinfo s in
                               Percent.decodeOpt e = SOME s andalso Uri.validate ("//" ^ e ^ "@h") = NONE
                               andalso Uri.userinfo (P ("//" ^ e ^ "@h")) = SOME e end))
      val () = prop "prop: encode = encodeWith over the unreserved set"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => Percent.encode s
                             = Percent.encodeWith (fn c => Char.isAlphaNum c orelse Char.contains "-._~" c) s))
      val () = prop "prop: decodeForm (encodeFormStrict s) = s"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => Percent.decodeForm (Percent.encodeFormStrict s) = s))
      val () = prop "prop: encodeFormStrict and encodeForm differ only in * and ~"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => Char.contains s #"*" orelse Char.contains s #"~"
                             orelse Percent.encodeFormStrict s = Percent.encodeForm s))
      val () = prop "prop: isValid s iff decodeOpt s is SOME (decode s)"
                 (Check.forAll (Check.stringOf (Check.elements (String.explode "%%4aFg ")))
                    (fn s => s)
                    (fn s => case Percent.decodeOpt s of
                                 SOME d => Percent.isValid s andalso d = Percent.decode s
                               | NONE => not (Percent.isValid s)))

      (* Well-formed escaped text: each byte literal, or escaped in upper or
         lower case hex. Percent.normalize must not change what it decodes to. *)
      fun escapeByte (c, mode) =
        let val up = Percent.encodeWith (fn _ => false) (String.str c) in
          if mode = 0 andalso c <> #"%" then String.str c
          else if mode = 1 then String.map Char.toLower up
          else up
        end
      val genEscaped =
        Check.map (fn l => (String.implode (List.map #1 l), String.concat (List.map escapeByte l)))
          (Check.listOf (Check.tuple2 (genByte, Check.choose (0, 2))))
      val () = prop "prop: Percent.decode (Percent.normalize e) = Percent.decode e"
                 (Check.forAll genEscaped #2
                    (fn (s, e) => Percent.decode e = s andalso Percent.decode (Percent.normalize e) = s))
      val () = prop "prop: Percent.normalize is idempotent and stays valid"
                 (Check.forAll genEscaped #2
                    (fn (_, e) => let val n1 = Percent.normalize e in
                                    Percent.normalize n1 = n1 andalso Percent.isValid n1 end))

      val () = prop "prop: Query.parse s = parseRaw s with NONE as empty"
                 (Check.forAll (Check.stringOf (Check.elements (String.explode "ab=&+%41")))
                    (fn s => s)
                    (fn s => Query.parse s
                             = List.map (fn (k, v) => (k, Option.getOpt (v, ""))) (Query.parseRaw s)))
      val genKey = Check.elements ["a", "b", "c", ""]
      val genSmallQuery = Check.listOf (Check.tuple2 (genKey, genKey))
      val () = prop "prop: after Query.set the key has exactly that value"
                 (Check.forAll (Check.tuple3 (genSmallQuery, genKey, genKey)) (fn (q, _, _) => showPairs q)
                    (fn (q, k, v) =>
                       let val q' = Query.set q (k, v) in
                         Query.getAll q' k = [v]
                         andalso List.filter (fn (k', _) => k' <> k) q' = List.filter (fn (k', _) => k' <> k) q
                       end))
      val () = prop "prop: Query.remove drops the key and nothing else"
                 (Check.forAll (Check.tuple2 (genSmallQuery, genKey)) (fn (q, _) => showPairs q)
                    (fn (q, k) =>
                       let val q' = Query.remove q k in
                         not (Query.member q' k) andalso Query.get q' k = NONE
                         andalso List.all (fn (k', v) => k' = k orelse Query.getAll q' k' = Query.getAll q k') q
                       end))
      val () = prop "prop: Query.add appends; member agrees with get"
                 (Check.forAll (Check.tuple3 (genSmallQuery, genKey, genKey)) (fn (q, _, _) => showPairs q)
                    (fn (q, k, v) =>
                       Query.getAll (Query.add q (k, v)) k = Query.getAll q k @ [v]
                       andalso Query.member q k = Option.isSome (Query.get q k)))
      val () = prop "prop: queryParams (addParam u kv) = queryParams u @ [kv]"
                 (Check.forAll (Check.tuple3 (genQueryPairs, genQueryStr, genQueryStr)) (fn (q, _, _) => showPairs q)
                    (fn (q, k, v) =>
                       let val u = Uri.withQueryParams (P "http://h/p#f") q in
                         Uri.queryParams u = q
                         andalso Uri.queryParams (Uri.addParam u (k, v)) = q @ [(k, v)]
                         andalso Uri.queryParams (P (S (Uri.setParam u (k, v)))) = Query.set q (k, v)
                         andalso Uri.queryParams (Uri.removeParam u k) = Query.remove q k
                       end))

      val () = prop "prop: authorityToString (splitAuthority s) = s"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => Uri.authorityToString (Uri.splitAuthority s) = s))
      val () = prop "prop: the same for delimiter-heavy strings"
                 (Check.forAll (Check.stringOf (Check.elements (String.explode "@:[]a1")))
                    (fn s => s)
                    (fn s => Uri.authorityToString (Uri.splitAuthority s) = s))
      val () = prop "prop: port (withPort u (SOME n)) = SOME n for 0..65535"
                 (Check.forAll (Check.tuple2 (Check.choose (0, 65535), Check.elements
                                  ["http://h/p", "http://u@h:1/", "http://[::1]:9", "/p", "s:"]))
                    (fn (n, s) => s ^ " " ^ Int.toString n)
                    (fn (n, s) =>
                       let val u = Uri.withPort (P s) (SOME n) in
                         Uri.port u = SOME n andalso Uri.port (P (S u)) = SOME n
                         andalso Uri.effectivePort u = SOME n
                         andalso (not (Uri.hasAuthority (P s))
                                  orelse (Uri.host u = Uri.host (P s)
                                          andalso Uri.userinfo u = Uri.userinfo (P s)
                                          andalso Uri.port (Uri.withPort u NONE) = NONE))
                       end))
      val () = prop "prop: host, userinfo and scheme setters read back"
                 (Check.forAll (Check.tuple2 (genSeg, Check.elements
                                  ["http://h/p", "http://u@h:1/", "http://[::1]:9", "//x"]))
                    (fn (x, s) => s ^ " " ^ x)
                    (fn (x, s) =>
                       let val u = P s in
                         Uri.host (P (S (Uri.withHost u x))) = SOME x
                         andalso Uri.port (Uri.withHost u x) = Uri.port u
                         andalso Uri.userinfo (P (S (Uri.withUserinfo u x))) = SOME x
                         andalso Uri.host (Uri.withUserinfo u x) = Uri.host u
                         andalso Uri.userinfo (Uri.withoutUserinfo (Uri.withUserinfo u x)) = NONE
                         andalso #scheme (P (S (Uri.withScheme u ("s" ^ x)))) = SOME ("s" ^ x)
                       end))

      val () = prop "prop: segments (withSegments u l) = l under an authority"
                 (Check.forAll genBytesList showList
                    (fn l => let val u = Uri.withSegments (P "http://h/x?q") l in
                               Uri.segments u = l andalso Uri.segments (P (S u)) = l
                               andalso Uri.validate (S u) = NONE end))
      val () = prop "prop: appendSegment adds exactly one segment"
                 (Check.forAll (Check.tuple2 (genBytesList, genBytesStr)) (fn (l, _) => showList l)
                    (fn (l, x) =>
                       let val u = Uri.withSegments (P "http://h/") ("d" :: l) in
                         Uri.segments (Uri.appendSegment u x)
                         = (if List.null l orelse List.last l <> "" then "d" :: l @ [x]
                            else "d" :: List.take (l, List.length l - 1) @ [x])
                       end))
      val () = prop "prop: appendSegment (parent u) (basename u) = u"
                 (Check.forAll (Check.tuple2 (Check.nonEmptyListOf genSeg, Check.bool)) (fn (l, _) => showList l)
                    (fn (l, rooted) =>
                       let val u = P ((if rooted then "http://h/" else "") ^ String.concatWith "/" l) in
                         Uri.appendSegment (Uri.parent u) (Uri.basename u) = u
                         andalso Uri.basename u = List.last l
                       end))

      (* URIs assembled from pieces that exercise every normalization rule. *)
      val genNormUri =
        Check.map
          (fn ((sch, au), (lead, ss), (q, f)) =>
             sch ^ au ^ (if lead orelse au <> "" then "/" else "") ^ String.concatWith "/" ss ^ q ^ f)
          (Check.tuple3
             ( Check.tuple2 (Check.elements ["", "http:", "HTTP:", "foo:", "wss:"],
                             Check.elements ["", "//h", "//H:80", "//u%7e@h:0443", "//[::1]:080",
                                             "//%41b:", "//"])
             , Check.tuple2 (Check.bool,
                             Check.listOf (Check.elements ["a", ".", "..", "%7e", "%2f", "%2E", "b:c", ""]))
             , Check.tuple2 (Check.elements ["", "?", "?a=%7e&b=%2f"], Check.elements ["", "#", "#%41"])))
      val () = prop "prop: normalize is idempotent"
                 (Check.forAll genNormUri (fn s => s)
                    (fn s => let val n1 = Uri.normalize (P s) in
                               Uri.normalize n1 = n1 andalso norm (S n1) = S n1 end))
      val () = prop "prop: normalizeScheme is idempotent and at least as coarse as normalize"
                 (Check.forAll genNormUri (fn s => s)
                    (fn s => let val n1 = Uri.normalizeScheme (P s) in
                               Uri.normalizeScheme n1 = n1 andalso normS (S n1) = S n1
                               andalso Uri.equivalent (P s, Uri.normalize (P s))
                               andalso Uri.equivalent (P s, n1) end))
      val genDotPath =
        Check.map (fn (lead, ss) => (if lead then "/" else "") ^ String.concatWith "/" ss)
          (Check.tuple2 (Check.bool, Check.listOf (Check.elements ["a", "b", ".", "..", "", "..."])))
      val () = prop "prop: removeDotSegments is idempotent"
                 (Check.forAll genDotPath (fn s => s)
                    (fn s => let val r = Uri.removeDotSegments s in Uri.removeDotSegments r = r end))
      val () = prop "prop: removeDotSegments leaves no dot segment in an absolute path"
                 (Check.forAll genDotPath (fn s => s)
                    (fn s => let val r = Uri.removeDotSegments ("/" ^ s) in
                               String.isPrefix "/" r
                               andalso List.all (fn x => x <> "." andalso x <> "..")
                                         (String.fields (fn c => c = #"/") r) end))

      val genAbsPath =
        Check.map (fn (ss, q) => "http://a/" ^ String.concatWith "/" ss ^ q)
          (Check.tuple2 (Check.listOf (Check.elements ["a", "b", "c", "", "x:y"]),
                         Check.elements ["", "?q", "?", "#f", "?q#f"]))
      val () = prop "prop: resolve base (relativize base target) = target"
                 (Check.forAll (Check.tuple2 (genAbsPath, genAbsPath)) (fn (b, t) => b ^ " -> " ^ t)
                    (fn (b, t) =>
                       let val b' = S (Uri.withoutFragment (P b)) in relOk (b', t) end))

      val () = section "normalization never merges distinct malformed input"
      (* Text after the "]" of an IP literal stays in the host. *)
      val () = checkString "text after ] kept" ("http://[::1]x/", norm "http://[::1]x/")
      val () = checkString "text after ] kept, with its colon"
                 ("http://[::1]evil.example:8080/", norm "http://[::1]evil.example:8080/")
      val () = checkString "text after ] lower-cased with the host" ("http://[::1]x:80/p", norm "HTTP://[::1]X:80/p")
      val () = checkString "normalizeScheme keeps it too" ("http://[::1]x/", normS "http://[::1]x")
      val () = checkBool "not equivalent to the bare literal"
                 (false, equiv ("http://[::1]evil.example:8080/", "http://[::1]/"))
      val () = checkBool "not equivalent, junk without a colon" (false, equiv ("http://[::1]x/", "http://[::1]/"))
      val () = checkString "a real port after ] is still handled" ("http://[::1]/", norm "http://[::1]:80/")
      val () = checkString "unclosed bracket unchanged" ("http://[::1/", norm "http://[::1/")
      (* A decoded hex digit must not complete a malformed escape. *)
      val () = checkString "%2 then escaped 5" ("%2%35", Percent.normalize "%2%35")
      val () = checkString "% then escaped 7, then e" ("%%37e", Percent.normalize "%%37e")
      val () = checkString "% then escaped a" ("%%61b", Percent.normalize "%%61b")
      val () = checkString "non-hex unreserved after % still decoded" ("%~", Percent.normalize "%%7e")
      val () = checkString "non-hex unreserved after %2 still decoded" ("%2~", Percent.normalize "%2%7e")
      val () = checkString "hex digit after a complete escape decoded" ("%2F5", Percent.normalize "%2f%35")
      val () = checkString "hex digit after a literal decoded" ("x5", Percent.normalize "x%35")
      val () = checkBool "paths that decode differently are not equivalent"
                 (false, equiv ("http://h/%2%35", "http://h/%25"))
      val genMalformed = Check.stringOf (Check.elements (String.explode "%4aFg17e2"))
      val () = prop "prop: Percent.normalize is idempotent on malformed input too"
                 (Check.forAll genMalformed (fn s => s)
                    (fn s => let val n1 = Percent.normalize s in Percent.normalize n1 = n1 end))
      val () = prop "prop: Percent.normalize never changes what malformed input decodes to"
                 (Check.forAll genMalformed (fn s => s)
                    (fn s => Percent.decode (Percent.normalize s) = Percent.decode s))
      val () = prop "prop: the same over arbitrary bytes"
                 (Check.forAll genBytesStr (fn s => s)
                    (fn s => let val n1 = Percent.normalize s in
                               Percent.normalize n1 = n1 andalso Percent.decode n1 = Percent.decode s end))
      val () = prop "prop: normalize keeps the host apart from what follows ]"
                 (Check.forAll (Check.stringOf (Check.elements (String.explode "[]:@a1X%")))
                    (fn s => s)
                    (fn s =>
                       let val u = P ("http://" ^ s ^ "/")
                           val n1 = Uri.normalize u
                           val a = Option.valOf (Uri.authority u)
                           val b = Option.valOf (Uri.authority n1)
                       in Uri.normalize n1 = n1
                          andalso String.size (#host b) = String.size (#host a)
                       end))
    in
      ()
    end
end
