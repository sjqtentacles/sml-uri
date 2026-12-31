(* demo.sml - parse, normalize, and resolve fixed URIs (RFC 3986). Everything
   here is pure string processing, so the output is identical on every run and
   on both compilers. No reals are involved. *)

fun opt NONE = "(none)"
  | opt (SOME s) = "\"" ^ s ^ "\""

val raw = "https://User@Example.COM:443/a/./b/../c?x=1&y=2#frag"
val u = Uri.parse raw

val () = print ("parse " ^ raw ^ "\n")
val () = print ("  scheme    = " ^ opt (#scheme u) ^ "\n")
val () = print ("  authority = " ^ opt (#authority u) ^ "\n")
val () = print ("  path      = \"" ^ #path u ^ "\"\n")
val () = print ("  query     = " ^ opt (#query u) ^ "\n")
val () = print ("  fragment  = " ^ opt (#fragment u) ^ "\n")
val () = print ("  toString roundtrip = " ^ Uri.toString u ^ "\n")
val () = print ("  normalized         = " ^ Uri.toString (Uri.normalize u) ^ "\n")

val () = print ("\nqueryParams: "
                ^ String.concatWith ", "
                    (List.map (fn (k, v) => k ^ "=" ^ v) (Uri.queryParams u)) ^ "\n")

val () = print ("\nresolve \"http://a/b/c/d;p?q\" \"../../g\" = "
                ^ Uri.resolveStr "http://a/b/c/d;p?q" "../../g" ^ "\n")
val () = print ("removeDotSegments \"/a/b/c/./../../g\" = "
                ^ Uri.removeDotSegments "/a/b/c/./../../g" ^ "\n")

val () = print ("\nPercent.encode \"a b/c?\" = " ^ Percent.encode "a b/c?" ^ "\n")
val () = print ("Percent.decode \"a%20b%2Fc\" = " ^ Percent.decode "a%20b%2Fc" ^ "\n")

(* Authority parts, strict validation and editing. *)
val v = Uri.parse "https://user:secret@[2001:db8::7]:8443/files/a.tar.gz?x=1"
fun optInt NONE = "(none)"
  | optInt (SOME n) = Int.toString n

val () = print ("\nparse " ^ Uri.toString v ^ "\n")
val () = print ("  host            = " ^ opt (Uri.host v) ^ "\n")
val () = print ("  port            = " ^ optInt (Uri.port v) ^ "\n")
val () = print ("  userinfo        = " ^ opt (Uri.userinfo v) ^ "\n")
val () = print ("  withoutUserinfo = " ^ Uri.toString (Uri.withoutUserinfo v) ^ "\n")
val () = print ("  basename        = " ^ Uri.basename v ^ "\n")
val () = print ("  extension       = " ^ opt (Uri.extension v) ^ "\n")
val () = print ("  parent          = " ^ Uri.toString (Uri.parent v) ^ "\n")
val () = print ("effectivePort http://example.com = "
                ^ optInt (Uri.effectivePort (Uri.parse "http://example.com")) ^ "\n")

fun verdict s =
  print ("validate \"" ^ s ^ "\" = "
         ^ (case Uri.validate s of NONE => "ok" | SOME e => Uri.errorToString e) ^ "\n")
val () = print "\n"
val () = List.app verdict ["http://h:8080/a?b#c", "http://h:1:2/", "http://[::1/x", "/a b", "/%zz"]

val site = Uri.parse "http://example.com"
val built =
  Uri.addParam (Uri.appendSegment (Uri.appendSegment site "my docs") "a/b.txt") ("q", "x y&z")
val () = print ("\nappendSegment + addParam = " ^ Uri.toString built ^ "\n")
val () = print ("segments = ["
                ^ String.concatWith ", " (List.map (fn s => "\"" ^ s ^ "\"") (Uri.segments built))
                ^ "]\n")
val () = print ("normalizeScheme \"HTTP://Example.com:080\" = "
                ^ Uri.toString (Uri.normalizeScheme (Uri.parse "HTTP://Example.com:080")) ^ "\n")
val () = print ("equivalent to \"http://example.com/\": "
                ^ Bool.toString (Uri.equivalent (Uri.parse "HTTP://Example.com:080",
                                                 Uri.parse "http://example.com/")) ^ "\n")
val () = print ("Percent.encodePath \"/a b/c?d\" = " ^ Percent.encodePath "/a b/c?d" ^ "\n")
