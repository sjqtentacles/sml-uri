(* uri.sml - command-line front end for sml-uri. Build with `make cli`.

     uri parse     URI         the five components, one per line
     uri resolve   BASE REF    REF resolved against BASE (RFC 3986 5.2)
     uri normalize URI         syntax-based normalization (RFC 3986 6.2.2)
     uri query     URI         the decoded query pairs, one "key=value" per line
     uri encode    STRING      percent-encode all but unreserved characters
     uri decode    STRING      percent-decode

   Results go to stdout, one per line. Wrong usage prints this summary to
   stderr and exits with a non-zero status. *)

val usage =
  "usage: uri parse URI\n\
  \       uri resolve BASE REF\n\
  \       uri normalize URI\n\
  \       uri query URI\n\
  \       uri encode STRING\n\
  \       uri decode STRING\n"

fun line s = print (s ^ "\n")

fun component (name, value) =
  line (name ^ ": " ^ (case value of SOME v => v | NONE => "(none)"))

fun run ["parse", s] =
      let val { scheme, authority, path, query, fragment } = Uri.parse s in
        List.app component
          [ ("scheme", scheme), ("authority", authority), ("path", SOME path)
          , ("query", query), ("fragment", fragment) ];
        true
      end
  | run ["resolve", base, r] = (line (Uri.resolveStr base r); true)
  | run ["normalize", s] = (line (Uri.toString (Uri.normalize (Uri.parse s))); true)
  | run ["query", s] =
      (List.app (fn (k, v) => line (k ^ "=" ^ v)) (Uri.queryParams (Uri.parse s)); true)
  | run ["encode", s] = (line (Percent.encode s); true)
  | run ["decode", s] = (line (Percent.decode s); true)
  | run _ = false

val () =
  if run (CommandLine.arguments ()) then ()
  else ( TextIO.output (TextIO.stdErr, usage)
       ; OS.Process.exit OS.Process.failure )
