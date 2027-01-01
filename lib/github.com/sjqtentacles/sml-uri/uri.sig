(* uri.sig

   A generic URI per RFC 3986. Components are stored *raw* (still
   percent-encoded) so that round-tripping `parse`/`toString` is exact;
   decode individual pieces with `Percent.decode` as needed.

       [ scheme ":" ] [ "//" authority ] path [ "?" query ] [ "#" fragment ]

   so "http://h/p?q#f" has all five, "mailto:a@b" has a scheme and a path, and
   "../g" has a path only. Each optional component is NONE when absent
   (distinct from present-but-empty, e.g. `foo:` has scheme "foo" and empty
   path).

   The authority is "[ userinfo "@" ] host [ ":" port ]". It is kept as one
   raw string in the record; `splitAuthority` and the accessors below take it
   apart. The userinfo ends at the first "@", and the port starts at the first
   ":" after it, or after the closing "]" of an IP literal.

   `parse` is total and accepts any string. Use `validate` or `parseStrict` to
   reject strings that the RFC 3986 grammar does not produce. *)

signature URI =
sig
  type uri =
    { scheme    : string option
    , authority : string option   (* host[:port], possibly userinfo@ *)
    , path      : string
    , query     : string option
    , fragment  : string option }

  (* Parse any URI or relative reference (RFC 3986 Appendix B regex). Total. *)
  val parse    : string -> uri
  (* Reassemble (RFC 3986 section 5.3). toString o parse is the identity.
     A path that would read back as another component is adjusted: "/" is put
     before a path that does not start with one after an authority, "/." before
     a path starting with "//" without an authority, and "./" before a relative
     path whose start looks like a scheme. *)
  val toString : uri -> string

  (* Resolve a (possibly relative) reference against a base URI
     (RFC 3986 section 5.2). *)
  val resolve  : uri -> uri -> uri   (* resolve base ref *)
  (* Convenience over strings. *)
  val resolveStr : string -> string -> string

  (* RFC 3986 5.2.4 remove_dot_segments, exposed for reuse/testing.
     E.g. "/a/b/c/./../../g" -> "/a/b/g". *)
  val removeDotSegments : string -> string

  (* RFC 3986 section 6 syntax-based normalization: lowercase the scheme and
     host, drop the default port for the scheme (http 80, https 443, ftp 21,
     ws 80, wss 443), normalize percent-encoding (uppercase hex, decode
     unreserved), and remove_dot_segments on the path. A relative-path
     reference keeps the leading ".." segments it needs, so it still resolves to
     the same URI: "a/../../b" -> "../b", "a/.." -> "./". Does not normalize the
     empty path; pass the result through `toString` to serialize. Text between
     the "]" of an IP literal and the port is not valid; it is kept as part of
     the host, never dropped ("//[::1]x:80" keeps its "x:80"). *)
  val normalize : uri -> uri

  (* RFC 3986 section 5 in reverse: produce a (relative) reference r such that
     `resolve base r` reproduces target. When base and target do not share a
     scheme and authority, or base's path is not a prefix of target's, the
     target is returned unchanged (mirrors java.net.URI.relativize). It is also
     returned unchanged in the rare case that no relative reference works, e.g.
     from "http://a?q" to "http://a". Dot segments in target's path may come
     back removed, as `resolve` removes them. *)
  val relativize : uri -> uri -> uri   (* relativize base target *)

  (* Component setters returning a modified URI. *)
  val withPath        : uri -> string -> uri
  val withQuery       : uri -> string -> uri   (* sets query to SOME q *)
  val withFragment    : uri -> string -> uri   (* sets fragment to SOME f *)
  val withoutQuery    : uri -> uri             (* sets query to NONE *)
  val withoutFragment : uri -> uri             (* sets fragment to NONE *)

  (* Parsed query of the URI's query component (form-urlencoded). *)
  val queryParams : uri -> (string * string) list

  (* ---- Authority ---- *)

  (* The three parts of an authority, raw. `host` keeps the brackets of an IP
     literal; `port` is the text after the colon, so "h:" has port SOME "". *)
  type authority =
    { userinfo : string option, host : string, port : string option }

  (* Total. `authorityToString (splitAuthority a) = a` for every string. *)
  val splitAuthority    : string -> authority
  val authorityToString : authority -> string

  (* NONE when the URI has no authority. *)
  val authority : uri -> authority option
  val userinfo  : uri -> string option
  (* The raw host with the brackets of an IP literal removed:
     "http://[::1]:8080/" has host "::1". SOME "" for "file:///etc". *)
  val host      : uri -> string option
  (* The port as a number: NONE when absent, empty, not all digits, or above
     65535. Leading zeros are allowed. Never raises. *)
  val port      : uri -> int option
  (* `port`, or the scheme's default (http 80, https 443, ftp 21, ws 80,
     wss 443; the scheme is matched case-insensitively) when the port is absent
     or empty. NONE without an authority or for a malformed port. *)
  val effectivePort : uri -> int option

  (* Setters. Arguments are taken raw: they are neither escaped (see
     `Percent.encodeUserinfo`) nor checked, so a value that is not valid for
     its component may not read back (a userinfo containing '@', an empty
     scheme, a port above 65535 for which `port` gives NONE). Run `validate`
     on the result of `toString` when the arguments are not trusted. The three
     authority setters create an authority when the URI has none. *)
  val withScheme   : uri -> string -> uri
  val withUserinfo : uri -> string -> uri
  (* A host containing ':' that is not already bracketed is put in brackets. *)
  val withHost     : uri -> string -> uri
  (* NONE, or a negative number, removes the port (and leaves a URI without an
     authority unchanged). *)
  val withPort     : uri -> int option -> uri
  (* Drops "userinfo@", e.g. before logging a URI. *)
  val withoutUserinfo : uri -> uri

  (* ---- Strict validation ---- *)

  (* Why a string is not an RFC 3986 URI-reference. The int is the byte offset
     in the input of the offending character; for a malformed IP literal it is
     the offset of its "[". BadEscape is a '%' not followed by two hex digits,
     in any component. BadScheme means the text before the first ':' is not a
     scheme although the grammar needs one there ("1a:b", ":x", "a b:c"). *)
  datatype error =
      BadScheme
    | BadUserinfo of int
    | BadHost of int
    | BadPort of int
    | BadPath of int
    | BadQuery of int
    | BadFragment of int
    | BadEscape of int

  (* Check a string against the RFC 3986 section 3 and 4.1 grammar
     (URI-reference: a URI or a relative reference). NONE means valid.
     Components are checked left to right and the first error is returned.
     Hosts may be reg-names, IPv4 addresses, or bracketed IPv6address /
     IPvFuture literals; RFC 6874 zone identifiers are not accepted. A port is
     any run of digits, as in the grammar (use `port` for the range check).

     One gap: `toString` writes a scheme-less path whose first segment has a
     ':' with a "./" guard only when the text before the ':' could be read as
     a scheme. So the record with path "9:9" (from `normalize (parse "./9:9")`
     or `withSegments u ["9:9"]` on a relative reference) serializes as "9:9",
     which `parse` reads back as the same path but `validate` rejects with
     BadScheme, as RFC 3986 section 4.2 requires. *)
  val validate      : string -> error option
  (* SOME (parse s) when `validate s` is NONE. *)
  val parseStrict   : string -> uri option
  val errorToString : error -> string

  (* ---- Path and query editing ---- *)

  (* The path split on "/" and percent-decoded, without the leading slash:
     "/a/b%20c" -> ["a", "b c"], "/a/" -> ["a", ""], "/" -> [""], "" -> [],
     "a/b" -> ["a", "b"]. *)
  val segments     : uri -> string list
  (* Replace the path. Each segment is escaped with
     `Percent.encodePathSegment`, so a "/" inside one becomes %2F. The path is
     absolute when the URI has an authority or its old path began with "/",
     else relative; [] gives the empty path. With an authority
     `segments (withSegments u l) = l`, also after `toString` and `parse`.
     Segments "." and ".." are written as they are and remain dot segments for
     `resolve` and `normalize`. *)
  val withSegments : uri -> string list -> uri
  (* Add one escaped segment at the end: after "/a" and after "/a/" it gives
     "/a/x". *)
  val appendSegment : uri -> string -> uri
  (* The directory holding the last segment, with query and fragment dropped:
     "/a/b" -> "/a/", "/a/b/" -> "/a/", "/a" -> "/", "a" -> "". The paths "/"
     and "" are their own parent. *)
  val parent    : uri -> uri
  (* The last segment, percent-decoded, ignoring one trailing "/":
     "/a/b.txt" -> "b.txt", "/a/b/" -> "b", "/" -> "". *)
  val basename  : uri -> string
  (* The text after the last "." of `basename`, when there is some and the
     "." is not the first character: "x.tar.gz" -> SOME "gz"; ".profile",
     "x." and "x" -> NONE. *)
  val extension : uri -> string option

  (* Replace the query with `Query.build` of the pairs; [] removes it. *)
  val withQueryParams : uri -> (string * string) list -> uri
  (* Append one form-encoded pair, leaving the existing query text as it is. *)
  val addParam    : uri -> string * string -> uri
  (* `Query.set` / `Query.remove` on the parsed query. The query is rewritten
     in form-encoding, except that `removeParam` returns the URI unchanged when
     the key is absent. *)
  val setParam    : uri -> string * string -> uri
  val removeParam : uri -> string -> uri

  (* ---- Scheme-based normalization and comparison ---- *)

  (* `normalize`, then RFC 3986 section 6.2.3: leading zeros are stripped from
     a numeric port before the default-port check (":080" is dropped for
     http), and an empty path becomes "/" when there is an authority and the
     scheme is http, https, ws, wss or ftp. *)
  val normalizeScheme : uri -> uri

  (* Component-wise identity, the same as `=` on the records. *)
  val equal      : uri * uri -> bool
  (* A total order consistent with `equal`: scheme, authority, path, query,
     fragment in turn, bytewise, an absent component before a present one. *)
  val compare    : uri * uri -> order
  (* `equal` after `normalizeScheme`: "HTTP://Example.com:80" and
     "http://example.com/" are equivalent. *)
  val equivalent : uri * uri -> bool

  (* Has a scheme (it may still carry a fragment). *)
  val isAbsolute    : uri -> bool
  (* Has no scheme: a relative reference in the sense of RFC 3986 4.2. *)
  val isRelativeRef : uri -> bool
  val hasAuthority  : uri -> bool
end
