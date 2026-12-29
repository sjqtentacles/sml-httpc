(* uri.sml

   Implements the RFC 3986 Appendix B parsing decomposition and the
   section 5.2/5.3 reference-resolution algorithm directly over strings. *)

structure Uri :> URI =
struct
  type uri =
    { scheme    : string option
    , authority : string option
    , path      : string
    , query     : string option
    , fragment  : string option }

  (* Split off a prefix delimited by the first occurrence of `delim`.
     Returns (before, SOME after) or (whole, NONE). *)
  fun splitFirst delim s =
    case Substring.position delim (Substring.full s) of
        (pre, rest) =>
          if Substring.isEmpty rest then (s, NONE)
          else (Substring.string pre,
                SOME (Substring.string (Substring.triml (String.size delim) rest)))

  (* A scheme is present iff the leading run of scheme-chars is followed by
     ':' and starts with a letter (RFC 3986 3.1). *)
  fun extractScheme s =
    let
      val n = String.size s
      fun go i =
        if i >= n then NONE
        else
          let val c = String.sub (s, i) in
            if c = #":" then
              (if i > 0 andalso Char.isAlpha (String.sub (s, 0)) then SOME i else NONE)
            else if Char.isAlphaNum c orelse c = #"+" orelse c = #"-" orelse c = #"." then go (i + 1)
            else NONE
          end
    in
      case go 0 of
          SOME idx => SOME (String.substring (s, 0, idx), String.extract (s, idx + 1, NONE))
        | NONE => NONE
    end

  fun parse s =
    let
      (* fragment *)
      val (beforeFrag, fragment) = splitFirst "#" s
      (* query *)
      val (beforeQuery, query) = splitFirst "?" beforeFrag
      (* scheme *)
      val (scheme, afterScheme) =
        case extractScheme beforeQuery of
            SOME (sch, rest) => (SOME sch, rest)
          | NONE => (NONE, beforeQuery)
      (* authority: present iff begins with "//" *)
      val (authority, path) =
        if String.isPrefix "//" afterScheme then
          let
            val rest = String.extract (afterScheme, 2, NONE)
            (* authority ends at first '/', and there is no '?' or '#' here *)
            val n = String.size rest
            fun findSlash i =
              if i >= n then n
              else if String.sub (rest, i) = #"/" then i
              else findSlash (i + 1)
            val cut = findSlash 0
          in
            (SOME (String.substring (rest, 0, cut)),
             String.extract (rest, cut, NONE))
          end
        else (NONE, afterScheme)
    in
      { scheme = scheme, authority = authority, path = path,
        query = query, fragment = fragment }
    end

  (* The prefix that keeps `path` from being read back as something else (RFC
     3986 sections 3.3 and 4.2). Never needed for the output of `parse`. *)
  fun pathGuard (scheme, authority, path) =
    case authority of
        SOME _ =>
          if path = "" orelse String.isPrefix "/" path then "" else "/"
      | NONE =>
          if String.isPrefix "//" path then "/."
          else if not (Option.isSome scheme)
                  andalso Option.isSome (extractScheme path) then "./"
          else ""

  fun toString ({ scheme, authority, path, query, fragment } : uri) =
    String.concat
      [ case scheme of SOME s => s ^ ":" | NONE => ""
      , case authority of SOME a => "//" ^ a | NONE => ""
      , pathGuard (scheme, authority, path)
      , path
      , case query of SOME q => "?" ^ q | NONE => ""
      , case fragment of SOME f => "#" ^ f | NONE => "" ]

  (* RFC 3986 5.2.4 remove_dot_segments. *)
  fun removeDotSegments path =
    let
      (* Work on a list of "/seg" tokens by scanning the input buffer. *)
      fun loop input (out : string list) =
        if input = "" then String.concat (List.rev out)
        else if String.isPrefix "../" input then loop (String.extract (input, 3, NONE)) out
        else if String.isPrefix "./" input then loop (String.extract (input, 2, NONE)) out
        else if String.isPrefix "/./" input then loop ("/" ^ String.extract (input, 3, NONE)) out
        else if input = "/." then loop "/" out
        else if String.isPrefix "/../" input then
          loop ("/" ^ String.extract (input, 4, NONE)) (popLast out)
        else if input = "/.." then loop "/" (popLast out)
        else if input = "." then loop "" out
        else if input = ".." then loop "" out
        else
          let
            (* move the first path segment (including any leading '/') to out *)
            val n = String.size input
            fun seg i =
              if i >= n then n
              else if i > 0 andalso String.sub (input, i) = #"/" then i
              else seg (i + 1)
            val cut = if n > 0 andalso String.sub (input, 0) = #"/" then seg 1 else seg 0
            val piece = String.substring (input, 0, cut)
          in
            loop (String.extract (input, cut, NONE)) (piece :: out)
          end
      and popLast out =
        case out of [] => [] | (_ :: rest) => rest
    in
      loop path []
    end

  (* The counterpart for a relative-path reference: ".." segments with nothing
     to their left are kept, since they climb out of the base's directory. *)
  fun removeRelativeDots "" = ""
    | removeRelativeDots path =
        let
          (* ups: number of leading ".."; out: segments so far, reversed. A dot
             segment at the very end names a directory, hence the final "". *)
          fun go ([], ups, out) = (ups, List.rev out)
            | go ("." :: rest, ups, out) = next (rest, ups, out)
            | go (".." :: rest, ups, []) = next (rest, ups + 1, [])
            | go (".." :: rest, ups, _ :: out) = next (rest, ups, out)
            | go (seg :: rest, ups, out) = go (rest, ups, seg :: out)
          and next ([], ups, out) = go ([], ups, "" :: out)
            | next (rest, ups, out) = go (rest, ups, out)
          val (ups, segs) = go (String.fields (fn c => c = #"/") path, 0, [])
          val joined =
            String.concatWith "/" (List.tabulate (ups, fn _ => "..") @ segs)
        in
          (* an empty first segment would make the path absolute, or empty *)
          if joined = "" orelse String.isPrefix "/" joined
          then "./" ^ joined else joined
        end

  fun merge (base : uri) (refPath : string) =
    case #authority base of
        SOME _ =>
          if #path base = "" then "/" ^ refPath else
            (case rsplitSlash (#path base) of dir => dir ^ refPath)
      | NONE => (case rsplitSlash (#path base) of dir => dir ^ refPath)

  and rsplitSlash p =
    (* everything up to and including the last '/', or "" if none *)
    let
      fun lastSlash i acc =
        if i >= String.size p then acc
        else lastSlash (i + 1) (if String.sub (p, i) = #"/" then i else acc)
    in
      case lastSlash 0 ~1 of
          ~1 => ""
        | idx => String.substring (p, 0, idx + 1)
    end

  (* RFC 3986 5.2.2 transform references. *)
  fun resolve (base : uri) (r : uri) : uri =
    let
      val (scheme, authority, path, query) =
        case #scheme r of
            SOME _ => (#scheme r, #authority r, removeDotSegments (#path r), #query r)
          | NONE =>
              (case #authority r of
                   SOME _ => (#scheme base, #authority r, removeDotSegments (#path r), #query r)
                 | NONE =>
                     if #path r = "" then
                       (#scheme base, #authority base, #path base,
                        case #query r of SOME q => SOME q | NONE => #query base)
                     else if String.isPrefix "/" (#path r) then
                       (#scheme base, #authority base, removeDotSegments (#path r), #query r)
                     else
                       (#scheme base, #authority base,
                        removeDotSegments (merge base (#path r)), #query r))
    in
      { scheme = scheme, authority = authority, path = path,
        query = query, fragment = #fragment r }
    end

  fun resolveStr base ref' = toString (resolve (parse base) (parse ref'))

  fun toLower s = String.map Char.toLower s

  (* Lower-case a percent-normalized host, leaving the hex digits of its
     escapes in upper case (RFC 3986 6.2.2.1). *)
  fun lowerHost s =
    let
      val n = String.size s
      fun isHex i = i < n andalso Char.isHexDigit (String.sub (s, i))
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else if String.sub (s, i) = #"%" andalso isHex (i + 1) andalso isHex (i + 2)
        then go (i + 3, String.substring (s, i, 3) :: acc)
        else go (i + 1, String.str (Char.toLower (String.sub (s, i))) :: acc)
    in
      go (0, [])
    end

  fun defaultPort scheme =
    case scheme of
        SOME "http"  => SOME "80"
      | SOME "https" => SOME "443"
      | SOME "ftp"   => SOME "21"
      | SOME "ws"    => SOME "80"
      | SOME "wss"   => SOME "443"
      | _            => NONE

  (* Split authority into host and optional port, respecting an IPv6 literal
     in [brackets] (whose internal colons are not the port delimiter). *)
  fun splitHostPort hp =
    if String.isPrefix "[" hp then
      let
        val n = String.size hp
        fun close i =
          if i >= n then NONE
          else if String.sub (hp, i) = #"]" then SOME i
          else close (i + 1)
      in
        case close 0 of
            SOME i =>
              let
                val host = String.substring (hp, 0, i + 1)
                val rest = String.extract (hp, i + 1, NONE)
              in
                if String.isPrefix ":" rest
                then (host, SOME (String.extract (rest, 1, NONE)))
                else (host, NONE)
              end
          | NONE => (hp, NONE)
      end
    else
      (case splitFirst ":" hp of
           (whole, NONE) => (whole, NONE)
         | (h, SOME p) => (h, SOME p))

  fun normalizeAuthority scheme auth =
    let
      val (userinfo, hostport) =
        case splitFirst "@" auth of
            (whole, NONE) => (NONE, whole)
          | (ui, SOME hp) => (SOME ui, hp)
      val (host, port) = splitHostPort hostport
      val host' = lowerHost (Percent.normalize host)
      val port' =
        case port of
            NONE => NONE
          | SOME "" => NONE
          | SOME p => if SOME p = defaultPort scheme then NONE else SOME p
      val hp' = host' ^ (case port' of SOME p => ":" ^ p | NONE => "")
    in
      (case userinfo of SOME ui => Percent.normalize ui ^ "@" | NONE => "") ^ hp'
    end

  fun normalize ({ scheme, authority, path, query, fragment } : uri) =
    let
      val scheme' = Option.map toLower scheme
      val path' = Percent.normalize path
      val isRelativePath =
        not (Option.isSome scheme) andalso not (Option.isSome authority)
        andalso not (String.isPrefix "/" path')
    in
      { scheme    = scheme'
      , authority = Option.map (normalizeAuthority scheme') authority
      , path      = if isRelativePath then removeRelativeDots path'
                    else removeDotSegments path'
      , query     = Option.map Percent.normalize query
      , fragment  = Option.map Percent.normalize fragment }
    end

  fun relativize (base : uri) (target : uri) : uri =
    if #scheme base <> #scheme target orelse #authority base <> #authority target
    then target
    else
      let val bp = #path base and tp = #path target in
        if String.isPrefix bp tp then
          let
            (* References resolve against base's directory: everything up to the
               last "/" of its path. *)
            val dir = rsplitSlash bp
            val rest = String.extract (tp, String.size dir, NONE)
            val (firstSeg, _) = splitFirst "/" rest
            val path =
              (* An empty path keeps base's path, but also base's query unless
                 the reference has its own. *)
              if tp = bp andalso (Option.isSome (#query target)
                                  orelse not (Option.isSome (#query base)))
              then ""
              (* "./" stops `rest` from reading as an empty path, an absolute
                 path or a scheme. *)
              else if rest = "" orelse Char.contains firstSeg #":"
                      orelse (dir <> "" andalso String.isPrefix "/" rest)
              then "./" ^ rest
              else rest
            val r = { scheme = NONE, authority = NONE, path = path
                    , query = #query target, fragment = #fragment target }
            val resolved = resolve base r
            val cleaned =
              { scheme = #scheme target, authority = #authority target
              , path = removeDotSegments tp
              , query = #query target, fragment = #fragment target }
          in
            if resolved = target orelse resolved = cleaned then r else target
          end
        else target
      end

  fun withPath ({ scheme, authority, query, fragment, ... } : uri) p =
    { scheme = scheme, authority = authority, path = p, query = query, fragment = fragment }

  fun withQuery ({ scheme, authority, path, fragment, ... } : uri) q =
    { scheme = scheme, authority = authority, path = path, query = SOME q, fragment = fragment }

  fun withFragment ({ scheme, authority, path, query, ... } : uri) f =
    { scheme = scheme, authority = authority, path = path, query = query, fragment = SOME f }

  fun withoutQuery ({ scheme, authority, path, fragment, ... } : uri) =
    { scheme = scheme, authority = authority, path = path, query = NONE, fragment = fragment }

  fun withoutFragment ({ scheme, authority, path, query, ... } : uri) =
    { scheme = scheme, authority = authority, path = path, query = query, fragment = NONE }

  fun queryParams (u : uri) =
    case #query u of NONE => [] | SOME q => Query.parse q
end
