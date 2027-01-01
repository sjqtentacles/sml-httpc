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

  (* `splitHostPort` drops anything between "]" and the port; here that case
     keeps the whole text as the host, so that nothing is lost. *)
  fun splitHostPortExact hp =
    let
      val junkAfterBracket =
        String.isPrefix "[" hp
        andalso (case splitFirst "]" hp of
                     (_, SOME rest) => rest <> "" andalso not (String.isPrefix ":" rest)
                   | (_, NONE) => false)
    in
      if junkAfterBracket then (hp, NONE) else splitHostPort hp
    end

  fun normalizeAuthority scheme auth =
    let
      val (userinfo, hostport) =
        case splitFirst "@" auth of
            (whole, NONE) => (NONE, whole)
          | (ui, SOME hp) => (SOME ui, hp)
      val (host, port) = splitHostPortExact hostport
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

  (* ---- Authority ---- *)

  type authority =
    { userinfo : string option, host : string, port : string option }

  fun splitAuthority auth : authority =
    let
      val (userinfo, hostport) =
        case splitFirst "@" auth of
            (whole, NONE) => (NONE, whole)
          | (ui, SOME hp) => (SOME ui, hp)
      val (host, port) = splitHostPortExact hostport
    in
      { userinfo = userinfo, host = host, port = port }
    end

  fun authorityToString ({ userinfo, host, port } : authority) =
    String.concat
      [ case userinfo of SOME ui => ui ^ "@" | NONE => ""
      , host
      , case port of SOME p => ":" ^ p | NONE => "" ]

  fun authorityOf (u : uri) = Option.map splitAuthority (#authority u)

  fun userinfoOf u = Option.mapPartial #userinfo (authorityOf u)

  fun stripBrackets h =
    let val n = String.size h in
      if n >= 2 andalso String.sub (h, 0) = #"[" andalso String.sub (h, n - 1) = #"]"
      then String.substring (h, 1, n - 2) else h
    end

  fun hostOf u = Option.map (stripBrackets o #host) (authorityOf u)

  fun allDigits s = List.all Char.isDigit (String.explode s)

  (* Bounded before each step, so it cannot overflow a 32-bit int. *)
  fun portNumber p =
    let
      val n = String.size p
      fun go (i, acc) =
        if i >= n then SOME acc
        else
          let val acc' = acc * 10 + (Char.ord (String.sub (p, i)) - Char.ord #"0") in
            if acc' > 65535 then NONE else go (i + 1, acc')
          end
    in
      if n = 0 orelse not (allDigits p) then NONE else go (0, 0)
    end

  fun portOf u =
    case authorityOf u of
        SOME { port = SOME p, ... } => portNumber p
      | _ => NONE

  fun effectivePort (u : uri) =
    case authorityOf u of
        NONE => NONE
      | SOME { port, ... } =>
          if port = NONE orelse port = SOME ""
          then Option.mapPartial portNumber (defaultPort (Option.map toLower (#scheme u)))
          else portNumber (valOf port)

  fun setAuthority ({ scheme, path, query, fragment, ... } : uri) (a : authority) : uri =
    { scheme = scheme, authority = SOME (authorityToString a), path = path
    , query = query, fragment = fragment }

  val noAuthority : authority = { userinfo = NONE, host = "", port = NONE }

  fun authorityOrEmpty u = Option.getOpt (authorityOf u, noAuthority)

  fun withScheme ({ authority, path, query, fragment, ... } : uri) s : uri =
    { scheme = SOME s, authority = authority, path = path, query = query
    , fragment = fragment }

  fun withUserinfo u ui =
    let val { host, port, ... } = authorityOrEmpty u
    in setAuthority u { userinfo = SOME ui, host = host, port = port } end

  fun withHost u h =
    let
      val { userinfo, port, ... } = authorityOrEmpty u
      val h' = if Char.contains h #":" andalso not (String.isPrefix "[" h)
               then "[" ^ h ^ "]" else h
    in
      setAuthority u { userinfo = userinfo, host = h', port = port }
    end

  fun withPort u p =
    let
      val p' = case p of SOME n => if n < 0 then NONE else SOME (Int.toString n)
                       | NONE => NONE
    in
      case (authorityOf u, p') of
          (NONE, NONE) => u
        | (NONE, SOME _) =>
            setAuthority u { userinfo = NONE, host = "", port = p' }
        | (SOME { userinfo, host, ... }, _) =>
            setAuthority u { userinfo = userinfo, host = host, port = p' }
    end

  fun withoutUserinfo u =
    case authorityOf u of
        SOME { userinfo = SOME _, host, port } =>
          setAuthority u { userinfo = NONE, host = host, port = port }
      | _ => u

  (* ---- Strict validation (RFC 3986 section 3 ABNF) ---- *)

  datatype error =
      BadScheme
    | BadUserinfo of int
    | BadHost of int
    | BadPort of int
    | BadPath of int
    | BadQuery of int
    | BadFragment of int
    | BadEscape of int

  fun errorToString e =
    let fun at (what, i) = what ^ " at offset " ^ Int.toString i in
      case e of
          BadScheme => "invalid scheme"
        | BadUserinfo i => at ("invalid character in userinfo", i)
        | BadHost i => at ("invalid host", i)
        | BadPort i => at ("invalid character in port", i)
        | BadPath i => at ("invalid character in path", i)
        | BadQuery i => at ("invalid character in query", i)
        | BadFragment i => at ("invalid character in fragment", i)
        | BadEscape i => at ("malformed percent-escape", i)
    end

  fun isUnreserved c =
    Char.isAlphaNum c orelse c = #"-" orelse c = #"." orelse c = #"_" orelse c = #"~"
  fun isSubDelim c = Char.contains "!$&'()*+,;=" c
  fun isRegNameChar c = isUnreserved c orelse isSubDelim c
  fun isUserinfoChar c = isRegNameChar c orelse c = #":"
  fun isPathChar c = isUserinfoChar c orelse c = #"@" orelse c = #"/"
  fun isQueryChar c = isPathChar c orelse c = #"?"

  (* Check s[i, j): every character must satisfy `ok` or start a well-formed
     escape that lies inside the range. `bad` builds the error. *)
  fun scan (s, i, j, ok, bad) =
    if i >= j then NONE
    else
      let val c = String.sub (s, i) in
        if c = #"%" then
          if i + 2 < j andalso Char.isHexDigit (String.sub (s, i + 1))
             andalso Char.isHexDigit (String.sub (s, i + 2))
          then scan (s, i + 3, j, ok, bad)
          else SOME (BadEscape i)
        else if ok c then scan (s, i + 1, j, ok, bad)
        else SOME (bad i)
      end

  fun allChars f s = List.all f (String.explode s)

  fun isH16 t =
    String.size t >= 1 andalso String.size t <= 4 andalso allChars Char.isHexDigit t

  fun isDecOctet t =
    let val n = String.size t in
      n >= 1 andalso n <= 3 andalso allDigits t
      andalso (n = 1 orelse String.sub (t, 0) <> #"0")
      andalso valOf (Int.fromString t) <= 255
    end

  fun isIPv4 t =
    case String.fields (fn c => c = #".") t of
        [a, b, c, d] => List.all isDecOctet [a, b, c, d]
      | _ => false

  (* Number of 16-bit pieces in a ":"-separated run, or NONE if malformed. An
     IPv4 address may stand for the last two when `v4` allows it. *)
  fun countPieces v4 side =
    let
      fun go [] = SOME 0
        | go [x] =
            if isH16 x then SOME 1
            else if v4 andalso isIPv4 x then SOME 2
            else NONE
        | go (x :: rest) =
            if isH16 x then Option.map (fn n => n + 1) (go rest) else NONE
    in
      if side = "" then SOME 0 else go (String.fields (fn c => c = #":") side)
    end

  fun isIPv6 t =
    case Substring.position "::" (Substring.full t) of
        (l, r) =>
          if Substring.isEmpty r then t <> "" andalso countPieces true t = SOME 8
          else
            (* "::" stands for at least one piece; a second "::" leaves an
               empty field on the right and fails there. *)
            (case (countPieces false (Substring.string l),
                   countPieces true (Substring.string (Substring.triml 2 r))) of
                 (SOME a, SOME b) => a + b <= 7
               | _ => false)

  (* "v" 1*HEXDIG "." 1*( unreserved / sub-delims / ":" ) *)
  fun isIPvFuture t =
    String.size t >= 1 andalso Char.toLower (String.sub (t, 0)) = #"v"
    andalso
      (case splitFirst "." (String.extract (t, 1, NONE)) of
           (ver, SOME rest) =>
             ver <> "" andalso allChars Char.isHexDigit ver
             andalso rest <> "" andalso allChars isUserinfoChar rest
         | (_, NONE) => false)

  fun orElse (NONE, f) = f ()
    | orElse (e, _) = e

  (* s[i, j) must be all digits. *)
  fun checkPort (s, i, j) =
    if i >= j then NONE
    else if Char.isDigit (String.sub (s, i)) then checkPort (s, i + 1, j)
    else SOME (BadPort i)

  (* The authority occupies s[off, off + size auth). *)
  fun checkAuthority (s, off, auth) =
    let
      val stop = off + String.size auth
      val (uiErr, hpOff) =
        case splitFirst "@" auth of
            (_, NONE) => (NONE, off)
          | (ui, SOME _) =>
              (scan (s, off, off + String.size ui, isUserinfoChar, BadUserinfo),
               off + String.size ui + 1)
      fun hostPort () =
        if hpOff < stop andalso String.sub (s, hpOff) = #"[" then
          let
            fun close i =
              if i >= stop then NONE
              else if String.sub (s, i) = #"]" then SOME i
              else close (i + 1)
          in
            case close hpOff of
                NONE => SOME (BadHost hpOff)
              | SOME i =>
                  let val lit = String.substring (s, hpOff + 1, i - hpOff - 1) in
                    if not (isIPv6 lit orelse isIPvFuture lit) then SOME (BadHost hpOff)
                    else if i + 1 >= stop then NONE
                    else if String.sub (s, i + 1) = #":" then checkPort (s, i + 2, stop)
                    else SOME (BadHost (i + 1))
                  end
          end
        else
          let
            fun colon i =
              if i >= stop then stop
              else if String.sub (s, i) = #":" then i
              else colon (i + 1)
            val c = colon hpOff
          in
            orElse (scan (s, hpOff, c, isRegNameChar, BadHost),
                    fn () => checkPort (s, c + 1, stop))
          end
    in
      orElse (uiErr, hostPort)
    end

  fun validate s =
    let
      val { scheme, authority, path, query, fragment } = parse s
      val afterScheme = case scheme of SOME x => String.size x + 1 | NONE => 0
      val pathStart =
        afterScheme + (case authority of SOME a => 2 + String.size a | NONE => 0)
      val pathEnd = pathStart + String.size path
      val queryEnd = pathEnd + (case query of SOME q => 1 + String.size q | NONE => 0)
      val n = String.size s
      (* path-noscheme: without a scheme the first segment has no ':' *)
      val (firstSeg, _) = splitFirst "/" path
      val schemeErr =
        if not (Option.isSome scheme) andalso not (Option.isSome authority)
           andalso Char.contains firstSeg #":"
        then SOME BadScheme else NONE
    in
      orElse (schemeErr, fn () =>
      orElse (case authority of
                  SOME a => checkAuthority (s, afterScheme + 2, a)
                | NONE => NONE, fn () =>
      orElse (scan (s, pathStart, pathEnd, isPathChar, BadPath), fn () =>
      orElse (if Option.isSome query
              then scan (s, pathEnd + 1, queryEnd, isQueryChar, BadQuery)
              else NONE, fn () =>
      if Option.isSome fragment
      then scan (s, queryEnd + 1, n, isQueryChar, BadFragment)
      else NONE))))
    end

  fun parseStrict s =
    case validate s of NONE => SOME (parse s) | SOME _ => NONE

  (* ---- Path and query editing ---- *)

  fun isSlash c = c = #"/"

  fun segments (u : uri) =
    let val p = #path u in
      if p = "" then []
      else
        List.map Percent.decode
          (String.fields isSlash
             (if String.isPrefix "/" p then String.extract (p, 1, NONE) else p))
    end

  fun withSegments (u : uri) segs =
    let
      val rooted = Option.isSome (#authority u) orelse String.isPrefix "/" (#path u)
      val joined = String.concatWith "/" (List.map Percent.encodePathSegment segs)
    in
      withPath u (if List.null segs then ""
                  else if rooted then "/" ^ joined
                  else joined)
    end

  fun appendSegment (u : uri) seg =
    let
      val p = #path u
      val enc = Percent.encodePathSegment seg
    in
      withPath u
        (if p = "" then (if Option.isSome (#authority u) then "/" ^ enc else enc)
         else if String.isSuffix "/" p then p ^ enc
         else p ^ "/" ^ enc)
    end

  (* The path without one trailing "/", except for "/" itself. *)
  fun dropTrailingSlash p =
    if String.size p > 1 andalso String.isSuffix "/" p
    then String.substring (p, 0, String.size p - 1) else p

  fun parent (u : uri) : uri =
    let val p = #path u in
      { scheme = #scheme u, authority = #authority u
      , path = if p = "" orelse p = "/" then p else rsplitSlash (dropTrailingSlash p)
      , query = NONE, fragment = NONE }
    end

  fun basename (u : uri) =
    let
      val p = dropTrailingSlash (#path u)
      val dir = rsplitSlash p
    in
      Percent.decode (String.extract (p, String.size dir, NONE))
    end

  fun extension u =
    let
      val b = basename u
      val n = String.size b
      fun lastDot i =
        if i < 0 then NONE
        else if String.sub (b, i) = #"." then SOME i
        else lastDot (i - 1)
    in
      case lastDot (n - 1) of
          SOME i => if i > 0 andalso i < n - 1
                    then SOME (String.extract (b, i + 1, NONE)) else NONE
        | NONE => NONE
    end

  fun withQueryParams u pairs =
    if List.null pairs then withoutQuery u else withQuery u (Query.build pairs)

  fun addParam (u : uri) pair =
    let val one = Query.build [pair] in
      withQuery u (case #query u of
                       NONE => one
                     | SOME "" => one
                     | SOME q => q ^ "&" ^ one)
    end

  fun setParam u pair = withQueryParams u (Query.set (queryParams u) pair)

  fun removeParam u key =
    let val q = queryParams u in
      if Query.member q key then withQueryParams u (Query.remove q key) else u
    end

  (* ---- Scheme-based normalization and comparison ---- *)

  fun stripLeadingZeros p =
    let
      val n = String.size p
      fun first i = if i < n - 1 andalso String.sub (p, i) = #"0" then first (i + 1) else i
    in
      String.extract (p, first 0, NONE)
    end

  fun canonicalPort auth =
    let val { userinfo, host, port } = splitAuthority auth in
      authorityToString
        { userinfo = userinfo, host = host
        , port = case port of
                     SOME p => if p <> "" andalso allDigits p
                               then SOME (stripLeadingZeros p) else SOME p
                   | NONE => NONE }
    end

  fun normalizeScheme ({ scheme, authority, path, query, fragment } : uri) : uri =
    let
      val u = normalize { scheme = scheme, authority = Option.map canonicalPort authority
                        , path = path, query = query, fragment = fragment }
      val slashScheme =
        case #scheme u of
            SOME sch => List.exists (fn x => x = sch) ["http", "https", "ws", "wss", "ftp"]
          | NONE => false
    in
      if #path u = "" andalso Option.isSome (#authority u) andalso slashScheme
      then withPath u "/" else u
    end

  fun equal (a : uri, b : uri) = a = b

  fun compareOpt (NONE, NONE) = EQUAL
    | compareOpt (NONE, SOME _) = LESS
    | compareOpt (SOME _, NONE) = GREATER
    | compareOpt (SOME a, SOME b) = String.compare (a : string, b)

  fun compare (a : uri, b : uri) =
    let
      fun andThen (EQUAL, f) = f ()
        | andThen (ord, _) = ord
    in
      andThen (compareOpt (#scheme a, #scheme b), fn () =>
      andThen (compareOpt (#authority a, #authority b), fn () =>
      andThen (String.compare (#path a, #path b), fn () =>
      andThen (compareOpt (#query a, #query b), fn () =>
      compareOpt (#fragment a, #fragment b)))))
    end

  fun equivalent (a, b) = normalizeScheme a = normalizeScheme b

  fun isAbsolute (u : uri) = Option.isSome (#scheme u)
  fun isRelativeRef (u : uri) = not (Option.isSome (#scheme u))
  fun hasAuthority (u : uri) = Option.isSome (#authority u)

  (* Bound last: these names are also record fields used in patterns above. *)
  val authority = authorityOf
  val userinfo = userinfoOf
  val host = hostOf
  val port = portOf
end
