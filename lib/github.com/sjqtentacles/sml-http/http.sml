(* http.sml *)

structure Http :> HTTP =
struct
  type request =
    { method : string, target : string, version : string
    , headers : Headers.headers, body : string }

  type response =
    { version : string, status : int, reason : string
    , headers : Headers.headers, body : string }

  val crlf = "\r\n"

  (* Read the line starting at index i, ended by CRLF or a bare LF. Returns the
     line without its terminator and the index after it; NONE if no terminator
     is left in s. *)
  fun readLine s i =
    let
      val n = String.size s
      fun find j =
        if j >= n then NONE
        else if String.sub (s, j) = #"\n" then SOME j
        else find (j + 1)
    in
      case find i of
          NONE => NONE
        | SOME j =>
            let val stop = if j > i andalso String.sub (s, j - 1) = #"\r" then j - 1 else j
            in SOME (String.substring (s, i, stop - i), j + 1) end
    end

  (* Lines from index i up to the first empty line, and the index after that
     empty line. NONE if there is no empty line. *)
  fun readSection s i =
    let
      fun loop i acc =
        case readLine s i of
            NONE => NONE
          | SOME ("", next) => SOME (List.rev acc, next)
          | SOME (l, next) => loop next (l :: acc)
    in
      loop i []
    end

  (* OWS = *( SP / HTAB ) (RFC 9110 5.6.3). Nothing else is removed from the
     ends of a field value or of a list member: VT and FF stay, so that
     `Transfer-Encoding: <VT>chunked` is not taken for `chunked`. *)
  fun isOws c = c = #" " orelse c = #"\t"

  fun trim s =
    Substring.string (Substring.dropr isOws (Substring.dropl isOws (Substring.full s)))

  (* Largest number accepted from untrusted input. It is the same on both
     compilers although MLton's Int is 32-bit and Poly/ML's is 63-bit. *)
  val maxNumber = 2147483647

  (* One or more digits and nothing else, in the given base. The bound is
     checked before multiplying, so this never raises Overflow. *)
  fun parseDigits base s =
    let
      fun digit c =
        if c >= #"0" andalso c <= #"9" then Char.ord c - Char.ord #"0"
        else if c >= #"a" andalso c <= #"f" then Char.ord c - Char.ord #"a" + 10
        else if c >= #"A" andalso c <= #"F" then Char.ord c - Char.ord #"A" + 10
        else base
      fun loop [] acc = SOME acc
        | loop (c :: cs) acc =
            let val d = digit c in
              if d >= base orelse acc > (maxNumber - d) div base then NONE
              else loop cs (acc * base + d)
            end
    in
      if s = "" then NONE else loop (String.explode s) 0
    end

  fun parseContentLength s = parseDigits 10 s

  (* status-code = 3DIGIT *)
  fun parseStatus s = if String.size s = 3 then parseDigits 10 s else NONE

  (* Parse "Name: value" -> (Name, value), trimming OWS around value. *)
  fun parseHeaderLine line =
    case Substring.position ":" (Substring.full line) of
        (k, rest) =>
          if Substring.isEmpty rest then NONE
          else
            let
              val name = Substring.string k
              val value = Substring.string (Substring.triml 1 rest)
            in
              if Headers.isValidName name andalso Headers.isValidValue value
              then SOME (name, trim value)
              else NONE
            end

  fun parseHeaderLines lines =
    let
      fun loop [] acc = SOME (Headers.fromList (List.rev acc))
        | loop (l :: ls) acc =
            (case parseHeaderLine l of
                 SOME kv => loop ls (kv :: acc)
               | NONE => NONE)
    in
      loop lines []
    end

  fun words3 line =
    (* split request/status line into exactly 3 fields, third may contain spaces *)
    case String.fields (fn c => c = #" ") line of
        (a :: b :: rest) => SOME (a, b, String.concatWith " " rest)
      | _ => NONE

  (* method = token (RFC 9110 9.1) *)
  val isValidMethod = Headers.isValidName

  (* Non-empty, with no whitespace or control characters. *)
  fun isValidTarget s =
    s <> "" andalso List.all (fn c => c > #" " andalso c <> #"\127") (String.explode s)

  (* HTTP-version = "HTTP/" DIGIT "." DIGIT *)
  fun isValidVersion s =
    String.size s = 8 andalso String.isPrefix "HTTP/" s
    andalso Char.isDigit (String.sub (s, 5))
    andalso String.sub (s, 6) = #"."
    andalso Char.isDigit (String.sub (s, 7))

  fun parseRequest s =
    case readSection s 0 of
        SOME (start :: rest, bodyStart) =>
          (case words3 start of
               SOME (method, target, version) =>
                 if isValidMethod method andalso isValidTarget target
                    andalso isValidVersion version
                 then
                   (case parseHeaderLines rest of
                        SOME hs => SOME { method = method, target = target,
                                          version = version, headers = hs,
                                          body = String.extract (s, bodyStart, NONE) }
                      | NONE => NONE)
                 else NONE
             | NONE => NONE)
      | _ => NONE

  fun parseResponse s =
    case readSection s 0 of
        SOME (start :: rest, bodyStart) =>
          (case words3 start of
               SOME (version, codeStr, reason) =>
                 if isValidVersion version andalso Headers.isValidValue reason
                 then
                   (case (parseStatus codeStr, parseHeaderLines rest) of
                        (SOME code, SOME hs) =>
                          SOME { version = version, status = code, reason = reason,
                                 headers = hs,
                                 body = String.extract (s, bodyStart, NONE) }
                      | _ => NONE)
                 else NONE
             | NONE => NONE)
      | _ => NONE

  fun renderHeaders hs =
    String.concat
      (List.map (fn (k, v) => k ^ ": " ^ v ^ crlf) (Headers.toList hs))

  fun serializeRequest ({ method, target, version, headers, body } : request) =
    String.concat
      [ method, " ", target, " ", version, crlf
      , renderHeaders headers
      , crlf
      , body ]

  fun serializeResponse ({ version, status, reason, headers, body } : response) =
    String.concat
      [ version, " ", Int.toString status, " ", reason, crlf
      , renderHeaders headers
      , crlf
      , body ]

  fun checkHeaders hs =
    List.all (fn (k, v) => Headers.isValidName k andalso Headers.isValidValue v)
             (Headers.toList hs)

  fun checkRequest ({ method, target, version, headers, ... } : request) =
    isValidMethod method andalso isValidTarget target
    andalso isValidVersion version andalso checkHeaders headers

  fun checkResponse ({ version, status, reason, headers, ... } : response) =
    isValidVersion version andalso status >= 100 andalso status <= 999
    andalso Headers.isValidValue reason andalso checkHeaders headers

  fun serializeRequestChecked r =
    if checkRequest r then SOME (serializeRequest r) else NONE

  fun serializeResponseChecked r =
    if checkResponse r then SOME (serializeResponse r) else NONE

  fun targetUri ({ target, ... } : request) = Uri.parse target

  fun response code headers body =
    { version = "HTTP/1.1", status = code, reason = Status.reason code
    , headers = headers, body = body }

  fun text code body =
    response code
      (Headers.fromList [("Content-Type", "text/plain; charset=utf-8"),
                         ("Content-Length", Int.toString (String.size body))])
      body

  fun html body =
    response 200
      (Headers.fromList [("Content-Type", "text/html; charset=utf-8"),
                         ("Content-Length", Int.toString (String.size body))])
      body

  fun redirectWith code location =
    response code (Headers.fromList [("Location", location), ("Content-Length", "0")]) ""

  fun redirect location = redirectWith 302 location

  fun request' method target headers body =
    { method = method, target = target, version = "HTTP/1.1"
    , headers = headers, body = body }

  fun get target = request' "GET" target Headers.empty ""
  fun delete target = request' "DELETE" target Headers.empty ""

  fun withBody method target body =
    request' method target
      (Headers.fromList [("Content-Length", Int.toString (String.size body))])
      body

  fun post target body = withBody "POST" target body
  fun put target body = withBody "PUT" target body

  (* ---- framing ---- *)

  (* chunk-size in hex, up to the first ';' (chunk extensions are ignored) *)
  fun parseChunkSize s = parseDigits 16 (hd (String.fields (fn c => c = #";") s))

  fun decodeChunked input =
    let
      val n = String.size input
      (* index after the line terminator that must sit at i *)
      fun lineEnd i =
        case readLine input i of
            SOME ("", next) => SOME next
          | _ => NONE
      (* the trailer section is checked, then dropped *)
      fun trailersOk i =
        case readSection input i of
            SOME (lines, _) => isSome (parseHeaderLines lines)
          | NONE => false
      fun loop i acc =
        case readLine input i of
            NONE => NONE
          | SOME (sizeLine, i1) =>
              (case parseChunkSize sizeLine of
                   NONE => NONE
                 | SOME 0 =>
                     if trailersOk i1 then SOME (String.concat (List.rev acc)) else NONE
                 | SOME size =>
                     if size > n - i1 then NONE
                     else
                       (case lineEnd (i1 + size) of
                            NONE => NONE
                          | SOME next =>
                              loop next (String.substring (input, i1, size) :: acc)))
    in
      loop 0 []
    end

  fun encodeChunked body =
    let
      val size = String.size body
      fun toHex 0 = "0"
        | toHex n =
            let
              fun go 0 acc = acc
                | go n acc = go (n div 16) (String.str (String.sub ("0123456789abcdef", n mod 16)) ^ acc)
            in go n "" end
    in
      if size = 0 then "0" ^ crlf ^ crlf
      else toHex size ^ crlf ^ body ^ crlf ^ "0" ^ crlf ^ crlf
    end

  (* Members of a comma-separated field value, over all lines of the field. *)
  fun listMembers headers name =
    List.map trim
      (List.concat (List.map (String.fields (fn c => c = #","))
                             (Headers.getAll headers name)))

  (* If chunked is the last transfer coding, applied once, decode it. If it is
     not among them, the body runs to the end of the connection. Any other
     mention of chunked is an error. *)
  fun decodeTransfer headers raw =
    let
      fun mentions t = String.isSubstring "chunked" t
      val codings = List.filter (fn t => t <> "")
        (List.map (String.map Char.toLower) (listMembers headers "Transfer-Encoding"))
    in
      case List.filter mentions codings of
          [] => SOME raw
        | [_] => if List.last codings = "chunked" then decodeChunked raw else NONE
        | _ => NONE
    end

  fun decodeBody headers raw =
    if Headers.has headers "Transfer-Encoding" then decodeTransfer headers raw
    else if Headers.has headers "Content-Length"
    then
      (case List.map parseContentLength (listMembers headers "Content-Length") of
           SOME len :: others =>
             if List.all (fn x => x = SOME len) others andalso len <= String.size raw
             then SOME (String.substring (raw, 0, len))
             else NONE
         | _ => NONE)
    else SOME raw

  (* ================================================================
     Additions. The only change they brought to the code above is `trim`,
     which used Char.isSpace and so also removed VT and FF.
     ================================================================ *)

  datatype error =
      Incomplete
    | BadStartLine
    | BadVersion
    | BadStatus
    | BadHeaderName of string
    | BadHeaderValue of string
    | BadFraming
    | BadChunk
    | TooLarge

  datatype ('a, 'e) result = Ok of 'a | Err of 'e

  fun errorToString e =
    case e of
        Incomplete => "incomplete message"
      | BadStartLine => "bad start line"
      | BadVersion => "bad HTTP version"
      | BadStatus => "bad status code"
      | BadHeaderName s => "bad header name: " ^ s
      | BadHeaderValue s => "bad value for header: " ^ s
      | BadFraming => "bad message framing"
      | BadChunk => "bad chunked coding"
      | TooLarge => "message too large"

  (* ---- head parsing with reasons ----
     These mirror parseHeaderLine, parseRequest and parseResponse above, test
     for test, so that they accept the same inputs. They differ in checking
     each line as soon as it is complete. *)

  fun headerLineE line =
    case Substring.position ":" (Substring.full line) of
        (k, rest) =>
          if Substring.isEmpty rest then Err (BadHeaderName line)
          else
            let
              val name = Substring.string k
              val value = Substring.string (Substring.triml 1 rest)
            in
              if not (Headers.isValidName name) then Err (BadHeaderName name)
              else if not (Headers.isValidValue value) then Err (BadHeaderValue name)
              else Ok (name, trim value)
            end

  (* Field lines from index i up to the empty line: the fields and the index
     after the empty line. *)
  fun fieldsE s i =
    let
      fun loop i acc =
        case readLine s i of
            NONE => Err Incomplete
          | SOME ("", next) => Ok (Headers.fromList (List.rev acc), next)
          | SOME (l, next) =>
              (case headerLineE l of
                   Ok kv => loop next (kv :: acc)
                 | Err e => Err e)
    in
      loop i []
    end

  (* request-line = method SP request-target SP HTTP-version *)
  fun requestLineE line =
    case words3 line of
        NONE => Err BadStartLine
      | SOME (method, target, version) =>
          if not (isValidMethod method andalso isValidTarget target)
          then Err BadStartLine
          else if not (isValidVersion version) then Err BadVersion
          else Ok (method, target, version)

  (* status-line = HTTP-version SP status-code SP [ reason-phrase ] *)
  fun statusLineE line =
    case words3 line of
        NONE => Err BadStartLine
      | SOME (version, codeStr, reason) =>
          if not (isValidVersion version) then Err BadVersion
          else
            (case parseStatus codeStr of
                 NONE => Err BadStatus
               | SOME code =>
                   if not (Headers.isValidValue reason) then Err BadStartLine
                   else Ok (version, code, reason))

  fun requestHeadE s : (request * int, error) result =
    case readLine s 0 of
        NONE => Err Incomplete
      | SOME (start, i) =>
          (case requestLineE start of
               Err e => Err e
             | Ok (method, target, version) =>
                 (case fieldsE s i of
                      Err e => Err e
                    | Ok (hs, next) =>
                        Ok ({ method = method, target = target, version = version
                            , headers = hs, body = "" }, next)))

  fun responseHeadE s : (response * int, error) result =
    case readLine s 0 of
        NONE => Err Incomplete
      | SOME (start, i) =>
          (case statusLineE start of
               Err e => Err e
             | Ok (version, code, reason) =>
                 (case fieldsE s i of
                      Err e => Err e
                    | Ok (hs, next) =>
                        Ok ({ version = version, status = code
                            , reason = reason, headers = hs, body = "" }
                           , next)))

  fun requestWithBody ({ method, target, version, headers, ... } : request) body : request =
    { method = method, target = target, version = version, headers = headers, body = body }

  fun responseWithBody ({ version, status, reason, headers, ... } : response) body : response =
    { version = version, status = status, reason = reason, headers = headers, body = body }

  fun parseRequestE s =
    case requestHeadE s of
        Ok (r, next) => Ok (requestWithBody r (String.extract (s, next, NONE)))
      | Err e => Err e

  fun parseResponseE s =
    case responseHeadE s of
        Ok (r, next) => Ok (responseWithBody r (String.extract (s, next, NONE)))
      | Err e => Err e

  (* ---- body length, RFC 9112 6.3 ---- *)

  datatype framing = NoBody | Chunked | Length of int | UntilClose | Invalid

  (* The Transfer-Encoding field, classified with the tests of decodeTransfer. *)
  datatype transfer = TNone | TChunked | TOther | TBad

  fun transferOf headers =
    if not (Headers.has headers "Transfer-Encoding") then TNone
    else
      let
        fun mentions t = String.isSubstring "chunked" t
        val codings = List.filter (fn t => t <> "")
          (List.map (String.map Char.toLower) (listMembers headers "Transfer-Encoding"))
      in
        case List.filter mentions codings of
            [] => TOther
          | [_] => if List.last codings = "chunked" then TChunked else TBad
          | _ => TBad
      end

  (* NONE if absent, SOME NONE if unusable; the tests of decodeBody. *)
  fun contentLengthOf headers =
    if not (Headers.has headers "Content-Length") then NONE
    else
      (case List.map parseContentLength (listMembers headers "Content-Length") of
           SOME len :: others =>
             if List.all (fn x => x = SOME len) others then SOME (SOME len)
             else SOME NONE
         | _ => SOME NONE)

  fun versionNumber v =
    if isValidVersion v
    then SOME (Char.ord (String.sub (v, 5)) - 48, Char.ord (String.sub (v, 7)) - 48)
    else NONE

  fun atLeast11 v =
    case versionNumber v of
        SOME (major, minor) => major > 1 orelse (major = 1 andalso minor >= 1)
      | NONE => false

  (* RFC 9112 6.1: Transfer-Encoding was added in HTTP/1.1. In a message of
     an earlier version its framing is faulty, with or without
     Content-Length. *)
  fun messageFraming isRequest version headers =
    case transferOf headers of
        TNone =>
          (case contentLengthOf headers of
               NONE => if isRequest then NoBody else UntilClose
             | SOME NONE => Invalid
             | SOME (SOME n) => Length n)
      | t =>
          if not (atLeast11 version) then Invalid
          else
            (case t of
                 TChunked => Chunked
               | TOther => if isRequest then Invalid else UntilClose
               | _ => Invalid)

  fun requestFraming ({ version, headers, ... } : request) =
    messageFraming true version headers

  fun responseFraming { requestMethod } ({ version, status, headers, ... } : response) =
    if requestMethod = "HEAD" orelse Status.isInformational status
       orelse status = 204 orelse status = 304
    then NoBody
    else if requestMethod = "CONNECT" andalso Status.isSuccess status then NoBody
    else messageFraming false version headers

  fun hasBothFramingFields headers =
    Headers.has headers "Transfer-Encoding" andalso Headers.has headers "Content-Length"

  (* ---- chunked coding ---- *)

  fun toHex n =
    let
      fun go 0 acc = acc
        | go n acc = go (n div 16) (String.str (String.sub ("0123456789abcdef", n mod 16)) ^ acc)
    in
      if n <= 0 then "0" else go n ""
    end

  fun encodeChunkedWithTrailers n body trailers =
    let
      val size = String.size body
      val step = if n < 1 then size else n
      fun chunks i acc =
        if i >= size then List.rev acc
        else
          let val k = Int.min (step, size - i)
          in chunks (i + k)
                    (crlf :: String.substring (body, i, k) :: crlf :: toHex k :: acc)
          end
    in
      String.concat (chunks 0 [] @ ["0", crlf, renderHeaders trailers, crlf])
    end

  fun encodeChunkedBy n body = encodeChunkedWithTrailers n body Headers.empty

  fun isBws c = c = #" " orelse c = #"\t"
  fun skipBws cs =
    case cs of
        [] => []
      | c :: rest => if isBws c then skipBws rest else cs

  fun takeToken cs =
    let
      fun loop acc [] = (List.rev acc, [])
        | loop acc (c :: rest) =
            if Headers.isToken (String.str c) then loop (c :: acc) rest
            else (List.rev acc, c :: rest)
    in
      loop [] cs
    end

  (* chunk-ext = *( BWS ";" BWS chunk-ext-name [ BWS "=" BWS chunk-ext-val ] )
     chunk-ext-val = token / quoted-string       (RFC 9112 7.1.1) *)
  fun extOk cs =
    case cs of
        [] => true
      | _ => (case skipBws cs of
                  #";" :: rest => extName (skipBws rest)
                | _ => false)
  and extName cs =
    case takeToken cs of
        ([], _) => false
      | (_, []) => true
      | (_, rest) =>
          (case skipBws rest of
               #"=" :: r => extValue (skipBws r)
             | #";" :: _ => extOk rest
             | _ => false)
  and extValue cs =
    case cs of
        #"\"" :: rest => extQuoted rest
      | _ => (case takeToken cs of
                  ([], _) => false
                | (_, rest) => extOk rest)
  (* quoted-string = DQUOTE *( qdtext / quoted-pair ) DQUOTE   (RFC 9110 5.6.4)
     Inside it only HTAB, SP, visible characters and obs-text may appear,
     escaped or not: a bare CR, NUL or any other control character makes the
     line invalid (RFC 9112 2.2). *)
  and extQuoted cs =
    case cs of
        [] => false
      | #"\\" :: c :: rest => quotable c andalso extQuoted rest
      | #"\"" :: rest => extOk rest
      | c :: rest => quotable c andalso extQuoted rest
  and quotable c = c = #"\t" orelse (c >= #" " andalso c <> #"\127")

  (* chunk-size [ chunk-ext ], the line without its terminator *)
  fun chunkHeader line =
    let
      val (digits, rest) = Substring.splitl Char.isHexDigit (Substring.full line)
    in
      if extOk (Substring.explode rest) then parseDigits 16 (Substring.string digits)
      else NONE
    end

  (* ---- limits and the incremental parser ---- *)

  type limits = {maxHeadBytes : int, maxHeaders : int, maxBody : int}
  val defaultLimits : limits =
    {maxHeadBytes = 65536, maxHeaders = 100, maxBody = maxNumber}
  val noLimits : limits =
    {maxHeadBytes = maxNumber, maxHeaders = maxNumber, maxBody = maxNumber}

  structure Parser =
  struct
    datatype mode = Request | Response of {requestMethod : string}
    datatype event =
        RequestHead of request
      | ResponseHead of response
      | BodyChunk of string
      | Trailers of Headers.headers
      | End
      | Error of error

    (* The start line, once it has been read. *)
    datatype start =
        NoStart
      | ReqStart of string * string * string
      | RespStart of string * int * string

    datatype phase =
        Head of start        (* in the start line or the header section *)
      | Body of int          (* bytes of a Content-Length body still to come *)
      | Close                (* body until the connection closes *)
      | ChunkSize            (* in a chunk-size line *)
      | ChunkData of int     (* bytes of this chunk still to come *)
      | ChunkEnd of bool     (* at the CRLF after chunk data; true once CR is read *)
      | Trailer              (* in the trailer section *)
      | Done
      | Failed of error

    (* No received byte is looked at twice. The state holds only what a later
       piece can still change:
         got     body bytes accepted so far
         part    the pieces of the line that is not complete yet, newest first
         used    bytes read so far of the current section (the head, the
                 trailer section, or one chunk-size line), which maxHeadBytes
                 bounds
         fields  the field lines of the current section, newest first
         rest    after End: the bytes that followed the message, newest first *)
    type state =
      { limits : limits, mode : mode, phase : phase, got : int
      , part : string list, used : int
      , fields : (string * string) list, rest : string list }

    fun start limits mode phase : state =
      { limits = limits, mode = mode, phase = phase, got = 0
      , part = [], used = 0, fields = [], rest = [] }

    fun init {limits, expect} = start limits expect (Head NoStart)

    (* What looking for the end of a line gave. *)
    datatype scan =
        Line of string * int * int   (* the line without its LF, the index after
                                        the LF, and `used` after it *)
      | More of string list * int    (* no LF yet: the new part and used *)
      | Over                         (* the section is longer than maxHeadBytes *)

    (* A line ended by CRLF or by a bare LF (RFC 9112 2.2). *)
    fun lenientLine raw =
      let val k = String.size raw
      in if k > 0 andalso String.sub (raw, k - 1) = #"\r"
         then String.substring (raw, 0, k - 1) else raw
      end

    (* A line that must end with CRLF (chunked framing, RFC 9112 7.1). *)
    fun strictLine raw =
      let val k = String.size raw
      in if k > 0 andalso String.sub (raw, k - 1) = #"\r"
         then SOME (String.substring (raw, 0, k - 1)) else NONE
      end

    fun feed (st0 as {limits, mode, phase, got, part, used, fields, rest} : state) piece =
      let
        val {maxHeadBytes, maxHeaders, maxBody} = limits
        val len = String.size piece

        fun mk phase got part used fields rest evs : state * event list =
          ({ limits = limits, mode = mode, phase = phase, got = got
           , part = part, used = used, fields = fields, rest = rest }
           , List.rev evs)
        (* stop between two elements, with no line in progress *)
        fun stop phase got evs = mk phase got [] 0 [] [] evs
        fun fail e evs = mk (Failed e) 0 [] 0 [] [] (Error e :: evs)
        fun slice (i, k) =
          if i = 0 andalso k = len then piece else String.substring (piece, i, k)
        (* the message ends before index i *)
        fun finished i evs =
          mk Done 0 [] 0 [] (if i < len then [slice (i, len - i)] else []) (End :: evs)

        fun findLf j stopAt =
          if j >= stopAt then ~1
          else if String.sub (piece, j) = #"\n" then j
          else findLf (j + 1) stopAt

        (* The rest of the current line, from index i. Only the first
           maxHeadBytes bytes of a section are searched for its line ends, so
           the outcome depends on the bytes received and not on how they were
           cut into pieces. *)
        fun nextLine i part used =
          let
            val room = Int.max (maxHeadBytes - used, 0)
            val avail = len - i
            val stopAt = if room < avail then i + room else len
            val j = findLf i stopAt
          in
            if j < 0 then
              if avail > room then Over
              else More (if avail = 0 then part else slice (i, avail) :: part, used + avail)
            else
              let val seg = slice (i, j - i)
              in Line ( case part of [] => seg | _ => String.concat (List.rev (seg :: part))
                      , j + 1, used + (j - i + 1) )
              end
          end

        fun afterHead fr i evs =
          case fr of
              NoBody => finished i evs
            | Length 0 => finished i evs
            | Length n => if n > maxBody then fail TooLarge evs else go (Body n) i 0 [] 0 [] evs
            | Chunked => go ChunkSize i 0 [] 0 [] evs
            | UntilClose => go Close i 0 [] 0 [] evs
            | Invalid => fail BadFraming evs

        and headDone st fields i evs =
          let val hs = Headers.fromList (List.rev fields) in
            if Headers.size hs > maxHeaders then fail TooLarge evs
            else
              case (st, mode) of
                  (ReqStart (method, target, version), _) =>
                    let val r = { method = method, target = target, version = version
                                , headers = hs, body = "" }
                    in afterHead (requestFraming r) i (RequestHead r :: evs) end
                | (RespStart (version, code, reason), Response m) =>
                    let val r = { version = version, status = code, reason = reason
                                , headers = hs, body = "" }
                    in afterHead (responseFraming m r) i (ResponseHead r :: evs) end
                | _ => fail BadStartLine evs
          end

        (* i: index into piece of the first byte not yet consumed *)
        and go phase i got part used fields evs =
          case phase of
              Head st =>
                (case nextLine i part used of
                     Over => fail TooLarge evs
                   | More (part, used) => mk phase got part used fields [] evs
                   | Line (raw, next, used) =>
                       let val line = lenientLine raw in
                         case st of
                             NoStart =>
                               (case mode of
                                    Request =>
                                      (case requestLineE line of
                                           Ok x => go (Head (ReqStart x)) next got [] used [] evs
                                         | Err e => fail e evs)
                                  | Response _ =>
                                      (case statusLineE line of
                                           Ok x => go (Head (RespStart x)) next got [] used [] evs
                                         | Err e => fail e evs))
                           | _ =>
                               if line = "" then headDone st fields next evs
                               else
                                 (case headerLineE line of
                                      Ok kv => go phase next got [] used (kv :: fields) evs
                                    | Err e => fail e evs)
                       end)
            | Body n =>
                if i >= len then stop phase got evs
                else
                  let val k = Int.min (n, len - i)
                      val evs = BodyChunk (slice (i, k)) :: evs
                  in
                    if k = n then finished (i + k) evs
                    else stop (Body (n - k)) got evs
                  end
            | Close =>
                let val avail = len - i in
                  if avail = 0 then stop phase got evs
                  else if avail > maxBody - got then
                    let val k = Int.max (maxBody - got, 0)
                    in fail TooLarge (if k = 0 then evs else BodyChunk (slice (i, k)) :: evs)
                    end
                  else stop Close (got + avail) (BodyChunk (slice (i, avail)) :: evs)
                end
            | ChunkSize =>
                (case nextLine i part used of
                     Over => fail TooLarge evs
                   | More (part, used) => mk phase got part used [] [] evs
                   | Line (raw, next, _) =>
                       (case strictLine raw of
                            NONE => fail BadChunk evs
                          | SOME line =>
                              (case chunkHeader line of
                                   NONE => fail BadChunk evs
                                 | SOME 0 => go Trailer next got [] 0 [] evs
                                 | SOME n =>
                                     if n > maxBody - got then fail TooLarge evs
                                     else go (ChunkData n) next (got + n) [] 0 [] evs)))
            | ChunkData n =>
                if i >= len then stop phase got evs
                else
                  let val k = Int.min (n, len - i)
                      val evs = BodyChunk (slice (i, k)) :: evs
                  in
                    if k = n then go (ChunkEnd false) (i + k) got [] 0 [] evs
                    else stop (ChunkData (n - k)) got evs
                  end
            | ChunkEnd cr =>
                if i >= len then stop phase got evs
                else if cr then
                  if String.sub (piece, i) = #"\n" then go ChunkSize (i + 1) got [] 0 [] evs
                  else fail BadChunk evs
                else if String.sub (piece, i) = #"\r" then go (ChunkEnd true) (i + 1) got [] 0 [] evs
                else fail BadChunk evs
            | Trailer =>
                (case nextLine i part used of
                     Over => fail TooLarge evs
                   | More (part, used) => mk phase got part used fields [] evs
                   | Line (raw, next, used) =>
                       (case strictLine raw of
                            NONE => fail BadChunk evs
                          | SOME "" =>
                              let val hs = Headers.fromList (List.rev fields) in
                                if Headers.size hs > maxHeaders then fail TooLarge evs
                                else finished next
                                       (if Headers.size hs = 0 then evs else Trailers hs :: evs)
                              end
                          | SOME line =>
                              (case headerLineE line of
                                   Ok kv => go phase next got [] used (kv :: fields) evs
                                 | Err e => fail e evs)))
            | Done => mk Done got [] 0 [] (if i < len then slice (i, len - i) :: rest else rest) evs
            | Failed _ => (st0, List.rev evs)
      in
        go phase 0 got part used fields []
      end

    fun finish ({phase, ...} : state) =
      case phase of
          Done => []
        | Failed _ => []
        | Close => [End]
        | _ => [Error Incomplete]

    fun isDone ({phase, ...} : state) = case phase of Done => true | _ => false
    fun error ({phase, ...} : state) = case phase of Failed e => SOME e | _ => NONE
    fun leftover ({phase, rest, ...} : state) =
      case phase of
          Done => (case rest of [s] => s | _ => String.concat (List.rev rest))
        | _ => ""
  end

  (* Run the parser over one buffer and gather what it reports. *)
  fun runParser st input eof =
    let
      val (st, evs) = Parser.feed st input
      val evs = if eof then evs @ Parser.finish st else evs
      fun gather [] acc = acc
        | gather (ev :: rest) (acc as {req, resp, body, trailers, ended, err}) =
            gather rest
              (case ev of
                   Parser.RequestHead r => {req = SOME r, resp = resp, body = body, trailers = trailers, ended = ended, err = err}
                 | Parser.ResponseHead r => {req = req, resp = SOME r, body = body, trailers = trailers, ended = ended, err = err}
                 | Parser.BodyChunk b => {req = req, resp = resp, body = b :: body, trailers = trailers, ended = ended, err = err}
                 | Parser.Trailers t => {req = req, resp = resp, body = body, trailers = t, ended = ended, err = err}
                 | Parser.End => {req = req, resp = resp, body = body, trailers = trailers, ended = true, err = err}
                 | Parser.Error e => {req = req, resp = resp, body = body, trailers = trailers, ended = ended, err = SOME e})
      val {req, resp, body, trailers, ended, err} =
        gather evs {req = NONE, resp = NONE, body = [], trailers = Headers.empty,
                    ended = false, err = NONE}
    in
      case err of
          SOME e => Err e
        | NONE =>
            if ended
            then Ok {req = req, resp = resp, body = String.concat (List.rev body),
                     trailers = trailers, rest = Parser.leftover st}
            else Err Incomplete
    end

  fun readRequest limits input =
    case runParser (Parser.init {limits = limits, expect = Parser.Request}) input false of
        Ok {req = SOME r, body, rest, ...} => Ok (requestWithBody r body, rest)
      | Ok _ => Err Incomplete
      | Err e => Err e

  fun readResponse limits {requestMethod, eof} input =
    case runParser (Parser.init {limits = limits,
                                 expect = Parser.Response {requestMethod = requestMethod}})
                   input eof of
        Ok {resp = SOME r, body, rest, ...} => Ok (responseWithBody r body, rest)
      | Ok _ => Err Incomplete
      | Err e => Err e

  fun decodeChunkedFullE input =
    case runParser (Parser.start noLimits Parser.Request Parser.ChunkSize) input false of
        Ok {body, trailers, rest, ...} => Ok {body = body, trailers = trailers, rest = rest}
      | Err e => Err e

  fun decodeChunkedFull input =
    case decodeChunkedFullE input of Ok r => SOME r | Err _ => NONE

  fun decodeBodyE headers raw =
    case transferOf headers of
        TOther => Ok raw
      | TBad => Err BadFraming
      | TChunked =>
          (case decodeChunkedFullE raw of Ok {body, ...} => Ok body | Err e => Err e)
      | TNone =>
          (case contentLengthOf headers of
               NONE => Ok raw
             | SOME NONE => Err BadFraming
             | SOME (SOME len) =>
                 if len <= String.size raw then Ok (String.substring (raw, 0, len))
                 else Err Incomplete)

  (* ---- request targets ---- *)

  datatype target =
      Origin of {path : string, query : string option}
    | Absolute of Uri.uri
    | Authority of string
    | Asterisk

  (* `host[:port]` with nothing else, checked with the RFC 3986 grammar. When
     needPort is set the port must be there and have at least one digit. *)
  (* One or more digits with a value of at most 65535. *)
  fun portOk p =
    let
      val digits = Substring.dropl (fn c => c = #"0") (Substring.full p)
    in
      p <> "" andalso List.all Char.isDigit (String.explode p)
      andalso Substring.size digits <= 5
      andalso (case parseDigits 10 ("0" ^ Substring.string digits) of
                   SOME n => n <= 65535
                 | NONE => false)
    end

  fun isHostPort needPort s =
    s <> ""
    andalso not (List.exists (fn c => Char.contains "/?#@" c) (String.explode s))
    andalso
      (case Uri.parseStrict ("//" ^ s) of
           NONE => false
         | SOME u =>
             (case Uri.authority u of
                  NONE => false
                | SOME {host, port, ...} =>
                    host <> "" andalso
                    (case port of
                         NONE => not needPort
                       | SOME p => portOk p)))

  (* RFC 9110 4.2.1, 4.2.2: an http or https URI with an empty host is
     invalid and must be rejected. *)
  fun needsHost scheme =
    case Option.map (String.map Char.toLower) scheme of
        SOME "http" => true
      | SOME "https" => true
      | _ => false

  fun emptyHost u =
    case Uri.authority u of
        NONE => true
      | SOME {host, ...} => host = ""

  fun parseTarget s =
    if s = "*" then SOME Asterisk
    else if not (isValidTarget s) then NONE
    else if String.sub (s, 0) = #"/" then
      if Char.contains s #"#" then NONE
      else
        let val (p, q) = Substring.splitl (fn c => c <> #"?") (Substring.full s)
        in SOME (Origin { path = Substring.string p
                        , query = if Substring.isEmpty q then NONE
                                  else SOME (Substring.string (Substring.triml 1 q)) })
        end
    else if isHostPort true s then SOME (Authority s)
    else
      (case Uri.parseStrict s of
           SOME u =>
             if isSome (#scheme u) andalso not (isSome (#fragment u))
                andalso not (needsHost (#scheme u) andalso emptyHost u)
             then SOME (Absolute u) else NONE
         | NONE => NONE)

  fun requestTarget ({ method, target, ... } : request) =
    case parseTarget target of
        NONE => NONE
      | SOME t =>
          (case t of
               Authority _ => if method = "CONNECT" then SOME t else NONE
             | Asterisk => if method = "OPTIONS" then SOME t else NONE
             | _ => if method = "CONNECT" then NONE else SOME t)

  fun hostOk ({ version, headers, ... } : request) =
    let
      fun ok h = h = "" orelse isHostPort false h
    in
      case Headers.getAll headers "Host" of
          [] => not (atLeast11 version)
        | [h] => ok h
        | _ => false
    end

  fun effectiveUri { scheme } (req as { headers, ... } : request) =
    let
      fun withHost path query =
        case Headers.getAll headers "Host" of
            [h] =>
              if isHostPort false h
              then SOME { scheme = SOME scheme, authority = SOME h, path = path
                        , query = query, fragment = NONE }
              else NONE
          | _ => NONE
    in
      case requestTarget req of
          NONE => NONE
        | SOME (Absolute u) => SOME u
        | SOME (Authority a) =>
            SOME { scheme = SOME scheme, authority = SOME a, path = ""
                 , query = NONE, fragment = NONE }
        | SOME Asterisk => withHost "" NONE
        | SOME (Origin { path, query }) => withHost path query
    end

  (* ---- connection management ---- *)

  fun lower s = String.map Char.toLower s

  fun connectionTokens headers = List.map lower (Headers.getList headers "Connection")

  fun keepAlive { version, headers } =
    let
      val tokens = connectionTokens headers
      fun listed t = List.exists (fn x => x = t) tokens
    in
      if listed "close" then false
      else if atLeast11 version then true
      (* RFC 9112 6.1: an HTTP/1.0 message with Transfer-Encoding has faulty
         framing and the connection is closed after it. *)
      else if Headers.has headers "Transfer-Encoding" then false
      else version = "HTTP/1.0" andalso listed "keep-alive"
    end

  fun upgradeProtocols ({ headers, ... } : request) =
    if List.exists (fn t => t = "upgrade") (connectionTokens headers)
    then Headers.getList headers "Upgrade"
    else []

  fun expectsContinue ({ version, headers, ... } : request) =
    atLeast11 version
    andalso List.exists (fn t => lower t = "100-continue") (Headers.getList headers "Expect")

  fun stripHopByHop headers =
    let
      val gone = "connection" :: "proxy-connection" :: "keep-alive" :: "te"
                 :: "transfer-encoding" :: "upgrade" :: connectionTokens headers
      (* RFC 9112 6.3 rule 3: a Content-Length received together with
         Transfer-Encoding must be removed before the message is forwarded. *)
      val gone = if Headers.has headers "Transfer-Encoding"
                 then "content-length" :: gone else gone
    in
      Headers.filter (fn (k, _) => not (List.exists (fn g => g = lower k) gone)) headers
    end
end
