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

  fun trim s =
    Substring.string (Substring.dropr Char.isSpace (Substring.dropl Char.isSpace (Substring.full s)))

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
end
