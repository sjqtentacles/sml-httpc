(* http.sig

   HTTP/1.1 message model (RFC 9110/9112) as pure values plus pure
   parse/serialize functions over strings. No sockets: a request is parsed
   from a complete byte string (head + body) and serialized back to one.

   Bodies are plain strings. Two framing helpers decode a body region given
   the headers: Content-Length and chunked transfer-coding (RFC 9112 7.1). *)

signature HTTP =
sig
  type request =
    { method  : string
    , target  : string          (* raw request-target, e.g. "/a?b=c" *)
    , version : string          (* e.g. "HTTP/1.1" *)
    , headers : Headers.headers
    , body    : string }

  type response =
    { version : string
    , status  : int
    , reason  : string
    , headers : Headers.headers
    , body    : string }

  (* Parse a complete request message: a start line, header lines and an empty
     line, then the body, which is taken verbatim (caller may re-frame via the
     helpers below). A line may end in CRLF or a bare LF. NONE if the empty line
     is missing, if the start line is not `token target HTTP/d.d`, or if a header
     name is not a token (so space before the colon and folded lines are
     rejected) or a value contains a bare CR or NUL.
     Spaces and horizontal tabs around a field value are removed (OWS, RFC 9110
     5.6.3) and nothing else is: a vertical tab or form feed at either end
     stays in the stored value, so `Transfer-Encoding: <VT>chunked` is not read
     as `chunked`. (Before the second feature round all of Char.isSpace was
     removed here and from the members of Transfer-Encoding and Content-Length
     in decodeBody.) *)
  val parseRequest  : string -> request option
  (* Parse a complete response message, with the same rules. The status code must
     be exactly three digits; the reason phrase may be empty. *)
  val parseResponse : string -> response option

  (* Serialize back to wire form (CRLF line endings). These trust their input: a
     CR or LF in a field is written as is and can add header lines. Use the
     checked versions below when any part comes from outside. *)
  val serializeRequest  : request -> string
  val serializeResponse : response -> string

  (* True if every part of the head is safe to serialize: valid method, target
     and version (or a status in 100-999 and a reason without CR, LF or NUL),
     and header fields that satisfy Headers.isValidName and isValidValue. *)
  val checkRequest  : request -> bool
  val checkResponse : response -> bool
  (* Serialize, or NONE if the check fails. *)
  val serializeRequestChecked  : request -> string option
  val serializeResponseChecked : response -> string option

  (* The request-target parsed as a URI (path/query extraction). *)
  val targetUri : request -> Uri.uri

  (* Constructors. `response` fills in the standard reason phrase and uses the
     headers as given: it does not add Content-Length. *)
  val response : int -> Headers.headers -> string -> response
  (* A simple text/plain response. *)
  val text     : int -> string -> response
  (* A 200 text/html response (Content-Type text/html; charset=utf-8 plus
     Content-Length). *)
  val html     : string -> response
  (* A 302 Found response carrying the given Location and an empty body
     (Content-Length: 0). *)
  val redirect : string -> response          (* redirect location *)
  (* A redirect with an explicit 3xx status code and Location. *)
  val redirectWith : int -> string -> response   (* redirectWith code location *)

  (* Request builders. The version defaults to "HTTP/1.1"; `target` is the raw
     request-target (path[?query]). `post`/`put` set Content-Length from the
     body. *)
  val get    : string -> request                 (* get target *)
  val delete : string -> request                 (* delete target *)
  val post   : string -> string -> request       (* post target body *)
  val put    : string -> string -> request       (* put target body *)

  (* Framing decoders, given headers and the raw bytes after the head.
     decodeBody returns the message body honoring Transfer-Encoding (which
     overrides Content-Length) or Content-Length; if neither is present the whole
     input is the body. All lines of a repeated field count. NONE if chunked is
     applied twice or is not the final transfer coding, if Content-Length values
     are invalid or differ, or if the body is incomplete. Codings other than
     chunked, such as gzip, are not undone. With only such codings the whole input
     is the body: a response then runs until the connection closes, but a server
     must reject such a request (RFC 9112 6.3). List members are trimmed of
     spaces and horizontal tabs only, so `<VT>chunked`, `chunked<FF>` and a
     Content-Length of `<FF>3` are refused. *)
  val decodeBody   : Headers.headers -> string -> string option
  (* Decode a complete chunked body, up to and including the empty line after
     the last chunk. Chunk extensions and trailer fields are dropped. This
     reader is lenient: a bare LF ends a line anywhere, and whatever follows
     the first ';' on a chunk-size line is ignored. For input that is not
     trusted use decodeChunkedFull, readRequest or Parser below. *)
  val decodeChunked : string -> string option
  (* Digits only, at most 2147483647; NONE otherwise. The bound is the same under
     MLton (32-bit Int) and Poly/ML (63-bit Int), and nothing raises Overflow. *)
  val parseContentLength : string -> int option
  (* The hex size on a chunk-size line, ignoring anything after ';'. Same bound. *)
  val parseChunkSize : string -> int option
  (* Encode a body as chunked transfer-coding. *)
  val encodeChunked : string -> string

  (* ================================================================
     Everything below was added after the functions above and leaves them
     unchanged. Where a function below is stricter or more lenient than its
     older counterpart, its comment says so.
     ================================================================ *)

  (* ---- Typed failures ---- *)

  (* Why a message was not accepted.
       Incomplete      the input ends before the message does; more bytes
                       could still make it valid
       BadStartLine    the request line or status line is malformed (method,
                       target, field count, or a reason phrase with NUL/CR)
       BadVersion      the version is not `HTTP/d.d`
       BadStatus       the status code is not exactly three digits
       BadHeaderName s a field line has no colon (s is the line) or its name
                       is not a token (s is the name), which covers space
                       before the colon and folded lines
       BadHeaderValue s the value of field s contains a bare CR or NUL
       BadFraming      Content-Length / Transfer-Encoding cannot be used to
                       find the body (see `framing`)
       BadChunk        malformed chunked coding
       TooLarge        a limit in `limits` was exceeded *)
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

  (* A short fixed English description, e.g. "bad header name: Host ". *)
  val errorToString : error -> string

  (* parseRequest / parseResponse with a reason for failure. They accept
     exactly the same inputs and return the same records. A complete line that
     is malformed is reported even when the empty line has not arrived yet, so
     cutting a valid message short always gives Incomplete. *)
  val parseRequestE  : string -> (request, error) result
  val parseResponseE : string -> (response, error) result

  (* ---- Message body length (RFC 9112 6.3) ---- *)

  (* How the body of a message is delimited.
       NoBody      there is no body (and no bytes belong to the message after
                   the head)
       Chunked     chunked is the final transfer coding
       Length n    exactly n bytes (n may be 0)
       UntilClose  a response whose body runs until the connection closes
       Invalid     the framing fields are unusable: chunked named twice or
                   not last, a request whose final transfer coding is not
                   chunked, Content-Length values that are not numbers or
                   that differ, or a Transfer-Encoding field in a message
                   whose version is below HTTP/1.1 (6.1: its framing is
                   faulty, with or without Content-Length; answer 400, or
                   drop the response, and close the connection)
     Members of both fields are trimmed of SP and HTAB only (RFC 9110 5.6.3),
     so `<VT>chunked` is not `chunked` and `<FF>3` is not a length.
     Transfer-Encoding overrides Content-Length (6.3 rule 3). A message with
     both is a common request-smuggling vector and a server may reject it
     (6.1): test for that with `hasBothFramingFields`. *)
  datatype framing = NoBody | Chunked | Length of int | UntilClose | Invalid

  (* Rules 3 to 6: a request without framing fields has no body. *)
  val requestFraming  : request -> framing
  (* Rules 1 to 8. The method of the request being answered is needed: a
     response to HEAD, a 2xx response to CONNECT, and any 1xx, 204 or 304
     response have no body whatever their fields say. *)
  val responseFraming : {requestMethod : string} -> response -> framing
  (* True if both Transfer-Encoding and Content-Length are present. *)
  val hasBothFramingFields : Headers.headers -> bool

  (* decodeBody with a reason for failure: Incomplete when the body is cut
     short, BadFraming for unusable fields, BadChunk for bad chunked coding.
     It differs from decodeBody only for chunked bodies, which are read with
     the stricter rules of decodeChunkedFull below (CRLF required, chunk
     extensions checked). Like decodeBody it is not given the version, so
     the HTTP/1.0 rule of `framing` is not applied here. *)
  val decodeBodyE : Headers.headers -> string -> (string, error) result

  (* ---- Chunked transfer coding (RFC 9112 7.1) ---- *)

  (* Decode a chunked body and keep what decodeChunked drops: the trailer
     fields, and `rest`, the bytes after the empty line that ends the body
     (the start of the next message on a persistent connection).
     Chunk extensions are checked against the grammar of 7.1.1
     (`;name`, `;name=token`, `;name="quoted"`, with optional whitespace
     around `;` and `=`), where decodeChunked ignores everything after the
     first ';'. So `4;a b` is rejected here and accepted there, and `4 ;a`
     is accepted here and rejected there. Inside a quoted extension value
     only HTAB, SP, visible characters and bytes above 127 may appear, also
     after a backslash (RFC 9110 5.6.4): a bare CR, NUL or other control
     character is BadChunk.
     Every line of the coding must end with CRLF, as the grammar of 7.1 says:
     the chunk-size line, the end of the chunk data, each trailer field and
     the final empty line. A bare LF there is BadChunk. (RFC 9112 2.2 lets a
     recipient take a bare LF as the end of the start line and of header
     fields; it says nothing of the kind for chunks, and a chunk-size line
     that two parties end in different places desynchronizes them.
     decodeChunked accepts a bare LF everywhere.) *)
  val decodeChunkedFull :
    string -> {body : string, trailers : Headers.headers, rest : string} option
  val decodeChunkedFullE :
    string -> ({body : string, trailers : Headers.headers, rest : string}, error) result

  (* encodeChunkedBy n body: chunks of at most n bytes each, then the last
     chunk. n < 1 means one chunk, which is what encodeChunked does. *)
  val encodeChunkedBy : int -> string -> string
  (* The same, with a trailer section. The fields are written unchecked, like
     the serializers above. *)
  val encodeChunkedWithTrailers : int -> string -> Headers.headers -> string

  (* ---- Reading one message from a buffer ---- *)

  (* Bounds for input that is not trusted.
       maxHeadBytes  the start line and header section, including the empty
                     line; also the longest chunk-size line and the longest
                     trailer section
       maxHeaders    field lines in the header section (and in the trailers)
       maxBody       bytes of decoded body *)
  type limits = {maxHeadBytes : int, maxHeaders : int, maxBody : int}
  (* 65536 bytes of head, 100 fields, 2147483647 bytes of body. *)
  val defaultLimits : limits
  (* 2147483647 for all three. *)
  val noLimits : limits

  (* Parse the head, find the body with requestFraming, and return the request
     with its decoded body together with the bytes that follow the message
     (parseRequest takes everything after the head as the body). The headers
     are returned as received; trailer fields of a chunked body are dropped.
     Err Incomplete means: call again with more bytes.
     The time taken is linear in the size of the input, whatever the number
     of chunks. `rest` is a new string, and a call starts again at the first
     byte: to read many messages from one buffer, or a message that arrives
     in many pieces, use Parser, which looks at each byte once. *)
  val readRequest  : limits -> string -> (request * string, error) result
  (* The same for a response. `eof` says that the peer has closed the
     connection, which is what ends an UntilClose body; with eof = false such
     a response is Incomplete. *)
  val readResponse : limits -> {requestMethod : string, eof : bool} -> string
                     -> (response * string, error) result

  (* ---- Incremental parser ---- *)

  (* A parser for one message that is fed the bytes as they arrive, in pieces
     of any size, and reports what it has recognised so far. It does no I/O.

     For every way of cutting the same input into pieces the events are the
     same, except that body data may be divided differently among BodyChunk
     events (their concatenation is the same).

     The work done is proportional to the bytes received, however small the
     pieces: an unfinished line is kept aside and is not read again when the
     next piece arrives. A limit below 0 counts as 0. *)
  structure Parser :
  sig
    type state
    datatype mode = Request | Response of {requestMethod : string}
    datatype event =
        RequestHead of request       (* body field is "" *)
      | ResponseHead of response     (* body field is "" *)
      | BodyChunk of string          (* decoded body bytes, never "" *)
      | Trailers of Headers.headers  (* only if the trailer section has fields *)
      | End                          (* the message is complete *)
      | Error of error               (* never Incomplete from feed *)

    val init : {limits : limits, expect : mode} -> state
    (* Events come in the order head, body chunks, trailers, End. After End,
       later bytes are kept (see `leftover`) and produce no events. After
       Error, later bytes are discarded and produce no events. *)
    val feed : state -> string -> state * event list
    (* The input has ended. [End] for an UntilClose body, [] if the message
       had already ended or failed, otherwise [Error Incomplete]. *)
    val finish : state -> event list
    (* True once End has been reported. *)
    val isDone : state -> bool
    (* The error that was reported, if any. *)
    val error : state -> error option
    (* Bytes received after the end of the message; "" before End. Feed them
       to a fresh parser to read the next message. The pieces fed after End
       are joined when this is called, not on every feed. *)
    val leftover : state -> string
  end

  (* ---- Request targets (RFC 9112 3.2, 3.3) ---- *)

  datatype target =
      Origin of {path : string, query : string option}   (* /p?q *)
    | Absolute of Uri.uri                                 (* http://h/p?q *)
    | Authority of string                                 (* h:443 (CONNECT) *)
    | Asterisk                                            (* * (OPTIONS) *)

  (* Classify a request-target by its shape alone. `host:digits` is read as
     authority-form (targetUri would take `host` for a scheme). An
     absolute-form target must be a valid RFC 3986 URI with a scheme and no
     fragment; an origin-form target must start with "/" and have no
     fragment. An `http` or `https` target must also have a host (RFC 9110
     4.2.1), so `http:` and `http:/x` are refused. NONE for anything else. *)
  val parseTarget : string -> target option
  (* parseTarget, then the method rules: authority-form only with CONNECT and
     CONNECT only with authority-form; "*" only with OPTIONS. *)
  val requestTarget : request -> target option
  (* True if the request has the Host fields it must have: exactly one in
     HTTP/1.1 and later, at most one in HTTP/1.0, each either empty or
     `host[:port]` (RFC 9112 3.2). A server answers 400 otherwise. A port,
     here and in an authority-form target, is one or more digits with a value
     of at most 65535. *)
  val hostOk : request -> bool
  (* The target URI of a request (RFC 9110 7.1, RFC 9112 3.3). An
     absolute-form target is the answer as it stands. Otherwise the scheme is
     the one given (the caller knows whether the connection is secured), the
     authority is the Host field, or the target itself for authority-form,
     and path and query come from an origin-form target (both are empty for
     "*" and for authority-form). NONE if requestTarget fails, or if the Host
     field is needed and is missing, repeated, empty or malformed.
     With an absolute-form target the Host field is not looked at, as RFC 9112
     3.2.2 requires of an origin server; call hostOk as well to refuse a
     request whose Host field is missing or malformed. *)
  val effectiveUri : {scheme : string} -> request -> Uri.uri option

  (* ---- Connection management (RFC 9110 7.6, 7.8; RFC 9112 9) ---- *)

  (* The members of the Connection field, lower-cased, over all its lines. *)
  val connectionTokens : Headers.headers -> string list
  (* Whether the connection stays open after this message (RFC 9112 9.3):
     no if `close` is listed; else yes for HTTP/1.1 and later; else yes for
     HTTP/1.0 only if `keep-alive` is listed and there is no Transfer-Encoding
     field (RFC 9112 6.1: such a message has faulty framing and the connection
     is closed after it); else no. *)
  val keepAlive : {version : string, headers : Headers.headers} -> bool
  (* The protocols of the Upgrade field, in order and as written, if the
     Connection field lists `upgrade`; [] otherwise (RFC 9110 7.8). *)
  val upgradeProtocols : request -> string list
  (* True for an HTTP/1.1 or later request with `Expect: 100-continue`
     (RFC 9110 10.1.1). *)
  val expectsContinue : request -> bool
  (* What an intermediary removes before forwarding (RFC 9110 7.6.1): the
     Connection field, every field it names, and Proxy-Connection, Keep-Alive,
     TE, Transfer-Encoding and Upgrade. If Transfer-Encoding was present,
     Content-Length is removed too (RFC 9112 6.3 rule 3: it must not be
     forwarded, since it does not describe the body). The result then has no
     framing field: set Content-Length or Transfer-Encoding for the body that
     is sent on. *)
  val stripHopByHop : Headers.headers -> Headers.headers
end
