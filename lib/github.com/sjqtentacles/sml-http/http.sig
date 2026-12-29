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
     rejected) or a value contains a bare CR or NUL. *)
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
     must reject such a request (RFC 9112 6.3). *)
  val decodeBody   : Headers.headers -> string -> string option
  (* Decode a complete chunked body, up to and including the empty line after
     the last chunk. Chunk extensions and trailer fields are dropped. *)
  val decodeChunked : string -> string option
  (* Digits only, at most 2147483647; NONE otherwise. The bound is the same under
     MLton (32-bit Int) and Poly/ML (63-bit Int), and nothing raises Overflow. *)
  val parseContentLength : string -> int option
  (* The hex size on a chunk-size line, ignoring anything after ';'. Same bound. *)
  val parseChunkSize : string -> int option
  (* Encode a body as chunked transfer-coding. *)
  val encodeChunked : string -> string
end
