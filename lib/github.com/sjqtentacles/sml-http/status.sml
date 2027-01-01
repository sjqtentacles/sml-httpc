(* status.sml *)

structure Status :> STATUS =
struct
  (* Phrases are those of RFC 9110 section 15 and of the IANA HTTP Status Code
     Registry (permanent entries); 418 keeps its RFC 2324 phrase. *)
  fun reason code =
    case code of
        100 => "Continue"
      | 101 => "Switching Protocols"
      | 102 => "Processing"
      | 103 => "Early Hints"
      | 200 => "OK"
      | 201 => "Created"
      | 202 => "Accepted"
      | 203 => "Non-Authoritative Information"
      | 204 => "No Content"
      | 205 => "Reset Content"
      | 206 => "Partial Content"
      | 207 => "Multi-Status"
      | 208 => "Already Reported"
      | 226 => "IM Used"
      | 300 => "Multiple Choices"
      | 301 => "Moved Permanently"
      | 302 => "Found"
      | 303 => "See Other"
      | 304 => "Not Modified"
      | 305 => "Use Proxy"
      | 307 => "Temporary Redirect"
      | 308 => "Permanent Redirect"
      | 400 => "Bad Request"
      | 401 => "Unauthorized"
      | 402 => "Payment Required"
      | 403 => "Forbidden"
      | 404 => "Not Found"
      | 405 => "Method Not Allowed"
      | 406 => "Not Acceptable"
      | 407 => "Proxy Authentication Required"
      | 408 => "Request Timeout"
      | 409 => "Conflict"
      | 410 => "Gone"
      | 411 => "Length Required"
      | 412 => "Precondition Failed"
      | 413 => "Content Too Large"
      | 414 => "URI Too Long"
      | 415 => "Unsupported Media Type"
      | 416 => "Range Not Satisfiable"
      | 417 => "Expectation Failed"
      | 418 => "I'm a teapot"
      | 421 => "Misdirected Request"
      | 422 => "Unprocessable Content"
      | 423 => "Locked"
      | 424 => "Failed Dependency"
      | 425 => "Too Early"
      | 426 => "Upgrade Required"
      | 428 => "Precondition Required"
      | 429 => "Too Many Requests"
      | 431 => "Request Header Fields Too Large"
      | 451 => "Unavailable For Legal Reasons"
      | 500 => "Internal Server Error"
      | 501 => "Not Implemented"
      | 502 => "Bad Gateway"
      | 503 => "Service Unavailable"
      | 504 => "Gateway Timeout"
      | 505 => "HTTP Version Not Supported"
      | 506 => "Variant Also Negotiates"
      | 507 => "Insufficient Storage"
      | 508 => "Loop Detected"
      | 510 => "Not Extended"
      | 511 => "Network Authentication Required"
      | _   => "Unknown"

  fun classOf code = if code >= 100 andalso code <= 599 then code div 100 else 0
  fun isInformational c = classOf c = 1
  fun isSuccess c = classOf c = 2
  fun isRedirect c = classOf c = 3
  fun isClientError c = classOf c = 4
  fun isServerError c = classOf c = 5

  fun line code = Int.toString code ^ " " ^ reason code

  fun isKnown code = reason code <> "Unknown"

  (* RFC 9110 15.1 *)
  fun isCacheableByDefault code =
    List.exists (fn c => c = code)
      [200, 203, 204, 206, 300, 301, 308, 404, 405, 410, 414, 501]

  fun allowsBody code =
    not (classOf code = 1 orelse code = 204 orelse code = 304)
end
