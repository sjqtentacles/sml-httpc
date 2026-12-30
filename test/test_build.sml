(* test_build.sml -- buildRequest: origin-form target, Host derivation, default
   ports, Content-Length insertion, and header passthrough. *)

structure BuildTests =
struct
  open Harness

  fun run () =
    let
      val () = section "buildRequest"

      val r1 = Httpc.buildRequest
        {method="GET", url="http://example.com/path?x=1", headers=[("Accept","*/*")], body=""}
      val () = checkString "GET hostport (default 80)" ("example.com:80", #hostport r1)
      val () = checkString "GET bytes (origin-form + Host)"
        ("GET /path?x=1 HTTP/1.1\r\nHost: example.com\r\nAccept: */*\r\n\r\n", #bytes r1)

      val r2 = Httpc.buildRequest
        {method="POST", url="https://api.test:8443/v1/items", headers=[], body="hello"}
      val () = checkString "POST hostport (explicit port)" ("api.test:8443", #hostport r2)
      val () = checkString "POST bytes (Host:port + Content-Length)"
        ("POST /v1/items HTTP/1.1\r\nHost: api.test:8443\r\nContent-Length: 5\r\n\r\nhello", #bytes r2)

      val () = section "buildRequest defaults + edge cases"
      val r3 = Httpc.buildRequest {method="GET", url="https://h/", headers=[], body=""}
      val () = checkString "https default port 443" ("h:443", #hostport r3)

      (* empty path -> "/" *)
      val r4 = Httpc.buildRequest {method="GET", url="http://h", headers=[], body=""}
      val () = checkString "empty path becomes /"
        ("GET / HTTP/1.1\r\nHost: h\r\n\r\n", #bytes r4)

      (* userinfo stripped from Host and hostport *)
      val r5 = Httpc.buildRequest {method="GET", url="http://user:pw@h:81/p", headers=[], body=""}
      val () = checkString "userinfo stripped from hostport" ("h:81", #hostport r5)
      val () = checkString "userinfo stripped from Host header"
        ("GET /p HTTP/1.1\r\nHost: h:81\r\n\r\n", #bytes r5)

      (* caller-supplied Host is not duplicated *)
      val r6 = Httpc.buildRequest
        {method="GET", url="http://h/p", headers=[("Host","override")], body=""}
      val () = checkString "caller Host respected"
        ("GET /p HTTP/1.1\r\nHost: override\r\n\r\n", #bytes r6)

      (* caller Content-Length not overridden, no auto CL when TE present *)
      val r7 = Httpc.buildRequest
        {method="POST", url="http://h/p", headers=[("Transfer-Encoding","chunked")], body="x"}
      val () = check "no auto Content-Length when Transfer-Encoding set"
        (not (String.isSubstring "Content-Length" (#bytes r7)))

      val () = checkRaises "no authority raises"
        (fn () => Httpc.buildRequest {method="GET", url="/relative/only", headers=[], body=""})

      val () = section "buildRequest host, port and scheme"
      fun built u =
        (let val {hostport, bytes} = Httpc.buildRequest {method="GET", url=u, headers=[], body=""}
         in hostport ^ " | " ^ bytes end) handle Httpc.Httpc _ => "Httpc"
      fun expect (u, hostport, host) =
        checkString u (hostport ^ " | GET /p HTTP/1.1\r\nHost: " ^ host ^ "\r\n\r\n", built u)
      val () = expect ("http://h:/p", "h:80", "h")
      val () = expect ("https://[::1]:/p", "[::1]:443", "[::1]")
      val () = expect ("HTTP://[::1]:8080/p", "[::1]:8080", "[::1]:8080")
      val () = expect ("http://a@b@h/p", "h:80", "h")
      val () = expect ("//h/p", "h:80", "h")
      val () = expect ("http://h:1/p", "h:1", "h:1")
      val () = expect ("http://h:65535/p", "h:65535", "h:65535")
      val () = List.app (fn u => checkString ("rejects " ^ u) ("Httpc", built u))
        ["http:///p", "http://:80/p", "http://u@/p", "http://[]/p", "http://h:abc/p",
         "http://h:0/p", "http://h:65536/p", "http://h:-1/p", "http://h:80x/p",
         "http://h:99999999999999999999/p", "http://::1/p", "http://[::1]x/p",
         "http://[::1/p", "ftp://h/p"]

      val () = section "buildRequest rejects parts that would split the request"
      fun rejects name (m, u, h) =
        check name ((ignore (Httpc.buildRequest {method=m, url=u, headers=h, body=""}); false)
                    handle Httpc.Httpc _ => true)
      val ok = "http://h/a"
      val () = rejects "CRLF in path" ("GET", "http://h/a\r\nX: 1", [])
      val () = rejects "space in path" ("GET", "http://h/a b", [])
      val () = rejects "NUL in path" ("GET", "http://h/a\000", [])
      val () = rejects "DEL in path" ("GET", "http://h/a\127", [])
      val () = rejects "LF in query" ("GET", "http://h/a?x\ny", [])
      val () = rejects "space in query" ("GET", "http://h/a?x y", [])
      val () = rejects "CRLF in host" ("GET", "http://h\r\nX: 1/a", [])
      val () = rejects "CRLF in host with caller Host" ("GET", "http://h\r\nX: 1/a", [("Host", "h")])
      val () = rejects "space in method" ("GET /x", ok, [])
      val () = rejects "empty method" ("", ok, [])
      val () = rejects "space in header name" ("GET", ok, [("A b", "c")])
      val () = rejects "colon in header name" ("GET", ok, [("A:", "c")])
      val () = rejects "empty header name" ("GET", ok, [("", "c")])
      val () = rejects "CRLF in header value" ("GET", ok, [("A", "c\r\nB: d")])
      val () = rejects "NUL in header value" ("GET", ok, [("A", "\000")])
      val r8 = Httpc.buildRequest
        {method="M-SEARCH", url="http://h/%20?q=%0D%0A", headers=[("X_a.1", "b c\td;\"e\"")], body=""}
      val () = checkString "token method, escaped target, spaces and tab in value"
        ("M-SEARCH /%20?q=%0D%0A HTTP/1.1\r\nHost: h\r\nX_a.1: b c\td;\"e\"\r\n\r\n", #bytes r8)
    in () end
end
