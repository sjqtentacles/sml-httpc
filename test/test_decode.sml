(* test_decode.sml -- the incremental response decoder: Content-Length and
   chunked body reassembly (fed whole, byte-by-byte, and in odd chunks),
   keep-alive vs close, bodyless statuses, HEAD, pipelining, truncation and
   malformed input. *)

structure DecodeTests =
struct
  open Harness
  open Support

  val clResp = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Type: text/plain\r\n\r\nhello"
  val chResp = "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n"

  fun run () =
    let
      val () = section "Content-Length body reassembly"
      val whole = Httpc.feed (newGet ()) clResp
      val () = checkString "whole: body" ("SOME hello", optBody whole)
      val () = check "whole: complete" (isComplete whole)
      val byByte = feedByteByByte newGet clResp
      val () = checkString "byte-by-byte: body" ("SOME hello", optBody byByte)
      val chunks3 = feedChunks newGet 3 clResp
      val () = checkString "3-byte chunks: body" ("SOME hello", optBody chunks3)
      val () = checkString "Content-Length leftover empty" ("SOME \"\"", optLeftover whole)

      val () = section "chunked body reassembly"
      val cWhole = Httpc.feed (newGet ()) chResp
      val () = checkString "chunked whole: body" ("SOME Wikipedia", optBody cWhole)
      val cByte = feedByteByByte newGet chResp
      val () = checkString "chunked byte-by-byte: body" ("SOME Wikipedia", optBody cByte)
      val cOdd = feedChunks newGet 7 chResp
      val () = checkString "chunked 7-byte chunks: body" ("SOME Wikipedia", optBody cOdd)

      val () = section "keep-alive vs close"
      val ka11 = Httpc.feed (newGet ()) "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
      val () = checkString "HTTP/1.1 default keep-alive" ("SOME true", optKa ka11)
      val close11 = Httpc.feed (newGet ()) "HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
      val () = checkString "Connection: close" ("SOME false", optKa close11)
      val ka10 = Httpc.feed (newGet ()) "HTTP/1.0 200 OK\r\nContent-Length: 0\r\n\r\n"
      val () = checkString "HTTP/1.0 default close" ("SOME false", optKa ka10)
      val ka10ka = Httpc.feed (newGet ()) "HTTP/1.0 200 OK\r\nContent-Length: 0\r\nConnection: keep-alive\r\n\r\n"
      val () = checkString "HTTP/1.0 explicit keep-alive" ("SOME true", optKa ka10ka)

      val () = section "bodyless statuses + HEAD"
      val r204 = Httpc.feed (newGet ()) "HTTP/1.1 204 No Content\r\n\r\n"
      val () = checkString "204 no body" ("SOME ", optBody r204)
      val r304 = Httpc.feed (newGet ()) "HTTP/1.1 304 Not Modified\r\nContent-Length: 99\r\n\r\n"
      val () = check "304 complete despite Content-Length" (isComplete r304)
      val rHead = Httpc.feed (Httpc.newConnForMethod "HEAD")
                    "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n"
      val () = checkString "HEAD no body despite Content-Length" ("SOME ", optBody rHead)

      val () = section "pipelining (leftover)"
      val pipe = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nhi"
               ^ "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nbye"
      val p1 = Httpc.feed (newGet ()) pipe
      val () = checkString "first response body" ("SOME hi", optBody p1)
      val () = check "leftover is the second response"
        (case leftoverOf p1 of
           SOME lo => String.isPrefix "HTTP/1.1 200 OK" lo andalso String.isSubstring "bye" lo
         | NONE => false)
      (* decode the leftover with a fresh connection *)
      val p2 = case leftoverOf p1 of SOME lo => Httpc.feed (newGet ()) lo | NONE => Httpc.Failed "no leftover"
      val () = checkString "second response body" ("SOME bye", optBody p2)

      val () = section "close-delimited body via finish"
      val cdMid = Httpc.feed (newGet ()) "HTTP/1.1 200 OK\r\n\r\nstreamed-bytes"
      val () = check "no length/chunked -> NeedMore until finish" (isNeedMore cdMid)
      val cdDone = case cdMid of Httpc.NeedMore cn => Httpc.finish cn | p => p
      val () = checkString "finish completes close-delimited body" ("SOME streamed-bytes", optBody cdDone)
      val () = checkString "close-delimited is not keep-alive" ("SOME false", optKa cdDone)

      val () = section "incomplete + malformed"
      val partialHead = Httpc.feed (newGet ()) "HTTP/1.1 200 OK\r\nContent-L"
      val () = check "partial head -> NeedMore" (isNeedMore partialHead)
      val partialBody = Httpc.feed (newGet ()) "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nabc"
      val () = check "partial body -> NeedMore" (isNeedMore partialBody)
      val truncated = case partialBody of Httpc.NeedMore cn => Httpc.finish cn | p => p
      val () = check "finish on truncated body -> Failed" (isFailed truncated)
      val malformed = Httpc.feed (newGet ()) "NOT-A-STATUS-LINE\r\n\r\n"
      val () = check "malformed head -> Failed" (isFailed malformed)

      val () = section "oversized Content-Length (untrusted numeric input)"
      (* A Content-Length past 2^31 must not crash the decoder. On this
         toolchain MLton's Int is 32-bit and Poly/ML's is 63-bit (both fixed
         width; only IntInf is arbitrary), so an unchecked Int.fromString would
         raise Overflow on MLton and diverge from Poly/ML. An unusable
         Content-Length is an unrecoverable framing error (RFC 9112 6.3), so the
         response is Failed. Wrap in a handler so a raise surfaces as a clean
         FAIL rather than aborting the binary. *)
      fun safeFeed s = Httpc.feed (newGet ()) s handle _ => Httpc.Failed "RAISED"
      fun failedWith (Httpc.Failed m) = m | failedWith _ = "not Failed"
      val big31 = "HTTP/1.1 200 OK\r\nContent-Length: 2147483648\r\n\r\nbody-bytes"
      val big12 = "HTTP/1.1 200 OK\r\nContent-Length: 999999999999\r\n\r\nbody-bytes"
      val () = checkString "Content-Length 2^31 -> Failed"
                 ("Content-Length too large", failedWith (safeFeed big31))
      val () = checkString "Content-Length 12 digits -> Failed"
                 ("Content-Length too large", failedWith (safeFeed big12))
      val () = check "Content-Length 2^31-1 waits for the body"
                 (isNeedMore (safeFeed "HTTP/1.1 200 OK\r\nContent-Length: 2147483647\r\n\r\nbody"))
      (* A normal, in-range Content-Length still frames exactly. *)
      val rok = safeFeed "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhelloEXTRA"
      val () = checkString "normal Content-Length still frames" ("SOME hello", optBody rok)

      val () = section "negative Content-Length"
      fun cl v = safeFeed ("HTTP/1.1 200 OK\r\nContent-Length: " ^ v ^ "\r\n\r\nhello")
      val () = checkString "-5" ("negative Content-Length", failedWith (cl "-5"))
      val () = checkString "-1" ("negative Content-Length", failedWith (cl "-1"))
      val () = checkString "below the 32-bit range"
                 ("negative Content-Length", failedWith (cl "-99999999999"))
      val () = checkString "0 is an empty body" ("SOME ", optBody (cl "0"))

      val () = section "malformed and repeated Content-Length (RFC 9112 6.3)"
      val () = List.app
        (fn v => checkString ("malformed: " ^ v) ("malformed Content-Length", failedWith (cl v)))
        ["5abc", "+5", "~5", "0x5", "5 5", "abc", "", ",", "5, x", "-"]
      val () = checkString "list of equal values" ("SOME hello", optBody (cl "5, 5"))
      val () = checkString "empty list items" ("SOME hello", optBody (cl "5,, 5,"))
      val () = checkString "list of different values"
                 ("conflicting Content-Length values", failedWith (cl "2, 5"))
      val () = checkString "leading zeros" ("SOME hello", optBody (cl "005"))
      val () = checkString "blanks around the value" ("SOME hello", optBody (cl "  5 "))
      fun twice (a, b) = cl (a ^ "\r\nContent-Length: " ^ b)
      val () = checkString "repeated field, same value" ("SOME hello", optBody (twice ("5", "5")))
      val () = checkString "repeated field, different values"
                 ("conflicting Content-Length values", failedWith (twice ("2", "5")))
      val () = checkString "ignored when chunked"
                 ("SOME hello", optBody (safeFeed
                    "HTTP/1.1 200 OK\r\nContent-Length: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n"))
      val () = checkString "ignored next to another Transfer-Encoding"
                 ("SOME hello", optBody
                    (case safeFeed "HTTP/1.1 200 OK\r\nContent-Length: x\r\nTransfer-Encoding: gzip\r\n\r\nhello" of
                         Httpc.NeedMore cn => Httpc.finish cn | p => p))
      val () = check "ignored on a 304"
                 (isComplete (safeFeed "HTTP/1.1 304 Not Modified\r\nContent-Length: x\r\n\r\n"))

      val () = section "Connection and Transfer-Encoding are token lists"
      fun ka version connection =
        optKa (safeFeed (version ^ " 200 OK\r\nConnection: " ^ connection
                         ^ "\r\nContent-Length: 0\r\n\r\n"))
      val () = checkString "x-close-hint is not close" ("SOME true", ka "HTTP/1.1" "x-close-hint")
      val () = checkString "close in a list" ("SOME false", ka "HTTP/1.1" "foo , Close")
      val () = checkString "close wins over keep-alive" ("SOME false", ka "HTTP/1.1" "keep-alive, close")
      val () = checkString "no-keep-alive is not keep-alive" ("SOME false", ka "HTTP/1.0" "no-keep-alive")
      val () = checkString "Keep-Alive in a list" ("SOME true", ka "HTTP/1.0" "x, Keep-Alive")
      fun te fields = safeFeed ("HTTP/1.1 200 OK\r\n" ^ fields ^ "\r\n\r\n5\r\nhello\r\n0\r\n\r\n")
      fun toEnd p = case p of Httpc.NeedMore cn => Httpc.finish cn | p => p
      val raw = "SOME 5\r\nhello\r\n0\r\n\r\n"
      val () = checkString "chunked last" ("SOME hello", optBody (te "Transfer-Encoding: gzip, Chunked"))
      val () = checkString "chunked in the last field"
                 ("SOME hello", optBody (te "Transfer-Encoding: gzip\r\nTransfer-Encoding: chunked"))
      val () = checkString "chunked with a parameter"
                 ("SOME hello", optBody (te "Transfer-Encoding: chunked ;a=b"))
      val () = check "x-chunked needs the end of the stream" (isNeedMore (te "Transfer-Encoding: x-chunked"))
      val () = checkString "x-chunked is not chunked" (raw, optBody (toEnd (te "Transfer-Encoding: x-chunked")))
      val () = checkString "chunked not last" (raw, optBody (toEnd (te "Transfer-Encoding: chunked, gzip")))
      val both = te "Transfer-Encoding: chunked\r\nContent-Length: 3"
      val () = checkString "chunked wins over Content-Length" ("SOME hello", optBody both)
      val () = checkString "both fields: not keep-alive" ("SOME false", optKa both)
      val () = checkString "only chunked: keep-alive" ("SOME true", optKa (te "Transfer-Encoding: chunked"))
      val () = checkString "another coding wins over Content-Length"
                 (raw, optBody (toEnd (te "Transfer-Encoding: gzip\r\nContent-Length: 3")))
      (* RFC 2616 section 3.6: "identity" is no coding, so the length counts *)
      val () = List.app
        (fn v =>
          let val p = te ("Transfer-Encoding: " ^ v ^ "\r\nContent-Length: 3")
          in
            checkString ("Content-Length counts: \"" ^ v ^ "\"") ("SOME 5\r\n", optBody p);
            checkString ("keep-alive: \"" ^ v ^ "\"") ("SOME true", optKa p)
          end)
        ["identity", "Identity", "", ","]
      val () = checkString "chunked, identity is chunked"
                 ("SOME hello", optBody (te "Transfer-Encoding: chunked, identity"))
      val () = check "identity alone needs the end of the stream"
                 (isNeedMore (te "Transfer-Encoding: identity"))

      val () = section "CONNECT"
      fun connect s = Httpc.feed (Httpc.newConnForMethod "CONNECT") s
      val tunnel = connect "HTTP/1.1 200 Connection established\r\n\r\n"
      val () = checkString "2xx has no body" ("SOME ", optBody tunnel)
      val tunnel = connect "HTTP/1.1 299 X\r\nContent-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\nbytes"
      val () = checkString "2xx ignores the length fields" ("SOME ", optBody tunnel)
      val () = checkString "tunnel bytes are leftover" ("SOME \"bytes\"", optLeftover tunnel)
      val () = checkString "a refusal has a body"
                 ("SOME no", optBody (connect "HTTP/1.1 407 X\r\nContent-Length: 2\r\n\r\nno"))
      val () = check "GET is unaffected" (isNeedMore (safeFeed "HTTP/1.1 200 OK\r\n\r\n"))

      val () = section "status line"
      fun line l = safeFeed (l ^ "\r\nContent-Length: 0\r\n\r\n")
      val () = List.app (fn l => check ("Failed: " ^ l) (isFailed (line l)))
        ["HTTP/1.1 200abc OK", "HTTP/1.1 -200 OK", "HTTP/1.1 20 OK", "HTTP/1.1 2000 OK",
         "HTTP/1.1  200 OK", "XYZ 200 OK", "http/1.1 200 OK", "HTTP/1 200 OK", "HTTP/1.10 200 OK"]
      val () = List.app (fn l => check ("Complete: " ^ l) (isComplete (line l)))
        ["HTTP/1.1 200 OK", "HTTP/1.0 404 Not Found", "HTTP/1.1 200 ", "HTTP/1.1 200"]

      val () = section "oversized chunk size"
      fun ch size = safeFeed ("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n" ^ size)
      val () = checkString "80000000 -> Failed"
                 ("malformed chunked body", failedWith (ch "80000000\r\n"))
      val () = checkString "20 hex digits -> Failed"
                 ("malformed chunked body", failedWith (ch "FFFFFFFFFFFFFFFFFFFF\r\n"))
      val () = check "7FFFFFFF -> NeedMore" (isNeedMore (ch "7FFFFFFF\r\nabc"))
      val () = checkString "leading zeros do not count"
                 ("SOME hello", optBody (ch "000000000005\r\nhello\r\n0\r\n\r\n"))
    in () end

  and optBody p = (case bodyOf p of SOME b => "SOME " ^ b | NONE => "NONE")
  and optLeftover p = (case leftoverOf p of SOME b => "SOME " ^ "\"" ^ b ^ "\"" | NONE => "NONE")
  and optKa p = (case keepAliveOf p of SOME b => "SOME " ^ Bool.toString b | NONE => "NONE")
end
