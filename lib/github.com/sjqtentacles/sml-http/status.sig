(* status.sig

   HTTP status codes and their reason phrases (RFC 9110 + common
   registrations). *)

signature STATUS =
sig
  (* Standard reason phrase for a status code, or "Unknown" if unrecognized. *)
  val reason : int -> string
  (* Code class: 1..5 for 1xx..5xx, 0 if out of range. *)
  val classOf : int -> int
  val isInformational : int -> bool
  val isSuccess       : int -> bool
  val isRedirect      : int -> bool
  val isClientError   : int -> bool
  val isServerError   : int -> bool
  (* "200 OK", "404 Not Found", ... *)
  val line : int -> string

  (* True if `reason` knows the code: the codes of RFC 9110 section 15 and the
     other permanent entries of the IANA HTTP Status Code Registry, plus 418. *)
  val isKnown : int -> bool
  (* Responses with these codes may be stored by a cache without explicit
     freshness information (RFC 9110 15.1): 200, 203, 204, 206, 300, 301, 308,
     404, 405, 410, 414 and 501. *)
  val isCacheableByDefault : int -> bool
  (* False for the codes whose responses never carry content: 1xx, 204 and
     304 (RFC 9110 6.4.1). True for every other code, known or not. *)
  val allowsBody : int -> bool
end
