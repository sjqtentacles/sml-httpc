(* query.sig

   application/x-www-form-urlencoded query strings: a list of key/value
   pairs preserving order and duplicates. Parsing decodes percent-escapes
   and '+'; building re-encodes them. *)

signature QUERY =
sig
  type query = (string * string) list

  (* Parse a query string (without a leading '?'). Empty string -> []. A
     bare key "a" (no '=') yields ("a", ""). Empty fields, as in "a=1&&b=2" or
     a trailing '&', are skipped. *)
  val parse  : string -> query
  (* Serialize to "k1=v1&k2=v2" with form-encoding. *)
  val build  : query -> string

  (* First value for a key, if present. *)
  val get    : query -> string -> string option
  (* All values for a key, in order. *)
  val getAll : query -> string -> string list

  (* True iff the key occurs at least once. *)
  val member : query -> string -> bool
  (* Append a pair at the end, keeping any pairs that share its key. *)
  val add    : query -> string * string -> query
  (* Give the key exactly one value: the first pair with that key takes the
     new value in place, later pairs with it are dropped, and the pair is
     appended when the key is absent. *)
  val set    : query -> string * string -> query
  (* Drop every pair with that key. *)
  val remove : query -> string -> query

  (* Like `parse`, but tells a bare key from an empty value: "a" yields
     ("a", NONE) and "a=" yields ("a", SOME ""), where `parse` gives ("a", "")
     for both. Empty fields are skipped in the same way. *)
  val parseRaw : string -> (string * string option) list
end
