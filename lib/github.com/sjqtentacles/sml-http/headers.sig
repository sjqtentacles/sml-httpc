(* headers.sig

   A case-insensitive HTTP header collection (RFC 9110 field names are
   case-insensitive). Order is preserved and duplicates are allowed (e.g.
   multiple Set-Cookie). Lookup folds duplicates per RFC 9110 5.2 when
   joined with commas. *)

signature HEADERS =
sig
  type headers

  val empty   : headers
  val fromList : (string * string) list -> headers
  val toList  : headers -> (string * string) list   (* original order/case *)

  (* Case-insensitive first value for a field name. *)
  val get     : headers -> string -> string option
  (* All values for a field name, in order. *)
  val getAll  : headers -> string -> string list
  (* Combined value: duplicates joined with ", " (RFC 9110 5.2). NONE if absent. *)
  val getCombined : headers -> string -> string option
  val has     : headers -> string -> bool

  (* Append a field (keeps any existing ones). *)
  val add     : headers -> string -> string -> headers
  (* Replace all fields of this name with a single value. *)
  val set     : headers -> string -> string -> headers
  (* Remove all fields of this name. *)
  val remove  : headers -> string -> headers

  (* The collection itself stores any strings. These say whether a field may go
     on the wire: a name must be a non-empty token (RFC 9110 5.6.2), and a value
     must not contain CR, LF or NUL (RFC 9110 5.5). *)
  val isValidName  : string -> bool
  val isValidValue : string -> bool

  (* ---- Notes on the functions above ----
     `set` removes every field of that name and appends the new one, so the
     field moves to the end. `getCombined` must not be used for Set-Cookie,
     whose values may contain commas and cannot be joined (RFC 9110 5.3): use
     `getAll`. `add` is O(1); lookups are linear in the number of fields. *)

  (* token = 1*tchar (RFC 9110 5.6.2). The same test as isValidName. *)
  val isToken : string -> bool

  (* Number of field lines. *)
  val size  : headers -> int
  (* The distinct field names, in order of first appearance, each in the case
     of its first appearance. Names are compared case-insensitively. *)
  val names : headers -> string list
  (* Left fold over the field lines in order: f (name, value, acc). *)
  val fold  : (string * string * 'a -> 'a) -> 'a -> headers -> 'a
  (* Rewrite every field line, keeping the order. *)
  val map   : (string * string -> string * string) -> headers -> headers
  (* Keep the field lines for which the predicate holds. The predicate is
     called on the lines in order, as for map and fold. *)
  val filter : (string * string -> bool) -> headers -> headers
  (* The same field lines in the same order: names compared
     case-insensitively, values exactly. (`headers` is abstract and is not an
     equality type.) *)
  val equal : headers * headers -> bool

  (* Split one field value written with the list syntax of RFC 9110 5.6.1
     (#element): members are separated by commas, optional whitespace around a
     member is removed, and empty members are dropped. A comma inside a
     quoted-string (RFC 9110 5.6.4, with backslash escapes) does not separate.
     Members are returned as written, quotes included. A quoted-string that is
     never closed runs to the end of the value. *)
  val splitList : string -> string list
  (* `splitList` over every line of the field, in order; [] if absent. For
     fields defined as lists (Accept, Connection, Vary, ...). *)
  val getList : headers -> string -> string list
end
