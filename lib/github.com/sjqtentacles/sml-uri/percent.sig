(* percent.sig

   Percent-encoding (RFC 3986 section 2). `encode` escapes everything that
   is not an unreserved character, which is right for a single component such
   as one query value; the `encodePath`, `encodeQuery`, ... variants keep the
   delimiters their component allows. `decode` reverses any %XX sequences and
   is total and lenient: a `%` that is not followed by two hex digits is left
   as a literal. `decodeOpt` is the strict counterpart. *)

signature PERCENT =
sig
  (* Escape all but RFC 3986 unreserved characters (ALPHA / DIGIT / -._~). *)
  val encode : string -> string
  (* Decode %XX sequences (case-insensitive hex). Lone/short '%' left as-is. *)
  val decode : string -> string

  (* application/x-www-form-urlencoded: like encode but space -> '+', and on
     decode '+' -> space. *)
  val encodeForm : string -> string
  val decodeForm : string -> string

  (* RFC 3986 6.2.2.1/6.2.2.2 percent-encoding normalization: decode any %XX
     whose byte is an unreserved character, and uppercase the hex digits of
     the remaining (still-encoded) %XX sequences. Lone/short '%' left as-is,
     and an escaped hex digit right after one stays escaped, so that it cannot
     join it into a new escape ("%2%35" is not turned into "%25"). Idempotent,
     and `decode (normalize s) = decode s` for every string.
     E.g. "%7e" -> "~", "%2f" -> "%2F". *)
  val normalize : string -> string

  (* Escape every character for which `keep` is false; `keep` names the
     characters left as they are. '%' is escaped like any other character
     unless `keep` accepts it, so `encodeWith (fn _ => false)` escapes all.
     `encode` is `encodeWith` over the unreserved set. *)
  val encodeWith : (char -> bool) -> string -> string

  (* Per-component sets of RFC 3986 section 3. Each keeps the unreserved
     characters and the sub-delims  ! $ & ' ( ) * + , ; =  and also keeps:
       encodePathSegment   ':' '@'          (one segment: '/' becomes %2F)
       encodePath          ':' '@' '/'      (a whole path)
       encodeQuery         ':' '@' '/' '?'  (a whole query: '&', '=' and '+'
                                             are kept, so use `encode` or
                                             `encodeForm` for one key or value)
       encodeFragment      ':' '@' '/' '?'
       encodeUserinfo      ':'
     Everything else, '%' included, is escaped. *)
  val encodePathSegment : string -> string
  val encodePath        : string -> string
  val encodeQuery       : string -> string
  val encodeFragment    : string -> string
  val encodeUserinfo    : string -> string

  (* Exactly the WHATWG application/x-www-form-urlencoded serializer: keeps
     ASCII letters, digits and  * - . _ , turns a space into '+', and escapes
     the rest. Differs from `encodeForm` in two characters: '*' is kept and
     '~' is escaped. `decodeForm` decodes both. *)
  val encodeFormStrict : string -> string

  (* True iff every '%' is followed by two hex digits. *)
  val isValid   : string -> bool
  (* Strict decode: NONE when `isValid` is false, else SOME of `decode`. *)
  val decodeOpt : string -> string option
end
