(* headers.sml *)

structure Headers :> HEADERS =
struct
  (* Stored newest first, so `add` is a cons. Every function that returns
     fields puts them back in insertion order, with their original case. *)
  type headers = (string * string) list

  val empty = []
  fun fromList xs = List.rev xs
  fun toList hs = List.rev hs

  fun lower s = String.map Char.toLower s
  fun eqName a b = lower a = lower b

  (* hs is newest first, so a left fold that conses gives insertion order. *)
  fun getAll hs name =
    let val n = lower name
    in List.foldl (fn ((k, v), acc) => if lower k = n then v :: acc else acc) [] hs
    end

  fun get hs name =
    case getAll hs name of [] => NONE | (v :: _) => SOME v

  fun getCombined hs name =
    case getAll hs name of
        [] => NONE
      | vs => SOME (String.concatWith ", " vs)

  fun has hs name = List.exists (fn (k, _) => eqName k name) hs

  fun add hs name value = (name, value) :: hs

  fun remove hs name = List.filter (fn (k, _) => not (eqName k name)) hs

  fun set hs name value = (name, value) :: remove hs name

  fun isTokenChar c =
    Char.isAlphaNum c orelse Char.contains "!#$%&'*+-.^_`|~" c

  fun isValidName s = s <> "" andalso List.all isTokenChar (String.explode s)

  fun isValidValue s =
    not (List.exists (fn c => c = #"\r" orelse c = #"\n" orelse c = #"\000")
                     (String.explode s))

  val isToken = isValidName

  fun size hs = List.length hs

  fun names hs =
    let
      fun loop [] _ acc = List.rev acc
        | loop ((k, _) :: rest) seen acc =
            let val l = lower k
            in if List.exists (fn x => x = l) seen then loop rest seen acc
               else loop rest (l :: seen) (k :: acc)
            end
    in
      loop (List.rev hs) [] []
    end

  fun fold f init hs = List.foldr (fn ((k, v), acc) => f (k, v, acc)) init hs

  fun map f hs = List.rev (List.map f (List.rev hs))

  (* the predicate sees the fields in insertion order, as map and fold do *)
  fun filter p hs = List.rev (List.filter p (List.rev hs))

  fun equal (a, b) =
    ListPair.allEq (fn ((k1, v1), (k2, v2)) => eqName k1 k2 andalso v1 = v2) (a, b)

  fun isOws c = c = #" " orelse c = #"\t"

  fun trimOws s =
    Substring.string (Substring.dropr isOws (Substring.dropl isOws (Substring.full s)))

  (* RFC 9110 5.6.1. One pass; `cur` holds the current member reversed. *)
  fun splitList value =
    let
      fun flush cur acc =
        let val m = trimOws (String.implode (List.rev cur))
        in if m = "" then acc else m :: acc end
      (* outside a quoted-string *)
      fun plain [] cur acc = List.rev (flush cur acc)
        | plain (#"," :: cs) cur acc = plain cs [] (flush cur acc)
        | plain (#"\"" :: cs) cur acc = quoted cs (#"\"" :: cur) acc
        | plain (c :: cs) cur acc = plain cs (c :: cur) acc
      (* inside one *)
      and quoted [] cur acc = List.rev (flush cur acc)
        | quoted (#"\\" :: c :: cs) cur acc = quoted cs (c :: #"\\" :: cur) acc
        | quoted (#"\"" :: cs) cur acc = plain cs (#"\"" :: cur) acc
        | quoted (c :: cs) cur acc = quoted cs (c :: cur) acc
    in
      plain (String.explode value) [] []
    end

  fun getList hs name = List.concat (List.map splitList (getAll hs name))
end
