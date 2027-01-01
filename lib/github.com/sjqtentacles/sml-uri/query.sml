(* query.sml *)

structure Query :> QUERY =
struct
  type query = (string * string) list

  fun parseRawPair s =
    case Substring.position "=" (Substring.full s) of
        (k, rest) =>
          if Substring.isEmpty rest
          then (Percent.decodeForm (Substring.string k), NONE)
          else (Percent.decodeForm (Substring.string k),
                SOME (Percent.decodeForm (Substring.string (Substring.triml 1 rest))))

  (* String.tokens drops empty fields, as the WHATWG parser does. *)
  fun parseRaw s =
    List.map parseRawPair (String.tokens (fn c => c = #"&") s)

  fun parse s =
    List.map (fn (k, v) => (k, Option.getOpt (v, ""))) (parseRaw s)

  fun build pairs =
    String.concatWith "&"
      (List.map (fn (k, v) => Percent.encodeForm k ^ "=" ^ Percent.encodeForm v) pairs)

  fun get q key =
    case List.find (fn (k, _) => k = key) q of
        SOME (_, v) => SOME v
      | NONE => NONE

  fun getAll q key =
    List.map (fn (_, v) => v) (List.filter (fn (k, _) => k = key) q)

  fun member q key = List.exists (fn (k, _) => k = key) q

  fun add q pair = q @ [pair]

  fun remove q key = List.filter (fn (k, _) => k <> key) q

  fun set q (key, value) =
    let
      fun go [] = [(key, value)]
        | go ((k, v) :: rest) =
            if k = key then (key, value) :: remove rest key
            else (k, v) :: go rest
    in
      go q
    end
end
