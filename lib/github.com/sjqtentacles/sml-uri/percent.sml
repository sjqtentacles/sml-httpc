(* percent.sml *)

structure Percent :> PERCENT =
struct
  fun isUnreserved c =
    Char.isAlphaNum c orelse c = #"-" orelse c = #"." orelse c = #"_" orelse c = #"~"

  fun hexDigit n =
    String.sub ("0123456789ABCDEF", n)

  fun encodeByte c =
    let val b = Char.ord c
    in String.implode [#"%", hexDigit (b div 16), hexDigit (b mod 16)] end

  fun encodeWith keep s =
    String.translate (fn c => if keep c then String.str c else encodeByte c) s

  fun encode s = encodeWith isUnreserved s

  fun encodeFormWith keep s =
    String.translate
      (fn c => if keep c then String.str c
               else if c = #" " then "+"
               else encodeByte c)
      s

  fun encodeForm s = encodeFormWith isUnreserved s

  (* The WHATWG application/x-www-form-urlencoded percent-encode set leaves
     only ASCII alphanumerics and these four characters alone. *)
  fun encodeFormStrict s =
    encodeFormWith
      (fn c => Char.isAlphaNum c orelse c = #"*" orelse c = #"-"
               orelse c = #"." orelse c = #"_")
      s

  (* RFC 3986 section 2.2 sub-delims, and section 3.3 pchar minus escapes. *)
  fun isSubDelim c = Char.contains "!$&'()*+,;=" c
  fun isPchar c = isUnreserved c orelse isSubDelim c orelse c = #":" orelse c = #"@"

  fun encodePathSegment s = encodeWith isPchar s
  fun encodePath s = encodeWith (fn c => isPchar c orelse c = #"/") s
  fun encodeQuery s =
    encodeWith (fn c => isPchar c orelse c = #"/" orelse c = #"?") s
  val encodeFragment = encodeQuery
  fun encodeUserinfo s =
    encodeWith (fn c => isUnreserved c orelse isSubDelim c orelse c = #":") s

  fun hexVal c =
    if c >= #"0" andalso c <= #"9" then SOME (Char.ord c - Char.ord #"0")
    else if c >= #"a" andalso c <= #"f" then SOME (Char.ord c - Char.ord #"a" + 10)
    else if c >= #"A" andalso c <= #"F" then SOME (Char.ord c - Char.ord #"A" + 10)
    else NONE

  fun decodeWith plusSpace s =
    let
      val n = String.size s
      fun loop i acc =
        if i >= n then String.implode (List.rev acc)
        else
          let val c = String.sub (s, i) in
            if c = #"%" andalso i + 2 < n then
              (case (hexVal (String.sub (s, i+1)), hexVal (String.sub (s, i+2))) of
                   (SOME hi, SOME lo) => loop (i + 3) (Char.chr (hi * 16 + lo) :: acc)
                 | _ => loop (i + 1) (c :: acc))
            else if plusSpace andalso c = #"+" then loop (i + 1) (#" " :: acc)
            else loop (i + 1) (c :: acc)
          end
    in
      loop 0 []
    end

  fun decode s = decodeWith false s
  fun decodeForm s = decodeWith true s

  fun normalize s =
    let
      val n = String.size s
      fun loop i acc =
        if i >= n then String.implode (List.rev acc)
        else
          let val c = String.sub (s, i) in
            if c = #"%" andalso i + 2 < n then
              (case (hexVal (String.sub (s, i+1)), hexVal (String.sub (s, i+2))) of
                   (SOME hi, SOME lo) =>
                     let
                       val b = Char.chr (hi * 16 + lo)
                       (* After a malformed "%" or "%h" a decoded hex digit
                          would complete a new escape; keep it encoded. *)
                       val dangling =
                         case acc of
                             #"%" :: _ => true
                           | h :: #"%" :: _ => Char.isHexDigit h
                           | _ => false
                     in
                       if isUnreserved b andalso not (dangling andalso Char.isHexDigit b)
                       then loop (i + 3) (b :: acc)
                       else loop (i + 3)
                              (Char.toUpper (String.sub (s, i+2))
                               :: Char.toUpper (String.sub (s, i+1))
                               :: #"%" :: acc)
                     end
                 | _ => loop (i + 1) (c :: acc))
            else loop (i + 1) (c :: acc)
          end
    in
      loop 0 []
    end

  fun isValid s =
    let
      val n = String.size s
      fun hexAt i = i < n andalso Char.isHexDigit (String.sub (s, i))
      fun loop i =
        i >= n
        orelse (if String.sub (s, i) = #"%"
                then hexAt (i + 1) andalso hexAt (i + 2) andalso loop (i + 3)
                else loop (i + 1))
    in
      loop 0
    end

  fun decodeOpt s = if isValid s then SOME (decode s) else NONE
end
