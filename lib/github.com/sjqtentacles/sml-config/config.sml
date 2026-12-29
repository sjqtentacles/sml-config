(* config.sml *)

structure Config :> CONFIG =
struct
  datatype 'a outcome = Ok of 'a | Err of string list

  type source = (string * string) list

  (* ---- dotenv parsing ---- *)

  fun trim s =
    let
      val cs = Substring.full s
      val cs = Substring.dropl Char.isSpace cs
      val cs = Substring.dropr Char.isSpace cs
    in
      Substring.string cs
    end

  (* The value part of a line (all that follows '='), without its comment.
     Quoted: the text up to the first matching quote that is followed by nothing
     but blanks or a '#' comment. Otherwise a '#' starts a comment only after
     white space, so `a#b` and `#fff` are plain values. *)
  fun parseValue raw =
    let
      val t = trim raw
      val n = String.size t
      fun endsAt i =
        let val rest = trim (String.extract (t, i, NONE))
        in rest = "" orelse String.isPrefix "#" rest end
      fun closing (q, i) =
        if i >= n then NONE
        else if String.sub (t, i) = q andalso endsAt (i + 1) then SOME i
        else closing (q, i + 1)
      fun unquoted () =
        let
          val m = String.size raw
          fun cut i =
            if i >= m then m
            else if String.sub (raw, i) = #"#" andalso i > 0
                    andalso Char.isSpace (String.sub (raw, i - 1)) then i
            else cut (i + 1)
        in
          trim (String.substring (raw, 0, cut 0))
        end
    in
      if n >= 2 andalso (String.sub (t, 0) = #"\"" orelse String.sub (t, 0) = #"'")
      then (case closing (String.sub (t, 0), 1) of
                SOME i => String.substring (t, 1, i - 1)
              | NONE => unquoted ())
      else unquoted ()
    end

  (* Drop a leading shell `export` word from a (trimmed) key. *)
  fun dropExport k =
    if String.isPrefix "export" k andalso String.size k > 6
       andalso Char.isSpace (String.sub (k, 6))
    then trim (String.extract (k, 6, NONE))
    else k

  fun parseLine line =
    let
      val t = trim line
    in
      if t = "" orelse String.isPrefix "#" t then NONE
      else
        case Substring.position "=" (Substring.full t) of
            (key, rest) =>
              if Substring.isEmpty rest then NONE  (* no '=' present *)
              else
                let
                  val k = dropExport (trim (Substring.string key))
                  val v = parseValue (Substring.string (Substring.triml 1 rest))
                in
                  if k = "" then NONE else SOME (k, v)
                end
    end

  fun parseDotenv text =
    let
      val lines = String.fields (fn c => c = #"\n") text
    in
      List.mapPartial parseLine lines
    end

  (* Later duplicates win: fold so last assignment is returned first on lookup. *)
  fun getStringOpt (src : source) key =
    let
      fun loop [] acc = acc
        | loop ((k, v) :: rest) acc =
            loop rest (if k = key then SOME v else acc)
    in
      loop src NONE
    end

  (* ---- typed readers (applicative, error-accumulating) ---- *)

  (* Errors keep apart an absent key and everything else, for `optional`; `run`
     turns them into plain messages. *)
  datatype problem = Missing of string | Invalid of string
  datatype 'a result = Good of 'a | Bad of problem list

  (* A reader sees the whole source plus the key prefix it is scoped to, so its
     messages can name the full key. *)
  type scope = { prefix : string, src : source }
  type 'a reader = scope -> 'a result

  (* Look up [key] in the scope; [found] gets the full key and the raw value. *)
  fun lookup ({ prefix, src } : scope) key found absent =
    let val full = prefix ^ key
    in case getStringOpt src full of SOME v => found (full, v) | NONE => absent full end

  fun pure x = fn _ => Good x

  fun map f r =
    fn sc => (case r sc of Good x => Good (f x) | Bad e => Bad e)

  fun ap rf rx =
    fn sc =>
      (case (rf sc, rx sc) of
           (Good f, Good x) => Good (f x)
         | (Bad e1, Bad e2) => Bad (e1 @ e2)
         | (Bad e1, Good _) => Bad e1
         | (Good _, Bad e2) => Bad e2)

  fun both ra rb = ap (map (fn a => fn b => (a, b)) ra) rb

  fun missing key = Bad [Missing ("missing required key: " ^ key)]
  fun malformed key ty raw =
    Bad [Invalid ("key " ^ key ^ " is not a valid " ^ ty ^ ": \"" ^ raw ^ "\"")]

  (* Reader for one key: [parse] gives NONE when the raw value is not a [ty]. *)
  fun required ty parse key absent =
    fn sc =>
      lookup sc key
        (fn (full, v) => (case parse v of SOME x => Good x | NONE => malformed full ty v))
        absent
  fun orDefault default _ = Good default

  fun string key = fn sc => lookup sc key (fn (_, v) => Good v) missing

  fun parseBool raw =
    case String.map Char.toLower raw of
        "true" => SOME true | "1" => SOME true | "yes" => SOME true | "on" => SOME true
      | "false" => SOME false | "0" => SOME false | "no" => SOME false | "off" => SOME false
      | _ => NONE

  (* Strict integer: optional leading sign then all digits, non-empty.

     Bounds note (cross-compiler): the result is a machine `int`, whose width
     is FIXED but compiler-dependent -- 32-bit under MLton's default, 63-bit
     under Poly/ML. `Int.fromString` on an oversized numeral raises Overflow on
     MLton (crashing the caller) while Poly/ML accepts far larger values, so the
     two compilers would diverge. We instead parse via `IntInf.fromString`
     (arbitrary precision, never overflows) and bounds-check against the FIXED
     32-bit signed range so behaviour is identical everywhere: out-of-range
     values return NONE (reported as a malformed `int`), never an exception. *)
  val intMinBound : IntInf.int = ~2147483648
  val intMaxBound : IntInf.int =  2147483647
  fun parseIntStrict raw =
    let
      val s = trim raw
      val (signStr, digits) =
        if String.isPrefix "-" s then ("~", String.extract (s, 1, NONE))
        else if String.isPrefix "+" s then ("", String.extract (s, 1, NONE))
        else ("", s)
    in
      if digits <> "" andalso CharVector.all Char.isDigit digits
      then (case IntInf.fromString (signStr ^ digits) of
                SOME n =>
                  if n >= intMinBound andalso n <= intMaxBound
                  then SOME (IntInf.toInt n)
                  else NONE
              | NONE => NONE)
      else NONE
    end

  fun parseBoolTrim v = parseBool (trim v)

  fun int key = required "int" parseIntStrict key missing
  fun bool key = required "bool" parseBoolTrim key missing

  fun stringOr key default =
    fn sc => lookup sc key (fn (_, v) => Good v) (orDefault default)
  fun intOr key default = required "int" parseIntStrict key (orDefault default)
  fun boolOr key default = required "bool" parseBoolTrim key (orDefault default)

  (* NONE only if every error is an absent key; a malformed value is reported. *)
  fun optional r =
    fn sc =>
      (case r sc of
           Good x => Good (SOME x)
         | Bad e =>
             if List.all (fn Missing _ => true | Invalid _ => false) e
             then Good NONE else Bad e)

  fun withDefault default r =
    fn sc => (case r sc of Good x => Good x | Bad _ => Good default)

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* real: accept SML real syntax (and '-' for '~') but reject trailing junk,
     the words inf/infinity/nan that Real.scan also takes, and a number too large
     for a finite real. An exponent of more than 9 digits (leading zeros aside)
     is malformed: compilers differ on whether scanning one gives a value or raises
     Overflow. *)
  fun parseRealStrict raw =
    let
      val s = trim raw
      fun numeric c = Char.isDigit c orelse Char.contains ".eE+-~" c
      val expo = Substring.dropl (fn c => c <> #"e" andalso c <> #"E") (Substring.full s)
      val expoDigits =
        Substring.size (Substring.dropl (fn c => not (Char.isDigit c) orelse c = #"0") expo)
      (* A reader over (string, index): yields chars and the remaining index. *)
      fun rdr i = if i < String.size s then SOME (String.sub (s, i), i + 1) else NONE
    in
      if not (CharVector.all numeric s) orelse expoDigits > 9 then NONE
      else
        case Real.scan rdr 0 of
            SOME (r, i) => if i = String.size s andalso Real.isFinite r then realFromString s else NONE
          | NONE => NONE
    end
    handle Overflow => NONE

  fun parseChar v = if String.size v = 1 then SOME (String.sub (v, 0)) else NONE

  fun real key = required "real" parseRealStrict key missing
  fun char key = required "char" parseChar key missing
  fun realOr key default = required "real" parseRealStrict key (orDefault default)
  fun charOr key default = required "char" parseChar key (orDefault default)

  fun oneOf key allowed =
    fn sc =>
      lookup sc key
        (fn (full, v) =>
           if List.exists (fn a => a = v) allowed then Good v
           else Bad [Invalid ("key " ^ full ^ " must be one of {"
                              ^ String.concatWith ", " allowed ^ "} but was \"" ^ v ^ "\"")])
        missing

  fun listOf sep key =
    fn sc =>
      lookup sc key
        (fn (_, v) =>
           if v = "" then Good []
           else Good (List.map trim (String.fields (fn c => c = sep) v)))
        missing

  fun csv key = listOf #"," key

  (* monadic sequencing (short-circuits) *)
  fun andThen r f =
    fn sc => (case r sc of Good x => (f x) sc | Bad e => Bad e)
  fun bind r f = andThen r f

  fun ensure pred msg r =
    fn sc => (case r sc of
                  Good x => if pred x then Good x else Bad [Invalid msg]
                | Bad e => Bad e)

  fun satisfy pred msg r =
    fn sc => (case r sc of
                  Good x => if pred x then Good x else Bad [Invalid msg]
                | Bad e => Bad e)

  (* prefix scoping: nested scopes concatenate their prefixes *)
  fun prefixed pfx r =
    fn ({ prefix, src } : scope) => r { prefix = prefix ^ pfx, src = src }

  fun section name r =
    let val pfx = if String.isSuffix "." name then name else name ^ "."
    in prefixed pfx r end

  fun unusedKeys expected (src : source) =
    let
      (* distinct source keys not in [expected] *)
      fun seen k acc = List.exists (fn x => x = k) acc
      fun go [] acc = List.rev acc
        | go ((k, _) :: rest) acc =
            if List.exists (fn e => e = k) expected orelse seen k acc
            then go rest acc
            else go rest (k :: acc)
    in
      go src []
    end

  fun run r src =
    case r { prefix = "", src = src } of
        Good x => Ok x
      | Bad e => Err (List.map (fn Missing m => m | Invalid m => m) e)
end
