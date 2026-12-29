(* stemmer.sml — classic Porter (1980) stemmer plus a Snowball English variant.

   The Porter implementation follows the algorithm as published by M.F. Porter,
   operating on a lowercased character list. The helper predicates (measure,
   *v*, *d, *o) and the staged suffix rules mirror the reference description. *)

structure Stemmer :> STEMMER =
struct
  fun isVowelChar c = c = #"a" orelse c = #"e" orelse c = #"i" orelse c = #"o" orelse c = #"u"

  (* A letter is a vowel if it is aeiou, or a 'y' preceded by a consonant.
     `prevVowel` is whether the preceding letter was classified as a vowel. *)
  fun isVowelAt (cs, i) =
    let val c = List.nth (cs, i)
    in if isVowelChar c then true
       else if c = #"y" then (i > 0 andalso not (isVowelAt (cs, i - 1)))
       else false
    end

  fun explode s = String.explode s
  fun implode cs = String.implode cs

  fun endsWith (cs, suf) =
    let val n = List.length cs and m = List.length suf
    in n >= m andalso List.drop (cs, n - m) = suf end

  (* the stem with the suffix of length k removed *)
  fun chop (cs, k) = List.take (cs, List.length cs - k)

  (* measure m: number of VC sequences in the (lowercased) word *)
  fun measure cs =
    let
      val n = List.length cs
      (* fold over indices producing the sequence of v/c then count VC pairs *)
      fun classify i = if i >= n then [] else isVowelAt (cs, i) :: classify (i + 1)
      val flags = classify 0
      (* count transitions from vowel(true) to consonant(false) *)
      fun count (prev, []) = 0
        | count (prev, f :: fs) =
            (if prev = true andalso f = false then 1 else 0) + count (f, fs)
    in
      case flags of
          [] => 0
        | f :: fs => count (f, fs)
    end

  (* *v* : the stem contains a vowel *)
  fun containsVowel cs =
    let val n = List.length cs
        fun go i = i < n andalso (isVowelAt (cs, i) orelse go (i + 1))
    in go 0 end

  (* *d : ends with a double consonant *)
  fun endsDoubleConsonant cs =
    let val n = List.length cs
    in n >= 2
       andalso List.nth (cs, n - 1) = List.nth (cs, n - 2)
       andalso not (isVowelAt (cs, n - 1))
    end

  (* *o : ends cvc where the second c is not w, x, or y *)
  fun endsCVC cs =
    let val n = List.length cs
    in n >= 3
       andalso not (isVowelAt (cs, n - 3))
       andalso isVowelAt (cs, n - 2)
       andalso not (isVowelAt (cs, n - 1))
       andalso (let val c = List.nth (cs, n - 1) in c <> #"w" andalso c <> #"x" andalso c <> #"y" end)
    end

  (* replace suffix `suf` with `rep` (both char lists) *)
  fun replace (cs, suf, rep) = chop (cs, List.length suf) @ rep

  fun step1a cs =
    if endsWith (cs, explode "sses") then replace (cs, explode "sses", explode "ss")
    else if endsWith (cs, explode "ies") then replace (cs, explode "ies", explode "i")
    else if endsWith (cs, explode "ss") then cs
    else if endsWith (cs, explode "s") then chop (cs, 1)
    else cs

  fun step1b cs =
    if endsWith (cs, explode "eed") then
      (if measure (chop (cs, 1)) > 0 then chop (cs, 1) else cs)  (* eed -> ee when (m>0) *)
    else if endsWith (cs, explode "ed") andalso containsVowel (chop (cs, 2)) then
      step1bPost (chop (cs, 2))
    else if endsWith (cs, explode "ing") andalso containsVowel (chop (cs, 3)) then
      step1bPost (chop (cs, 3))
    else cs

  and step1bPost cs =
    if endsWith (cs, explode "at") then replace (cs, explode "at", explode "ate")
    else if endsWith (cs, explode "bl") then replace (cs, explode "bl", explode "ble")
    else if endsWith (cs, explode "iz") then replace (cs, explode "iz", explode "ize")
    else if endsDoubleConsonant cs
            andalso not (endsWith (cs, explode "l") orelse endsWith (cs, explode "s") orelse endsWith (cs, explode "z"))
    then chop (cs, 1)
    else if measure cs = 1 andalso endsCVC cs then cs @ [#"e"]
    else cs

  fun step1c cs =
    if endsWith (cs, explode "y") andalso containsVowel (chop (cs, 1))
    then chop (cs, 1) @ [#"i"]   (* y -> i *)
    else cs

  (* step2/3/4 suffix tables: (suffix, replacement, minMeasure) applied to first match *)
  fun applyTable (cs, table) =
    let
      fun go [] = cs
        | go ((suf, rep) :: rest) =
            if endsWith (cs, explode suf) then
              let val stem = chop (cs, String.size suf)
              in if measure stem > 0 then stem @ explode rep else cs end
            else go rest
    in go table end

  val table2 =
    [ ("ational","ate"), ("tional","tion"), ("enci","ence"), ("anci","ance"),
      ("izer","ize"), ("bli","ble"), ("alli","al"), ("entli","ent"),
      ("eli","e"), ("ousli","ous"), ("ization","ize"), ("ation","ate"),
      ("ator","ate"), ("alism","al"), ("iveness","ive"), ("fulness","ful"),
      ("ousness","ous"), ("aliti","al"), ("iviti","ive"), ("biliti","ble"),
      ("logi","log") ]

  val table3 =
    [ ("icate","ic"), ("ative",""), ("alize","al"), ("iciti","ic"),
      ("ical","ic"), ("ful",""), ("ness","") ]

  fun step4 cs =
    let
      val suffixes4 =
        [ "al","ance","ence","er","ic","able","ible","ant","ement","ment",
          "ent","ou","ism","ate","iti","ous","ive","ize" ]
      fun go [] =
            (* special case: "ion" only when preceded by s or t *)
            if endsWith (cs, explode "ion") then
              let val stem = chop (cs, 3)
              in if measure stem > 1
                    andalso (endsWith (stem, explode "s") orelse endsWith (stem, explode "t"))
                 then stem else cs end
            else cs
        | go (suf :: rest) =
            if endsWith (cs, explode suf) then
              let val stem = chop (cs, String.size suf)
              in if measure stem > 1 then stem else cs end
            else go rest
    in go suffixes4 end

  fun step5a cs =
    if endsWith (cs, explode "e") then
      let val stem = chop (cs, 1)
          val m = measure stem
      in if m > 1 then stem
         else if m = 1 andalso not (endsCVC stem) then stem
         else cs
      end
    else cs

  fun step5b cs =
    if measure cs > 1 andalso endsDoubleConsonant cs andalso endsWith (cs, explode "l")
    then chop (cs, 1) else cs

  fun porter word =
    let
      val w = String.map Char.toLower word
      val cs = explode w
    in
      if List.length cs <= 2 then w
      else
        let
          val cs = step1a cs
          val cs = step1b cs
          val cs = step1c cs
          val cs = applyTable (cs, table2)
          val cs = applyTable (cs, table3)
          val cs = step4 cs
          val cs = step5a cs
          val cs = step5b cs
        in implode cs end
    end

  (* --- Snowball English (Porter2) ---

     The algorithm of the Snowball project's english.sbl as shipped in Snowball
     1 and 2 (Snowball 3 changed the exception lists). Works on strings; a `y`
     that acts as a consonant is written `Y` until the end. *)
  local
    fun isV c = isVowelChar c orelse c = #"y"

    fun ends (w, suf) =
      let val n = String.size w and m = String.size suf
      in n >= m andalso String.extract (w, n - m, NONE) = suf end
    fun drop (w, k) = String.substring (w, 0, String.size w - k)
    fun hasVowel w = List.exists isV (String.explode w)
    fun lastIn (w, set) =
      w <> "" andalso Char.contains set (String.sub (w, String.size w - 1))

    (* The table entry with the longest suffix of w; no other entry is tried. *)
    fun longest (w, table) =
      List.foldl
        (fn ((suf, x), best) =>
           if ends (w, suf)
              andalso (case best of NONE => true
                                  | SOME (s, _) => String.size s < String.size suf)
           then SOME (suf, x) else best)
        NONE table

    fun markY w =
      let
        fun go (_, []) = []
          | go (prev, c :: cs) =
              let val c' = if c = #"y" andalso prev then #"Y" else c
              in c' :: go (isV c', cs) end
      in String.implode (go (true, String.explode w)) end   (* true: initial y *)

    (* The index just past the first non-vowel that follows a vowel, from i. *)
    fun pastVC (w, i) =
      let
        val n = String.size w
        fun skip p i = if i < n andalso p (String.sub (w, i)) then skip p (i + 1) else i
      in Int.min (n, skip isV (skip (not o isV) i) + 1) end

    (* R1 and R2 are the parts of the word from these indices on. *)
    fun regions w =
      let
        val p1 = case List.find (fn p => String.isPrefix p w) ["gener", "commun", "arsen"] of
                     SOME p => String.size p
                   | NONE => pastVC (w, 0)
      in (p1, pastVC (w, p1)) end

    (* ends in a short syllable *)
    fun endsShort w =
      let
        val n = String.size w
        fun v i = isV (String.sub (w, i))
      in
        if n = 2 then v 0 andalso not (v 1)
        else n > 2 andalso not (v (n - 3)) andalso v (n - 2) andalso not (v (n - 1))
             andalso not (lastIn (w, "wxY"))
      end

    fun s0 w =
      case longest (w, [("'", ()), ("'s", ()), ("'s'", ())]) of
          SOME (suf, _) => drop (w, String.size suf)
        | NONE => w

    fun s1a w =
      if ends (w, "sses") then drop (w, 2)
      else if ends (w, "ied") orelse ends (w, "ies")
      then drop (w, if String.size w > 4 then 2 else 1)
      else if ends (w, "us") orelse ends (w, "ss") then w
      else if ends (w, "s") andalso String.size w > 1 andalso hasVowel (drop (w, 2))
      then drop (w, 1)
      else w

    fun s1b (w, p1) =
      case longest (w, [("eed", true), ("eedly", true), ("ed", false), ("edly", false),
                        ("ing", false), ("ingly", false)]) of
          NONE => w
        | SOME (suf, true) =>
            let val stem = drop (w, String.size suf)
            in if String.size stem >= p1 then stem ^ "ee" else w end
        | SOME (suf, false) =>
            let val stem = drop (w, String.size suf)
            in
              if not (hasVowel stem) then w
              else if List.exists (fn e => ends (stem, e)) ["at", "bl", "iz"] then stem ^ "e"
              else if List.exists (fn e => ends (stem, e))
                        ["bb", "dd", "ff", "gg", "mm", "nn", "pp", "rr", "tt"]
              then drop (stem, 1)
              else if String.size stem = p1 andalso endsShort stem then stem ^ "e"
              else stem
            end

    fun s1c w =
      if String.size w > 2 andalso lastIn (w, "yY")
         andalso not (isV (String.sub (w, String.size w - 2)))
      then drop (w, 1) ^ "i" else w

    (* Suffix tables: the replacement, and a condition on the stem before it. *)
    fun always _ = true
    val s2 =
      List.map (fn (suf, rep) => (suf, (rep, always)))
        [ ("tional","tion"), ("enci","ence"), ("anci","ance"), ("abli","able"),
          ("entli","ent"), ("izer","ize"), ("ization","ize"), ("ational","ate"),
          ("ation","ate"), ("ator","ate"), ("alism","al"), ("aliti","al"),
          ("alli","al"), ("fulness","ful"), ("ousli","ous"), ("ousness","ous"),
          ("iveness","ive"), ("iviti","ive"), ("biliti","ble"), ("bli","ble"),
          ("fulli","ful"), ("lessli","less") ]
      @ [ ("ogi", ("og", fn stem => lastIn (stem, "l"))),
          ("li", ("", fn stem => lastIn (stem, "cdeghkmnrt"))) ]
    fun s3 p2 =
      List.map (fn (suf, rep) => (suf, (rep, always)))
        [ ("tional","tion"), ("ational","ate"), ("alize","al"), ("icate","ic"),
          ("iciti","ic"), ("ical","ic"), ("ful",""), ("ness","") ]
      @ [ ("ative", ("", fn stem => String.size stem >= p2)) ]
    val s4 =
      List.map (fn suf => (suf, ("", always)))
        [ "al", "ance", "ence", "er", "ic", "able", "ible", "ant", "ement",
          "ment", "ent", "ism", "ate", "iti", "ous", "ive", "ize" ]
      @ [ ("ion", ("", fn stem => lastIn (stem, "st"))) ]

    (* Apply the longest matching entry if its suffix lies in the region. *)
    fun apply (w, region, table) =
      case longest (w, table) of
          NONE => w
        | SOME (suf, (rep, ok)) =>
            let val stem = drop (w, String.size suf)
            in if String.size stem >= region andalso ok stem then stem ^ rep else w end

    fun s5 (w, p1, p2) =
      if w = "" then w
      else
        let val stem = drop (w, 1)
            val n = String.size stem
        in
          if ends (w, "e") andalso (n >= p2 orelse (n >= p1 andalso not (endsShort stem)))
             orelse ends (w, "ll") andalso n >= p2
          then stem else w
        end

    val exceptions =
      [ ("skis","ski"), ("skies","sky"), ("dying","die"), ("lying","lie"),
        ("tying","tie"), ("idly","idl"), ("gently","gentl"), ("ugly","ugli"),
        ("early","earli"), ("only","onli"), ("singly","singl"), ("sky","sky"),
        ("news","news"), ("howe","howe"), ("atlas","atlas"), ("cosmos","cosmos"),
        ("bias","bias"), ("andes","andes") ]

    (* words left alone once step 1a is done *)
    val exceptions1a =
      [ "inning", "outing", "canning", "herring", "earring", "proceed",
        "exceed", "succeed" ]
  in
    fun snowballEnglish word =
      let val w = String.map Char.toLower word
      in
        case List.find (fn (k, _) => k = w) exceptions of
            SOME (_, stem) => stem
          | NONE =>
              if String.size w <= 2 then w
              else
                let
                  val w = markY (if String.sub (w, 0) = #"'"
                                 then String.extract (w, 1, NONE) else w)
                  val (p1, p2) = regions w
                  val w = s1a (s0 w)
                in
                  if List.exists (fn e => e = w) exceptions1a then w
                  else
                    let
                      val w = s1c (s1b (w, p1))
                      val w = apply (w, p1, s2)
                      val w = apply (w, p1, s3 p2)
                      val w = apply (w, p2, s4)
                    in String.map Char.toLower (s5 (w, p1, p2)) end
                end
      end
  end

  val stem = porter
  fun stemAll ws = List.map porter ws
end
