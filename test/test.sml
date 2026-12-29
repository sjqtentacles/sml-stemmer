structure Tests =
struct
  open Harness
  structure S = Stemmer
  fun run () =
  let
    val () = section "Porter reference stems"
    val () = checkString "caresses->caress" ("caress", S.porter "caresses")
    val () = checkString "ponies->poni" ("poni", S.porter "ponies")
    val () = checkString "ties->ti" ("ti", S.porter "ties")
    val () = checkString "caress->caress" ("caress", S.porter "caress")
    val () = checkString "cats->cat" ("cat", S.porter "cats")
    val () = checkString "cat->cat" ("cat", S.porter "cat")
    val () = checkString "feed->feed" ("feed", S.porter "feed")
    val () = checkString "agreed->agre" ("agre", S.porter "agreed")
    val () = checkString "plastered->plaster" ("plaster", S.porter "plastered")
    val () = checkString "motoring->motor" ("motor", S.porter "motoring")
    val () = checkString "happy->happi" ("happi", S.porter "happy")
    val () = checkString "relational->relat" ("relat", S.porter "relational")
    val () = checkString "vietnamization->vietnam" ("vietnam", S.porter "vietnamization")
    val () = checkString "rate->rate" ("rate", S.porter "rate")
    val () = checkString "controll->control" ("control", S.porter "controll")
    val () = checkString "roll->roll" ("roll", S.porter "roll")

    val () = section "Porter measure-gated steps"
    val () = checkString "conflated->conflat" ("conflat", S.porter "conflated")
    val () = checkString "troubled->troubl" ("troubl", S.porter "troubled")
    val () = checkString "running->run" ("run", S.porter "running")
    val () = checkString "hopping->hop" ("hop", S.porter "hopping")
    val () = checkString "falling->fall" ("fall", S.porter "falling")
    val () = checkString "happiness->happi" ("happi", S.porter "happiness")

    val () = section "stem alias and stemAll"
    val () = checkString "stem == porter" (S.porter "running", S.stem "running")
    val () = checkStringList "stemAll" (["cat","poni"], S.stemAll ["cats","ponies"])

    val () = section "Snowball English"
    val () = checkString "snowball identity on test" (S.porter "test", S.snowballEnglish "test")
    val () = checkString "snowball strips apostrophe-s" (S.porter "dog", S.snowballEnglish "dog's")

    (* Expected stems were produced by the Snowball project's own C stemmer
       (the "english" dictionary shipped with PostgreSQL 16). *)
    fun snow (word, stem) =
      checkString (word ^ "->" ^ stem) (stem, S.snowballEnglish word)
    val () = section "Snowball English: whole-word exceptions"
    val () = List.app snow
      [ ("skis","ski"), ("skies","sky"), ("dying","die"), ("lying","lie")
      , ("tying","tie"), ("idly","idl"), ("gently","gentl"), ("ugly","ugli")
      , ("early","earli"), ("only","onli"), ("singly","singl")
      , ("sky","sky"), ("news","news"), ("howe","howe"), ("atlas","atlas")
      , ("cosmos","cosmos"), ("bias","bias"), ("andes","andes") ]
    val () = section "Snowball English: left alone after step 1a"
    val () = List.app snow
      [ ("inning","inning"), ("innings","inning"), ("outing","outing")
      , ("canning","canning"), ("herring","herring"), ("earring","earring")
      , ("proceed","proceed"), ("exceed","exceed"), ("succeeds","succeed") ]
    val () = section "Snowball English: short words, y and apostrophes"
    val () = List.app snow
      [ ("s'","s'"), ("'s","'s"), ("dog's","dog"), ("dogs'","dog")
      , ("'tis","tis"), ("y","y"), ("by","by"), ("say","say")
      , ("sayings","say"), ("youth","youth"), ("yes","yes")
      , ("boyish","boyish"), ("cry","cri") ]
    val () = section "Snowball English: steps 1a and 1b"
    val () = List.app snow
      [ ("caresses","caress"), ("ties","tie"), ("cries","cri")
      , ("gas","gas"), ("this","this"), ("gaps","gap"), ("kiwis","kiwi")
      , ("bus","bus"), ("agreed","agre"), ("feed","feed")
      , ("proceedingly","proceed"), ("fairly","fair")
      , ("luxuriated","luxuri"), ("troubled","troubl"), ("hopping","hop")
      , ("hoping","hope"), ("fizzed","fizz"), ("bed","bed"), ("sing","sing") ]
    val () = section "Snowball English: steps 2 to 5"
    val () = List.app snow
      [ ("generously","generous"), ("generation","generat")
      , ("communism","communism"), ("arsenal","arsenal")
      , ("national","nation"), ("relational","relat")
      , ("fluently","fluentli"), ("conformably","conform")
      , ("radically","radic"), ("analogy","analog"), ("apology","apolog")
      , ("hopefully","hope"), ("restlessly","restless"), ("quickly","quick")
      , ("formalize","formal"), ("formative","format"), ("negative","negat")
      , ("electricity","electr"), ("goodness","good")
      , ("replacement","replac"), ("adoption","adopt")
      , ("communion","communion"), ("rate","rate"), ("control","control")
      , ("roll","roll"), ("knightly","knight") ]
    val () = checkString "input is lowercased" ("generous", S.snowballEnglish "GENEROUSLY")
    val () = checkString "empty word" ("", S.snowballEnglish "")
  in Harness.run () end
end
