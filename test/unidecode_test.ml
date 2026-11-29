open Alcotest

let lower expected s () = (check string) s expected (Name.lower s)

let crushed latin s () =
  (check string) s (Name.crush_lower latin) (Name.crush_lower s)

let former expected s () = (check string) s expected (Name.former_lower s)

let restored () =
  ignore (Name.former_lower "Weiß");
  (check string) "Weiß" "weiss" (Name.lower "Weiß")

let v =
  [
    ( "unidecode",
      [
        test_case "Ḣ" `Quick (lower "hugh" "Ḣugh");
        test_case "Ή" `Quick (lower "era" "Ήρα");
        test_case "ΰ" `Quick (lower "u" "ΰ");
        test_case "ẞ" `Quick (lower "weiss" "WEIẞ");
        test_case "ß" `Quick (lower "weiss" "Weiß");
        test_case "ю" `Quick (lower "kryouger" "Крюгер");
        test_case "Љ" `Quick (lower "ljoubitsa" "Љубица");
        test_case "Ș" `Quick (lower "stefan" "Ștefan");
        test_case "Ş" `Quick (lower "stefan" "Ştefan");
        test_case "ї" `Quick (lower "i" "ї");
        test_case "ſ" `Quick (lower "christian" "Chriſtian");
        test_case "ʉ" `Quick (lower "u" "ʉ");
        test_case "ἀ" `Quick (lower "a" "ἀ");
        test_case "kasra" `Quick (lower "al bin ali" "\u{0650}Al Bin Ali");
        test_case "Ζ" `Quick (lower "zoe" "Ζωή");
        test_case "Ь" `Quick (lower "igor" "Игорь");
        test_case "Ь capital" `Quick (lower "igor" "ИГОРЬ");
        test_case "Ъ final" `Quick (lower "petr" "Петръ");
        test_case "Ъ vowel" `Quick (lower "obekt" "объект");
        test_case "Ъ Bulgarian" `Quick (lower "tarnovo" "Търново");
        test_case "Ъ Bulgarian capital" `Quick (lower "tarnovo" "ТЪРНОВО");
        test_case "Ŋ" `Quick (lower "ngana" "Ŋana");
        test_case "Ə" `Quick (lower "aliyev" "Əliyev");
        test_case "Ȝ" `Quick (lower "menzies" "Menȝies");
        test_case "Ɓ" `Quick (lower "bello" "Ɓello");
        test_case "Ǯ" `Quick (lower "z" "Ǯ");
        test_case "Є" `Quick (lower "yevgen" "Євген");
        test_case "Ѳ" `Quick (lower "fedor" "Ѳедоръ");
        test_case "Ѣ" `Quick (lower "aleksei" "Алексѣй");
        test_case "Қ" `Quick (lower "kazak" "Қазақ");
        test_case "և" `Quick (lower "erevan" "Երևան");
        test_case "Georgian" `Quick (lower "chevardnadze" "შევარდნაძე");
        test_case "Georgian as Russian" `Quick
          (lower (Name.lower "Джугашвили") "ჯუღაშვილი");
        test_case "mtavruli" `Quick (lower "chevardnadze" "ᲨᲔᲕᲐᲠᲓᲜᲐᲫᲔ");
        test_case "ﬃ" `Quick (lower "griffin" "Griﬃn");
        test_case "Ǆ" `Quick (lower "dzemal" "Ǆemal");
        test_case "ª" `Quick (lower "ma jose" "Mª José");
        test_case "ᵗ" `Quick (lower "st jean" "Sᵗ Jean");
        test_case "Ⅻ" `Quick (lower "louis xii" "Louis Ⅻ");
        test_case "ϲ" `Quick (lower "s" "ϲ");
        test_case "mathematical" `Quick (lower "𝐀" "𝐀");
        test_case "fullwidth" `Quick (lower "Ａ" "Ａ");
        test_case "Hebrew" `Quick (lower "khn" "כהן");
        test_case "Hebrew points" `Quick (lower "khn" "כֹּהֵן");
        test_case "Hebrew crushed" `Quick (crushed "Cohen" "כהן");
        test_case "Arabic crushed" `Quick (crushed "Mohamed" "محمد");
        test_case "Arabic" `Quick (lower "mhmd" "محمد");
        test_case "Arabic harakat" `Quick (lower "mhmd" "مُحَمَّد");
        test_case "Arabic hamza" `Quick (lower "ahmd" "أحمد");
        test_case "Arabic forms" `Quick (lower "mhmd" "ﻣﺤﻤﺪ");
        test_case "東京" `Quick (lower "東京" "東京");
        test_case "が" `Quick (lower "が" "が");
        test_case "no-break space" `Quick
          (lower "jean\u{00A0}ii" "Jean\u{00A0}II");
      ] );
    ( "former",
      [
        test_case "ß" `Quick (former "weisz" "Weiß");
        test_case "ẞ" `Quick (former "weis" "WEIẞ");
        test_case "Ḣ" `Quick (former "gugh" "Ḣugh");
        test_case "Ή" `Quick (former "hra" "Ήρα");
        test_case "ю" `Quick (former "kryuger" "Крюгер");
        test_case "Ș" `Quick (former "Ștefan" "Ștefan");
        test_case "Ζ" `Quick (former "dzon" "Ζωή");
        test_case "Ь" `Quick (former "igor'" "Игорь");
        test_case "Ъ" `Quick (former "petrъ" "Петръ");
        test_case "Ŋ" `Quick (former "nana" "Ŋana");
        test_case "added left" `Quick (former "Əliyev" "Əliyev");
        test_case "compatibility left" `Quick (former "griﬃn" "Griﬃn");
        test_case "unchanged" `Quick (former "muller" "Müller");
        test_case "restored" `Quick restored;
      ] );
  ]
