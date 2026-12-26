/-
Round-trip and JavaScript-compatibility tests for the `lz-string` port. Run with `lake exe
lzstring_test`. The golden payloads in `LZString/Golden.lean` come from the published JavaScript
implementation, so passing them in both directions is what establishes wire compatibility.
-/

import LZString
import LZString.Golden

open LZString

/-- The port has to reproduce each recorded JavaScript payload exactly, and read it back. -/
private def goldenChecks (c : Golden.Case) : List (String × Bool) :=
  let n := fun (s : String) => c.name ++ "/" ++ s
  [ (n "compress", compress c.plain == c.raw),
    (n "decompress", decompress c.raw == some c.plain),
    (n "compressToBase64", compressToBase64 c.plain == c.base64),
    (n "decompressFromBase64", decompressFromBase64 c.base64 == some c.plain),
    (n "compressToEncodedURIComponent", compressToEncodedURIComponent c.plain == c.uriSafe),
    (n "decompressFromEncodedURIComponent", decompressFromEncodedURIComponent c.uriSafe == some c.plain),
    (n "compressToUTF16", compressToUTF16 c.plain == c.utf16),
    (n "decompressFromUTF16", decompressFromUTF16 c.utf16 == some c.plain) ]

private def roundTrip (label : String) (s : String) : List (String × Bool) :=
  let u := Utf16.ofString s
  let ok (o : Option Utf16) : Bool := (o >>= Utf16.toString?) == some s
  [ (label ++ "/raw", ok (decompress (compress u))),
    (label ++ "/base64", ok (decompressFromBase64 (compressToBase64 u))),
    (label ++ "/uriSafe", ok (decompressFromEncodedURIComponent (compressToEncodedURIComponent u))),
    (label ++ "/utf16", ok (decompressFromUTF16 (compressToUTF16 u))) ]

/-- Strings a Lean `String` can hold, including the non-BMP ones that make the UTF-16 encoding of
the reference observable. -/
private def corpus : List (String × String) :=
  [ ("empty", ""),
    ("ascii", "hello world"),
    ("repeated", String.ofList (List.replicate 200 'a')),
    ("latin", "café, déjà vu, l'Ångström"),
    ("cjk", "日本語のテキスト、日本語のテキスト"),
    ("emoji", "😀🎉🚀"),
    ("mixed", "naïve 日本語 😀 mix"),
    ("prose", "the quick brown fox jumps over the lazy dog, the quick brown fox, lazy dog") ]

/-- The `String`-level entry points, and the UTF-16 length semantics they rest on. -/
private def stringChecks : List (String × Bool) :=
  [ ("js_length_of_emoji", (Utf16.ofString "😀").size == 2),
    ("js_length_of_cjk", (Utf16.ofString "日本語").size == 3),
    ("roundtrip_ofString", Utf16.toString? (Utf16.ofString "café 😀") == some "café 😀"),
    ("base64_string", decompressFromBase64String? (compressToBase64String "hello world")
      == some "hello world"),
    ("uriSafe_string",
      decompressFromEncodedURIComponentString? (compressToEncodedURIComponentString "café 😀")
        == some "café 😀"),
    ("uriSafe_plus_decoded_as_space",
      let plain := "{\"user\":\"u1\",\"page\":7,\"q\":\"lean 1\"}"
      let queryDecoded := (compressToEncodedURIComponentString plain).replace "+" " "
      decompressFromEncodedURIComponentString? queryDecoded == some plain),
    ("empty_raw", compress #[] == #[16384]),
    ("base64_padding", (compressToBase64 (Utf16.ofString "hello world")).size % 4 == 0),
    ("corrupt_stream", decompress #[] == none) ]

def main : IO UInt32 := do
  let results :=
    Golden.cases.flatMap goldenChecks
      ++ (corpus.flatMap fun p => roundTrip p.fst p.snd)
      ++ stringChecks
  for (name, ok) in results do
    unless ok do
      IO.println s!"FAIL  {name}"
  let failed := results.filter fun (_, ok) => !ok
  IO.println s!"{results.length - failed.length}/{results.length} checks passed"
  return if failed.isEmpty then 0 else 1
