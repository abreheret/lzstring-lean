/-
Port of the `lz-string` encoders (https://github.com/pieroxy/lz-string).
SPDX-FileCopyrightText: 2013 Pieroxy <pieroxy@pieroxy.net>
SPDX-License-Identifier: MIT
-/

import LZString.Core

namespace LZString

/-- `keyStrBase64`. `=` sits at index 64 and only ever reaches the alphabet as padding, never as a
code emitted by `compressToBase64`, which indexes it with six bits. -/
private def keyStrBase64 : Utf16 :=
  Utf16.ofString "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/="

/-- `keyStrUriSafe`, the 64-character alphabet with no padding character. -/
private def keyStrUriSafe : Utf16 :=
  Utf16.ofString "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+-$"

/-- `getBaseValue`: the index of a code unit in an alphabet. A code unit outside the alphabet is
`undefined` in the reference, which its bit masking turns into zero, so it maps to `0` here too. -/
private def baseValue (alphabet : Utf16) (c : UInt16) : Nat :=
  match (List.range alphabet.size).find? fun i => Utf16.codeAt alphabet i == c with
  | some i => i
  | none => 0

/-- `compressToUTF16`'s `charCodeAt (i) - 32`: a control character goes negative, and JavaScript
hands a negative operand to `&` as its two's-complement bit pattern. -/
private def utf16CharVal (c : Nat) : Nat :=
  if c < 32 then 0x100000000 + c - 32 else c - 32

/-- `compress`: sixteen bits per character, emitted as raw code units. -/
def compress (input : Utf16) : Utf16 :=
  compressCore input 16 fun a => a.toUInt16

/-- `decompress`. The reference hands back `null` both for the empty string and for a corrupt
stream; `none` covers both. -/
def decompress (data : Utf16) : Option Utf16 :=
  if data.size == 0 then
    none
  else
    decompressCore data 32768 fun i => (Utf16.codeAt data i).toNat

/-- `compressToBase64`, with the `=` padding that keeps the result valid Base64. -/
def compressToBase64 (input : Utf16) : Utf16 :=
  let res := compressCore input 6 fun a => Utf16.codeAt keyStrBase64 a
  res ++ padding (res.size % 4)
where
  padding (n : Nat) : Utf16 :=
    match n with
    | 0 => #[]
    | 1 => #[61, 61, 61]
    | 2 => #[61, 61]
    | _ => #[61]

/-- `decompressFromBase64`. The reference hands back `null` both for the empty string and for a
corrupt stream; `none` covers both. -/
def decompressFromBase64 (data : Utf16) : Option Utf16 :=
  if data.size == 0 then
    none
  else
    decompressCore data 32 fun i => baseValue keyStrBase64 (Utf16.codeAt data i)

/-- `compressToEncodedURIComponent`. -/
def compressToEncodedURIComponent (input : Utf16) : Utf16 :=
  compressCore input 6 fun a => Utf16.codeAt keyStrUriSafe a

/-- `decompressFromEncodedURIComponent`. -/
def decompressFromEncodedURIComponent (data : Utf16) : Option Utf16 :=
  if data.size == 0 then
    none
  else
    -- a URL decoder turns `+` into a space
    let data := data.map fun c => if c == 32 then 43 else c
    decompressCore data 32 fun i => baseValue keyStrUriSafe (Utf16.codeAt data i)

/-- `compressToUTF16`: fifteen bits per character shifted clear of the control range, plus the
trailing space the reference appends as a terminator. -/
def compressToUTF16 (input : Utf16) : Utf16 :=
  compressCore input 15 (fun a => (a + 32).toUInt16) ++ #[32]

/-- `decompressFromUTF16`. -/
def decompressFromUTF16 (data : Utf16) : Option Utf16 :=
  if data.size == 0 then
    none
  else
    decompressCore data 16384 fun i =>
      if i < data.size then utf16CharVal (data.getD i 0).toNat else 0

/-- `compressToBase64` on a Lean `String`; its payload is ASCII by construction. -/
def compressToBase64String (input : String) : String :=
  String.ofList ((compressToBase64 (Utf16.ofString input)).toList.map fun c => Char.ofNat c.toNat)

/-- `decompressFromBase64` on a Lean `String`. -/
def decompressFromBase64String? (input : String) : Option String :=
  (decompressFromBase64 (Utf16.ofString input)) >>= Utf16.toString?

/-- `compressToEncodedURIComponent` on a Lean `String`; its payload is ASCII by construction. -/
def compressToEncodedURIComponentString (input : String) : String :=
  String.ofList ((compressToEncodedURIComponent (Utf16.ofString input)).toList.map fun c =>
    Char.ofNat c.toNat)

/-- `decompressFromEncodedURIComponent` on a Lean `String`. -/
def decompressFromEncodedURIComponentString? (input : String) : Option String :=
  (decompressFromEncodedURIComponent (Utf16.ofString input)) >>= Utf16.toString?
