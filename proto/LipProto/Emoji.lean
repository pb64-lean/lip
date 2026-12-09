namespace LipProto.Emoji

/-- Canonical emoji entry shared between Lip backend Markdown rendering and the
`lean-wasm` frontend catalog/picker (matches `web/static/emoji.css`). -/
structure Entry where
  name : String
  code : String
  glyph : String
  aliases : Array String := #[]
  deriving BEq, Repr, Inhabited

def catalog : Array Entry := #[
  { name := "thumbs_up", code := "1f44d", glyph := "👍", aliases := #["+1", "thumbsup"] },
  { name := "thumbs_down", code := "1f44e", glyph := "👎", aliases := #["-1", "thumbsdown"] },
  { name := "smile", code := "1f604", glyph := "😄" },
  { name := "grinning", code := "1f600", glyph := "😀" },
  { name := "slightly_smiling_face", code := "1f642", glyph := "🙂", aliases := #["simple_smile"] },
  { name := "laughing", code := "1f606", glyph := "😆", aliases := #["satisfied"] },
  { name := "laughing_tears", code := "1f602", glyph := "😂", aliases := #["joy"] },
  { name := "wink", code := "1f609", glyph := "😉" },
  { name := "heart_eyes", code := "1f60d", glyph := "😍" },
  { name := "heart", code := "2764", glyph := "❤️" },
  { name := "blue_heart", code := "1f499", glyph := "💙" },
  { name := "fire", code := "1f525", glyph := "🔥" },
  { name := "tada", code := "1f389", glyph := "🎉", aliases := #["party_popper"] },
  { name := "raised_hands", code := "1f64c", glyph := "🙌" },
  { name := "clap", code := "1f44f", glyph := "👏" },
  { name := "wave", code := "1f44b", glyph := "👋" },
  { name := "rocket", code := "1f680", glyph := "🚀" },
  { name := "eyes", code := "1f440", glyph := "👀" },
  { name := "thinking", code := "1f914", glyph := "🤔", aliases := #["thinking_face"] },
  { name := "check", code := "2705", glyph := "✅", aliases := #["white_check_mark"] },
  { name := "check_mark", code := "2714", glyph := "✔️", aliases := #["heavy_check_mark"] },
  { name := "x", code := "274c", glyph := "❌", aliases := #["cross_mark"] },
  { name := "warning", code := "26a0", glyph := "⚠️" },
  { name := "100", code := "1f4af", glyph := "💯" },
  { name := "cry", code := "1f622", glyph := "😢" },
  { name := "sob", code := "1f62d", glyph := "😭" },
  { name := "pray", code := "1f64f", glyph := "🙏" },
  { name := "slightly_frowning_face", code := "1f641", glyph := "🙁" },
  { name := "sunglasses", code := "1f60e", glyph := "😎" },
  { name := "ok", code := "1f44c", glyph := "👌", aliases := #["ok_hand"] }
]

/-- Quick-reaction hover bar order (matching the UI layout). -/
def quickReactions : Array (String × String × String) := #[
  ("tada", "1f389", "🎉"),
  ("thumbs_up", "1f44d", "👍"),
  ("slightly_smiling_face", "1f642", "🙂")
]

/-- Look up `(emojiCode, unicodeGlyph)` by canonical name or alias. -/
def lookupByName (name : String) : Option (String × String) :=
  (catalog.find? fun e => e.name == name || e.aliases.contains name).map fun e => (e.code, e.glyph)

private def hexVal? (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (10 + c.toNat - 'a'.toNat)
  else if 'A' ≤ c && c ≤ 'F' then some (10 + c.toNat - 'A'.toNat)
  else none

/-- Resolve a unicode glyph from either an emoji name or dash-separated hex codepoints. -/
def glyphFor (emojiName emojiCode : String) : String :=
  match catalog.find? fun e => e.name == emojiName || e.aliases.contains emojiName || e.code == emojiCode with
  | some e => e.glyph
  | none =>
    let parts := emojiCode.splitOn "-"
    let chars := parts.filterMap fun hex =>
      let val := hex.toList.foldl (init := some 0) fun acc c =>
        match acc, hexVal? c with
        | some a, some d => some (a * 16 + d)
        | _, _ => none
      val.bind fun n => if n > 0 && n < 0x110000 then some (Char.ofNat n) else none
    if chars.isEmpty then s!":{emojiName}:" else String.ofList chars

end LipProto.Emoji
