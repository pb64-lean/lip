import Lean

namespace Lip.Markdown

def escapeHtml (value : String) : String :=
  value.replace "&" "&amp;" |>.replace "<" "&lt;" |>.replace ">" "&gt;"
    |>.replace "\"" "&quot;" |>.replace "'" "&#39;"

private def escapeChar : Char → String
  | '&' => "&amp;"
  | '<' => "&lt;"
  | '>' => "&gt;"
  | '"' => "&quot;"
  | '\'' => "&#39;"
  | c => String.singleton c

private def starts (input markerPrefix : List Char) : Bool :=
  match input, markerPrefix with
  | _, [] => true
  | a :: input, b :: markerPrefix => a == b && starts input markerPrefix
  | [], _ :: _ => false

private def delimited (input delimiter : List Char) : Option (List Char × List Char) :=
  let rec scan (remaining acc : List Char) : Option (List Char × List Char) :=
    if starts remaining delimiter then some (acc.reverse, remaining.drop delimiter.length)
    else match remaining with
    | [] => none
    | c :: rest => scan rest (c :: acc)
  scan input []

private def safeLink (target : String) : Bool :=
  let lower := target.toLower
  !(target.contains '\\') && !target.toList.any Char.isWhitespace &&
    (lower.startsWith "https://" || lower.startsWith "http://" || lower.startsWith "mailto:" ||
      lower.startsWith "#" || (lower.startsWith "/" && !lower.startsWith "//"))

private def bareLink (input : List Char) : String × List Char :=
  let raw := input.takeWhile fun c => !(c.isWhitespace || "<>\"'".contains c)
  let ending := raw.reverse.takeWhile fun c => ".,;:!?)]".contains c
  let base := raw.take (raw.length - ending.length)
  (String.ofList base, input.drop base.length)

/-- Common Zulip emoji aliases used in message rendering and API reactions. -/
def emoji (name : String) : Option (String × String) :=
  match name with
  | "thumbs_up" | "+1" | "thumbsup" => some ("1f44d", "👍")
  | "thumbs_down" | "-1" | "thumbsdown" => some ("1f44e", "👎")
  | "smile" => some ("1f604", "😄")
  | "grinning" => some ("1f600", "😀")
  | "slightly_smiling_face" | "simple_smile" => some ("1f642", "🙂")
  | "laughing" | "satisfied" => some ("1f606", "😆")
  | "laughing_tears" | "joy" => some ("1f602", "😂")
  | "wink" => some ("1f609", "😉")
  | "heart_eyes" => some ("1f60d", "😍")
  | "heart" => some ("2764", "❤️")
  | "blue_heart" => some ("1f499", "💙")
  | "fire" => some ("1f525", "🔥")
  | "tada" => some ("1f389", "🎉")
  | "raised_hands" => some ("1f64c", "🙌")
  | "clap" => some ("1f44f", "👏")
  | "wave" => some ("1f44b", "👋")
  | "rocket" => some ("1f680", "🚀")
  | "eyes" => some ("1f440", "👀")
  | "thinking" | "thinking_face" => some ("1f914", "🤔")
  | "check" | "white_check_mark" => some ("2705", "✅")
  | "check_mark" | "heavy_check_mark" => some ("2714", "✔️")
  | "x" => some ("274c", "❌")
  | "cross_mark" => some ("274c", "❌")
  | "warning" => some ("26a0", "⚠️")
  | "100" => some ("1f4af", "💯")
  | "cry" => some ("1f622", "😢")
  | "sob" => some ("1f62d", "😭")
  | "pray" => some ("1f64f", "🙏")
  | "party_popper" => some ("1f389", "🎉")
  | "slightly_frowning_face" => some ("1f641", "🙁")
  | "sunglasses" => some ("1f60e", "😎")
  | "ok" | "ok_hand" => some ("1f44c", "👌")
  | _ => none

def mentionId (value : String) : Option Nat :=
  ((value.splitOn "|").getLast?).bind String.toNat?

abbrev MentionResolver := String → Option (Nat × String)

private def renderMention (resolve : MentionResolver) (value : String) (silent : Bool) :
    Option String := do
  if ["all", "everyone", "channel", "stream", "topic"].contains value.toLower then
    return "<span class=\"user-mention\" data-user-id=\"*\">@" ++ escapeHtml value ++ "</span>"
  let (id, name) ← resolve value
  let className := if silent then "user-mention silent" else "user-mention"
  let markerPrefix := if silent then "" else "@"
  return s!"<span class=\"{className}\" data-user-id=\"{id}\">{markerPrefix}{escapeHtml name}</span>"

private def linkParts (input : List Char) : Option (String × String × List Char) := do
  let (label, rest) ← delimited input [']', '(']
  let (target, rest) ← delimited rest [')']
  let target := (String.ofList target).trimAscii.toString
  if safeLink target then some (String.ofList label, target, rest) else none

private partial def renderInline (resolve : MentionResolver) (input : List Char) (level : Nat := 0) :
    String := Id.run do
  if level >= 12 then
    return escapeHtml (String.ofList input)
  let mut output := ""
  let mut remaining := input
  repeat
    let c :: rest := remaining | break
    if c == '\\' && rest.head?.any (fun next => "\\`*_{}[]()#+-.!>~".contains next) then
      if let next :: tail := rest then
        output := output ++ escapeChar next
        remaining := tail
        continue
    if c == '`' then
      let marker := remaining.takeWhile (· == '`')
      if let some (value, tail) := delimited (remaining.drop marker.length) marker then
        output := output ++ "<code>" ++ escapeHtml (String.ofList value) ++ "</code>"
        remaining := tail
        continue
      output := output ++ String.ofList marker
      remaining := remaining.drop marker.length
      continue
    if c == '@' then
      let silent := starts rest ['_', '*', '*']
      let marker := if silent then ['_', '*', '*'] else ['*', '*']
      if starts rest marker then
        if let some (value, tail) := delimited (rest.drop marker.length) ['*', '*'] then
          if let some html := renderMention resolve (String.ofList value) silent then
            output := output ++ html
            remaining := tail
            continue
    let image := c == '!' && starts rest ['[']
    if c == '[' || image then
      if let some (label, target, tail) := linkParts (if image then rest.drop 1 else rest) then
        let target := escapeHtml target
        output := output ++ if image then
          s!"<div class=\"message_inline_image\"><a href=\"{target}\"><img src=\"{target}\" alt=\"{escapeHtml label}\"></a></div>"
        else s!"<a href=\"{target}\">{renderInline resolve label.toList (level + 1)}</a>"
        remaining := tail
        continue
    if (c == 'h' && (starts remaining "https://".toList || starts remaining "http://".toList)) then
      let (url, tail) := bareLink remaining
      if safeLink url then
        let escaped := escapeHtml url
        output := output ++ s!"<a href=\"{escaped}\">{escaped}</a>"
        remaining := tail
        continue
    if c == ':' then
      let token := rest.takeWhile fun t => t.isAlphanum || "_+-".contains t
      if token.length <= 64 && (rest.drop token.length).head? == some ':' then
        let name := String.ofList token
        if let some (code, glyph) := emoji name then
          output := output ++ s!"<span class=\"emoji emoji-{code}\" title=\":{name}:\">{glyph}</span>"
          remaining := rest.drop (token.length + 1)
          continue
    if c == '*' || c == '_' || c == '~' then
      let repeated := rest.head? == some c
      let hasMarker := c != '~' || repeated
      let marker := if repeated then [c, c] else [c]
      if hasMarker then
        if let some (value, tail) := delimited (remaining.drop marker.length) marker then
          if !value.isEmpty && !value.head?.any Char.isWhitespace && !value.getLast?.any Char.isWhitespace then
            let tag := if c == '~' then "del" else if repeated then "strong" else "em"
            output := output ++ s!"<{tag}>{renderInline resolve value (level + 1)}</{tag}>"
            remaining := tail
            continue
    output := output ++ escapeChar c
    remaining := rest
  return output

private def listMarker (line : String) : Option (String × String) := do
  if line.startsWith "- " || line.startsWith "* " || line.startsWith "+ " then
    return ("ul", (line.drop 2).toString)
  let digits := line.toList.takeWhile Char.isDigit
  let rest := line.drop digits.length |>.toString
  if !digits.isEmpty && rest.startsWith ". " then some ("ol", (rest.drop 2).toString) else none

private def heading (line : String) : Option (Nat × String) := do
  let markerPrefix := line.toList.takeWhile (· == '#')
  let rest := (line.drop markerPrefix.length).toString
  if markerPrefix.length > 0 && markerPrefix.length <= 6 && rest.startsWith " " then
    some (markerPrefix.length, rest.trimAscii.toString)
  else none

private def startsBlock (line : String) : Bool :=
  line.trimAscii.isEmpty || line.startsWith "```" || line.startsWith "> " ||
    (listMarker line).isSome || (heading line).isSome

private partial def renderBlocks (resolve : MentionResolver) (input : List String) (depth : Nat := 0) :
    List String := Id.run do
  let mut output := []
  let mut remaining := input
  repeat
    let line :: rest := remaining | break
    remaining := rest
    if line.trimAscii.isEmpty then
      continue
    if line.startsWith "```" then
      let lines := rest.takeWhile (fun next => !next.startsWith "```")
      let language := (line.drop 3).trimAscii.toString
      let attr := if language.isEmpty || !language.toList.all (fun c => c.isAlphanum || "_-".contains c)
        then "" else s!" class=\"language-{escapeHtml language}\""
      let code := escapeHtml (String.intercalate "\n" lines)
      output := (s!"<div class=\"codehilite\"><pre><code{attr}>{code}\n</code></pre></div>") :: output
      remaining := rest.drop (lines.length + 1)
      continue
    if line.startsWith "> " && depth < 12 then
      let lines := rest.takeWhile (·.startsWith "> ")
      let quoted := (line :: lines).map (fun next => (next.drop 2).toString)
      let inner := String.intercalate "\n" (renderBlocks resolve quoted (depth + 1))
      output := s!"<blockquote>{inner}</blockquote>" :: output
      remaining := rest.drop lines.length
      continue
    if let some (tag, item) := listMarker line then
      let lines := rest.takeWhile fun next => (listMarker next).any (·.1 == tag)
      let items := item :: lines.filterMap (fun next => (listMarker next).map Prod.snd)
      let content := items.map (fun next => s!"<li>{renderInline resolve next.toList}</li>")
      output := s!"<{tag}>\n{String.intercalate "\n" content}\n</{tag}>" :: output
      remaining := rest.drop lines.length
      continue
    if let some (size, content) := heading line then
      output := s!"<h{size}>{renderInline resolve content.toList}</h{size}>" :: output
      continue
    let lines := rest.takeWhile (fun next => !startsBlock next)
    let content := (line :: lines).map (fun next => renderInline resolve next.toList)
    output := s!"<p>{String.intercalate "<br>\n" content}</p>" :: output
    remaining := rest.drop lines.length
  return output.reverse

def render (value : String) (resolve : MentionResolver := fun _ => none) : String :=
  let value := (value.replace "\r\n" "\n").replace "\r" "\n"
  String.intercalate "\n" (renderBlocks resolve (value.splitOn "\n"))

end Lip.Markdown
