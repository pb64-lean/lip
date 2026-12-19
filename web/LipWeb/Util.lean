import LipProto.Avatar
import LipProto.Emoji
import LipWeb.Model

namespace LipWeb.Util

open Lean

def trimStr (s : String) : String :=
  s.trimAscii.toString

def normalizeTopic (s : String) (emptyTopicDisplayName : String := defaultEmptyTopicDisplayName) : String :=
  let topic := trimStr s
  if topic == emptyTopicDisplayName then "" else topic

/-- Compare names case-insensitively only after resolving the exact alias. -/
def topicKey (s : String) (emptyTopicDisplayName : String := defaultEmptyTopicDisplayName) : String :=
  (normalizeTopic s emptyTopicDisplayName).toLower

def containsCI (haystack needle : String) : Bool :=
  let h := haystack.toLower
  let n := needle.toLower
  n.isEmpty || (h.splitOn n).length > 1

def hexChar (n : Nat) : Char :=
  if n < 10 then Char.ofNat ('0'.toNat + n)
  else Char.ofNat ('A'.toNat + n - 10)

def urlEncode (s : String) : String :=
  let bytes := s.toUTF8
  Id.run do
    let mut out := ""
    for i in [:bytes.size] do
      let b := bytes[i]!.toNat
      let c := Char.ofNat b
      if b < 128 && (c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~') then
        out := out.push c
      else
        out := out ++ s!"%{hexChar (b / 16)}{hexChar (b % 16)}"
    return out

private def hexVal (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (10 + c.toNat - 'a'.toNat)
  else if 'A' ≤ c && c ≤ 'F' then some (10 + c.toNat - 'A'.toNat)
  else none

def urlDecode (s : String) : String :=
  let chars := s.toList
  Id.run do
    let mut bytes : ByteArray := ByteArray.empty
    let mut rest := chars
    repeat
      match rest with
      | [] => break
      | '%' :: a :: b :: tail =>
        match hexVal a, hexVal b with
        | some hi, some lo =>
          bytes := bytes.push (UInt8.ofNat (hi * 16 + lo))
          rest := tail
        | _, _ =>
          bytes := bytes ++ "%".toUTF8
          rest := a :: b :: tail
      | '+' :: tail =>
        bytes := bytes.push (UInt8.ofNat ' '.toNat)
        rest := tail
      | c :: tail =>
        bytes := bytes ++ (String.singleton c).toUTF8
        rest := tail
    return (String.fromUTF8? bytes).getD s

def encodeForm (pairs : List (String × String)) : String :=
  String.intercalate "&" (pairs.map fun (k, v) => urlEncode k ++ "=" ++ urlEncode v)

def encodeQuery (pairs : List (String × String)) : String :=
  if pairs.isEmpty then "" else "?" ++ encodeForm pairs

def slugify (name : String) : String :=
  let chars := name.toLower.toList.map fun c =>
    if c.isAlphanum then c else '-'
  let raw := String.ofList chars
  let parts := (raw.splitOn "-").filter (!·.isEmpty)
  let joined := String.intercalate "-" parts
  if joined.isEmpty then "channel" else joined

def stripHtml (html : String) : String := Id.run do
  let mut out := ""
  let mut inTag := false
  let mut prevSpace := true
  for c in html.toList do
    if c == '<' then
      inTag := true
      if !prevSpace then
        out := out.push ' '
        prevSpace := true
    else if c == '>' then
      inTag := false
    else if !inTag then
      if c.isWhitespace then
        if !prevSpace then
          out := out.push ' '
          prevSpace := true
      else
        out := out.push c
        prevSpace := false
  let unescaped := out
    |>.replace "&amp;" "&"
    |>.replace "&lt;" "<"
    |>.replace "&gt;" ">"
    |>.replace "&quot;" "\""
    |>.replace "&#39;" "'"
    |>.replace "&nbsp;" " "
  return trimStr unescaped

def collapseWhitespace (s : String) : String := Id.run do
  let mut out := ""
  let mut prevSpace := true
  for c in s.toList do
    if c.isWhitespace then
      if !prevSpace then
        out := out.push ' '
        prevSpace := true
    else
      out := out.push c
      prevSpace := false
  return trimStr out

/-- Generate a Slack-mode thread topic name from message content (matching `slack_mode.ts`). -/
def generateThreadTopic (renderedHtml senderFullName : String) (existingTopics : Array String)
    (emptyTopicDisplayName : String := defaultEmptyTopicDisplayName) : String :=
  let plain := collapseWhitespace (stripHtml renderedHtml)
  let base :=
    if plain.isEmpty then
      (s!"Thread from {if senderFullName.isEmpty then "message" else senderFullName}".take 60).toString
    else if plain.length > 50 then
      String.ofList (plain.toList.take 49) ++ "…"
    else plain
  let existsCI (cand : String) : Bool :=
    let key := topicKey cand emptyTopicDisplayName
    key.isEmpty || existingTopics.any (fun t => topicKey t emptyTopicDisplayName == key)
  if !existsCI base then base
  else Id.run do
    for n in [2:existingTopics.size + 3] do
      let suffix := s!" ({n})"
      let maxBase := if 60 > suffix.length then 60 - suffix.length else 10
      let prefixStr := if base.length > maxBase then String.ofList (base.toList.take maxBase) else base
      let cand := prefixStr ++ suffix
      if !existsCI cand then return cand
    return base ++ " (thread)"

def sortDedupNat (xs : Array Nat) : Array Nat :=
  let sorted := xs.qsort (· < ·)
  sorted.foldl (init := #[]) fun acc x =>
    if acc.back? == some x then acc else acc.push x

def normalizeDmIds (selfId : Nat) (ids : Array Nat) : Array Nat :=
  let others := sortDedupNat (ids.filter (· != selfId))
  if others.isEmpty && !ids.isEmpty then #[selfId] else others

def dmKey (userIds : Array Nat) : String :=
  String.intercalate "," ((sortDedupNat userIds).toList.map toString)

private def anchorSuffix (anchor : Option Nat) : String :=
  (anchor.map fun id => s!"/near/{id}").getD ""

def routeHash : ViewRoute → Array Channel → String
  | .near id, _ => s!"#narrow/near/{id}"
  | .channel sid anchor, channels =>
    let slug := (channels.find? (·.id == sid)).map (fun c => slugify c.name) |>.getD "channel"
    s!"#narrow/channel/{sid}-{slug}{anchorSuffix anchor}"
  | .topic sid topic anchor, channels =>
    let slug := (channels.find? (·.id == sid)).map (fun c => slugify c.name) |>.getD "channel"
    s!"#narrow/channel/{sid}-{slug}/topic/{urlEncode topic}{anchorSuffix anchor}"
  | .dm ids, _ => s!"#narrow/dm/{dmKey ids}"
  | .mentions, _ => "#narrow/is/mentioned"
  | .saved, _ => "#narrow/is/starred"
  | .search q, _ => s!"#narrow/search/{urlEncode q}"
  | .drafts, _ => "#drafts"
  | .channels tab, _ => if tab == "subscribed" then "#channels/subscribed"
    else if tab == "create" then "#channels/new"
    else "#channels/available"
  | .settings, _ => "#settings"

private def parseLeadingNat (s : String) : Option Nat :=
  let digits := String.ofList (s.toList.takeWhile Char.isDigit)
  if digits.isEmpty then none else digits.toNat?

def parseHash (rawHash : String) (selfId : Nat := 0) : Option ViewRoute :=
  let cleaned := if rawHash.startsWith "#" then (rawHash.drop 1).toString else rawHash
  let parts := (cleaned.splitOn "/").filter (!·.isEmpty)
  match parts with
  | [] => none
  | ["drafts"] => some .drafts
  | ["settings"] | "settings" :: _ => some .settings
  | ["channels"] | ["channels", "available"] => some (.channels "available")
  | ["channels", "subscribed"] => some (.channels "subscribed")
  | ["channels", "new"] => some (.channels "create")
  | "narrow" :: rest =>
    match rest with
    | ["near", id] | ["id", id] => id.toNat?.map .near
    | "channel" :: seg :: tail | "stream" :: seg :: tail => do
      let sid ← parseLeadingNat seg
      match tail with
      | ["topic", topic, "near", id] => return .topic sid (urlDecode topic) (some (← id.toNat?))
      | ["topic", topic] => return .topic sid (urlDecode topic)
      | ["near", id] => return .channel sid (some (← id.toNat?))
      | _ => return .channel sid
    | "dm" :: seg :: _ =>
      let rawIds := (seg.splitOn "-").head?.getD seg
      let ids := (rawIds.splitOn ",").filterMap (·.toNat?)
      if ids.isEmpty then none else some (.dm (normalizeDmIds selfId ids.toArray))
    | "is" :: "mentioned" :: _ => some .mentions
    | "is" :: "starred" :: _ => some .saved
    | "search" :: q :: _ => some (.search (urlDecode q))
    | _ => none
  | _ => none

def emojiCatalog : Array (String × String × String) :=
  LipProto.Emoji.catalog.map fun e => (e.name, e.code, e.glyph)

def quickReactions : Array (String × String × String) :=
  LipProto.Emoji.quickReactions

def emojiGlyph (emojiName emojiCode : String) : String :=
  LipProto.Emoji.glyphFor emojiName emojiCode

def groupReactions (reactions : Array Reaction) (selfUserId : Nat) : Array ReactionGroup := Id.run do
  let mut groups : Array ReactionGroup := #[]
  for r in reactions do
    if let some idx := groups.findIdx? (fun g => g.emojiCode == r.emojiCode && g.reactionType == r.reactionType) then
      let g := groups[idx]!
      if !g.userIds.contains r.userId then
        groups := groups.set! idx {
          g with
          userIds := g.userIds.push r.userId
          reacted := g.reacted || r.userId == selfUserId
        }
    else
      groups := groups.push {
        emojiName := r.emojiName
        emojiCode := r.emojiCode
        reactionType := r.reactionType
        userIds := #[r.userId]
        reacted := r.userId == selfUserId
      }
  return groups

def avatarPalette : Array String := LipProto.Avatar.palette

def avatarColor (userId : Nat) : String := LipProto.Avatar.colorForUser userId

def userInitials (fullName : String) : String := LipProto.Avatar.initials fullName

private def twoDigits (n : Nat) : String :=
  if n < 10 then s!"0{n}" else toString n

private def monthName (m : Nat) : String :=
  match m with
  | 1 => "January" | 2 => "February" | 3 => "March" | 4 => "April"
  | 5 => "May" | 6 => "June" | 7 => "July" | 8 => "August"
  | 9 => "September" | 10 => "October" | 11 => "November" | _ => "December"

private def shortMonthName (m : Nat) : String :=
  String.ofList ((monthName m).toList.take 3)

private def weekdayName (ts : Nat) : String :=
  -- 1970-01-01 was Thursday (index 4 where 0=Sunday)
  let dayIdx := ((ts / 86400) + 4) % 7
  match dayIdx with
  | 0 => "Sunday" | 1 => "Monday" | 2 => "Tuesday" | 3 => "Wednesday"
  | 4 => "Thursday" | 5 => "Friday" | _ => "Saturday"

/-- Convert unix seconds to (year, month 1..12, day 1..31, hour 0..23, minute 0..59) in UTC. -/
def unixToUtcParts (ts : Nat) : Nat × Nat × Nat × Nat × Nat :=
  let z : Int := Int.ofNat (ts / 86400) + 719468
  let era : Int := (if z ≥ 0 then z else z - 146096) / 146097
  let doe : Int := z - era * 146097
  let yoe : Int := (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let y : Int := yoe + era * 400
  let doy : Int := doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp : Int := (5 * doy + 2) / 153
  let d : Int := doy - (153 * mp + 2) / 5 + 1
  let m : Int := mp + (if mp < 10 then 3 else -9)
  let year : Int := y + (if m ≤ 2 then 1 else 0)
  let rem := ts % 86400
  let hour := rem / 3600
  let minute := (rem % 3600) / 60
  (year.toNat, m.toNat, d.toNat, hour, minute)

/-- Adjust unix seconds by JavaScript `Date.getTimezoneOffset()` minutes (minutes west of UTC). -/
def localUnix (ts : Nat) (tzOffsetMinutes : Int := 0) : Nat :=
  let shifted : Int := Int.ofNat ts - tzOffsetMinutes * 60
  if shifted < 0 then 0 else shifted.toNat

def dayKey (ts : Nat) (tzOffsetMinutes : Int := 0) : Nat :=
  localUnix ts tzOffsetMinutes / 86400

def formatTime (ts : Nat) (tzOffsetMinutes : Int := 0) : String :=
  if ts == 0 then ""
  else
    let (_, _, _, hour, minute) := unixToUtcParts (localUnix ts tzOffsetMinutes)
    let suffix := if hour >= 12 then "PM" else "AM"
    let h12 := if hour % 12 == 0 then 12 else hour % 12
    s!"{h12}:{twoDigits minute} {suffix}"

def formatLongDate (ts : Nat) (tzOffsetMinutes : Int := 0) : String :=
  if ts == 0 then ""
  else
    let (year, month, day, _, _) := unixToUtcParts (localUnix ts tzOffsetMinutes)
    s!"{monthName month} {day}, {year}"

def formatDateDivider (ts : Nat) (tzOffsetMinutes : Int := 0) : String :=
  if ts == 0 then "Today"
  else
    let localTs := localUnix ts tzOffsetMinutes
    let (_, month, day, _, _) := unixToUtcParts localTs
    s!"{weekdayName localTs}, {monthName month} {day}"

def formatShortDateTime (ts : Nat) (tzOffsetMinutes : Int := 0) : String :=
  if ts == 0 then ""
  else
    let localTs := localUnix ts tzOffsetMinutes
    let (_, month, day, _, _) := unixToUtcParts localTs
    s!"{shortMonthName month} {day}, {formatTime ts tzOffsetMinutes}"

def formatRelativeDmTime (ts nowTs : Nat) (tzOffsetMinutes : Int := 0) : String :=
  if ts == 0 then ""
  else if nowTs > 0 && dayKey ts tzOffsetMinutes == dayKey nowTs tzOffsetMinutes then
    formatTime ts tzOffsetMinutes
  else if nowTs > 86400 && dayKey ts tzOffsetMinutes + 1 == dayKey nowTs tzOffsetMinutes then
    "Yesterday"
  else
    let (_, month, day, _, _) := unixToUtcParts (localUnix ts tzOffsetMinutes)
    s!"{shortMonthName month} {day}"

def isImageFile (filename : String) : Bool :=
  LipProto.Avatar.isImageUrl filename

def sanitizeFilename (name : String) : String :=
  name.replace "[" "(" |>.replace "]" ")" |>.replace "\n" " " |>.replace "\r" ""

/-- Track the ends of occurrences in the binary payload. Extending with
the less frequent next digit halves the candidate positions each time.
At the 16 MiB upload limit this adds at most 25 bytes to a 45-byte base. -/
def multipartBoundary (seq : Nat) (bytes : ByteArray) : String := Id.run do
  let mut boundary := s!"----LipWasmBoundary{seq.toUInt64}7a9f3e"
  let base := boundary.toUTF8
  let mut ends := #[]
  for i in [base.size:bytes.size + 1] do
    if bytes[i - 1]! == base[base.size - 1]! && bytes[i - base.size]! == base[0]! &&
        bytes.extract (i - base.size) i == base then
      ends := ends.push i
  for _ in [:ends.size] do
    if ends.isEmpty then break
    let zeros := ends.filter (fun i => bytes[i]? == some 48)
    let useZero := zeros.size * 2 <= ends.size
    boundary := boundary.push (if useZero then '0' else '1')
    let kept := if useZero then zeros else ends.filter (fun i => bytes[i]? == some 49)
    ends := kept.map (· + 1)
  return boundary

/-- Construct a `multipart/form-data` payload matching `Lip.Files.upload`. -/
def buildMultipartFile (boundary filename contentType : String) (bytes : ByteArray) : ByteArray :=
  let safeName := (filename.replace "\"" "_").replace "\r" "" |>.replace "\n" ""
  let ct := if contentType.isEmpty then "application/octet-stream" else contentType
  let header :=
    s!"--{boundary}\r\n" ++
    s!"Content-Disposition: form-data; name=\"file\"; filename=\"{safeName}\"\r\n" ++
    s!"Content-Type: {ct}\r\n\r\n"
  let footer := s!"\r\n--{boundary}--\r\n"
  header.toUTF8 ++ bytes ++ footer.toUTF8

/-- Apply a markdown formatting button action to a composer text buffer. -/
def applyMarkdownFormat (kind text : String) : String :=
  let snippet := match kind with
    | "bold" => "**bold text**"
    | "italic" => "*italic text*"
    | "strike" => "~~strikethrough~~"
    | "link" => "[link text](https://example.com)"
    | "ol" => "1. item"
    | "ul" => "- item"
    | "quote" => "> quoted text"
    | "code" => "`code`"
    | "codeblock" => "```\ncode\n```"
    | _ => ""
  if snippet.isEmpty then text
  else if text.isEmpty then snippet
  else if kind == "ol" || kind == "ul" || kind == "quote" || kind == "codeblock" then
    if text.endsWith "\n" then text ++ snippet else text ++ "\n" ++ snippet
  else
    if text.endsWith " " || text.endsWith "\n" then text ++ snippet else text ++ " " ++ snippet

end LipWeb.Util

namespace LipWeb.Model

def topicKey (model : Model) (topic : String) : String :=
  Util.topicKey topic model.emptyTopicDisplayName

def isEmptyTopic (model : Model) (topic : String) : Bool :=
  (Util.normalizeTopic topic model.emptyTopicDisplayName).isEmpty

end LipWeb.Model
