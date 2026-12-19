import Lip.Http
import Lip.Markdown

namespace Lip.Messages

def resolveMention (state : ChatState) (value : String) : Option (Nat × String) := do
  let user ← match Markdown.mentionId value with
    | some id => state.user? id
    | none => state.users.find? (fun user => user.fullName == value)
  return (user.id, user.fullName)

private def decodeUploadHost? (authority : String) : Option String := do
  let hostStart := authority.skipSuffixWhile (· != '@')
  let hostPort := authority.sliceFrom hostStart
  let portStart := hostPort.find ':'
  let host := hostPort.sliceTo portStart
  if !host.contains '%' then return authority
  let decoded ← Http.decode host.toString false
  -- Map UTS #46 label separators before DomainName lowercases and validates the host.
  let normalized := decoded.map fun
    | '\u3002' | '\uFF0E' | '\uFF61' => '.'
    | c => c
  let name ← Std.Http.URI.DomainName.ofString? normalized
  return (authority.sliceTo hostStart).toString ++ name.val ++ (hostPort.sliceFrom portStart).toString

private def uploadTarget? (raw : String) : Option (Option Std.Http.URI × String) := do
  guard (!raw.startsWith "//")
  let target := (raw.takeWhile fun c => c != '?' && c != '#').toString
  let (url, parts) ← match target.splitOn "/" with
    | "" :: parts => pure (none, parts)
    | scheme :: "" :: authority :: parts => do
      let authority ← decodeUploadHost? authority
      let url ← Std.Http.URI.parse? (scheme ++ "//" ++ authority)
      guard url.host?.isSome
      pure (some url, parts)
    | _ => none
  -- Expose encoded dots to RFC 3986 normalization while keeping punctuation and encoded
  -- separators within their original segments. Only then apply the download route checks.
  let segments := parts.toArray.map fun part =>
    Std.Http.URI.EncodedSegment.encode ((Http.decode part false).getD part)
  let path : Std.Http.URI.Path := { segments, absolute := true }
  let path ← (Http.routePath (.originForm path.normalize none)).toOption
  guard (path.head? == some "user_uploads" && path.length > 1)
  return (url, "/" ++ String.intercalate "/" path)

/-- Resolve local paths and report whether any absolute upload link still needs an origin. -/
def resolveUploadPaths (state : ChatState) (origin : Option String) (content : String) :
    List String × Bool := Id.run do
  if !content.contains '/' then return ([], false)
  let site := [origin, jget state.realmSettings "realm_url", jget state.realmSettings "realm_uri"].findSome?
    fun url => (url.bind Std.Http.URI.parse?).filter (·.host?.isSome)
  let (_, links) := Markdown.renderMessageWithLinks content (resolveMention state)
  let mut paths := #[]
  let mut deferred := false
  for link in links do
    let some (url, path) := uploadTarget? link | continue
    if let some url := url then
      let some site := site | do
        deferred := true
        continue
      if url.scheme != site.scheme || url.host? != site.host? || url.port != site.port then continue
    paths := paths.push path
  return (paths.toList.eraseDups, deferred)

def uploadPaths (state : ChatState) (origin : Option String) (content : String) : List String :=
  (resolveUploadPaths state origin content).1

/-- Only persist a complete index. NULL keeps the row eligible for origin-aware backfill. -/
def storedUploadPaths (state : ChatState) (origin : Option String) (content : String) : Option (List String) :=
  let (paths, deferred) := resolveUploadPaths state origin content
  if deferred then none else some paths

end Lip.Messages
