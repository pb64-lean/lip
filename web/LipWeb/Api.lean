import Http.Client
import Lean.Data.Json
import LipWeb.Json
import LipWeb.Model
import LipWeb.Util
import Wasm.Browser
import Wasm.BrowserEvents
import Wasm.Dom
import Wasm.Http
import Wasm.Window

namespace LipWeb.Api

open Lean Web

abbrev AppEffects :=
  Web.Http.effects.sum (Web.Wasm.Browser.effects.sum Web.Wasm.Browser.Events.effects)

def liftHttp (t : Task Web.Http.effects α) : Task AppEffects α := t.left
def liftBrowser (t : Task Web.Wasm.Browser.effects α) : Task AppEffects α := t.left.right
def liftEvents (s : Subscription Web.Wasm.Browser.Events.effects α) : Subscription AppEffects α := s.right.right

def apiClient : Web.Http.Client := {
  timeoutMs := 20000
  responseByteLimit := 16 * 1024 * 1024
  requestByteLimit := 16 * 1024 * 1024
  credentials := .sameOrigin
  originPolicy := .sameOrigin
  redirect := .error
}

def pollClient : Web.Http.Client := {
  apiClient with
  timeoutMs := 45000
}

-- Match Lip.Http.maximumBodyBytes so a 16 MiB file fits with multipart framing.
def uploadClient : Web.Http.Client := { apiClient with requestByteLimit := 20 * 1024 * 1024 }

inductive ApiFailure where
  | unauthorized
  | badEventQueue
  | payloadLimit
  | message (text : String)
  deriving BEq, Repr

def failureText : ApiFailure → String
  | .unauthorized => "Session expired. Please sign in again."
  | .badEventQueue => "Event queue expired; reconnecting…"
  | .payloadLimit => "Payload exceeded size limit"
  | .message text => text

private def transportError : Remote.TransportFailure → ApiFailure
  | .timeout => .message "Request timed out"
  | .cancelled => .message "Request cancelled"
  | .network msg => .message (if msg.isEmpty then "Network error" else msg)
  | .responseLimit _ | .limit _ => .payloadLimit
  | .policy msg => .message (if msg.isEmpty then "Request policy error" else msg)

private def parseJsonResponse (resp : Web.Http.Response) : Except ApiFailure Json := do
  if resp.status == 401 then throw .unauthorized
  if resp.responseType.filtered then throw (.message "Unexpected filtered response")
  let some text := String.fromUTF8? resp.body | throw (.message "Non-UTF-8 response")
  let json ← match Json.parse text with
    | .ok j => pure j
    | .error err =>
      if resp.status >= 400 then throw (.message s!"HTTP {resp.status}")
      else throw (.message s!"Invalid JSON: {err}")
  if resp.status < 200 || resp.status >= 300 || JsonCodec.getStr json "result" == "error" then
    let code := JsonCodec.getStr json "code"
    if code == "BAD_EVENT_QUEUE_ID" then throw .badEventQueue
    throw (.message (JsonCodec.getStr json "msg" s!"Request failed ({resp.status})"))
  return json

def sendJson (client : Web.Http.Client) (method url csrf : String)
    (formParams : List (String × String) := []) : Task AppEffects (Except ApiFailure Json) :=
  let isSafe := method == "GET" || method == "HEAD" || method == "OPTIONS"
  let fullUrl := if isSafe then url ++ Util.encodeQuery formParams else url
  let headers :=
    let base : HttpLean.Headers := #[("X-Zulip-Client", "lip-wasm")]
    let withCsrf := if !isSafe && !csrf.isEmpty then base.push ("X-CSRFToken", csrf) else base
    if !isSafe && !formParams.isEmpty then
      withCsrf.push ("Content-Type", "application/x-www-form-urlencoded; charset=utf-8")
    else withCsrf
  let body := if isSafe || formParams.isEmpty then ByteArray.empty else (Util.encodeForm formParams).toUTF8
  let req : HttpLean.Request := { method, url := fullUrl, headers, body }
  liftHttp <| (client.send req).bind fun result =>
    .pure <| match result with
      | .error fail => .error (transportError fail)
      | .ok resp => parseJsonResponse resp

def fetchBootstrap : Task AppEffects (Except ApiFailure BootstrapData) :=
  (sendJson apiClient "GET" "/json/bootstrap" "").bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j => (JsonCodec.decodeBootstrap j).mapError .message

def registerQueue (csrf : String) : Task AppEffects (Except ApiFailure BootstrapData) :=
  (sendJson apiClient "POST" "/json/register" csrf).bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j =>
        (JsonCodec.decodeBootstrap j).mapError .message |>.map fun b => { b with csrfToken := csrf }

def pollEvents (queueId : String) (lastEventId : Int) (dontBlock : Bool := false) :
    Task AppEffects (Except ApiFailure (Array Json)) :=
  let params := [
    ("queue_id", queueId),
    ("last_event_id", toString lastEventId),
    ("dont_block", if dontBlock then "true" else "false")
  ]
  (sendJson pollClient "GET" "/json/events" "" params).bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j => .ok (JsonCodec.getArr j "events")

def narrowJson : ViewRoute → Json
  | .near id => Json.arr #[Json.mkObj [("operator", toJson "with"), ("operand", toJson id)]]
  | .channel sid _ => Json.arr #[Json.mkObj [("operator", toJson "channel"), ("operand", toJson sid)]]
  | .topic sid topic _ => Json.arr #[
      Json.mkObj [("operator", toJson "channel"), ("operand", toJson sid)],
      Json.mkObj [("operator", toJson "topic"), ("operand", toJson topic)]
    ]
  | .dm ids => Json.arr #[Json.mkObj [("operator", toJson "dm"), ("operand", toJson ids)]]
  | .mentions => Json.arr #[Json.mkObj [("operator", toJson "is"), ("operand", toJson "mentioned")]]
  | .saved => Json.arr #[Json.mkObj [("operator", toJson "is"), ("operand", toJson "starred")]]
  | .search q => Json.arr #[Json.mkObj [("operator", toJson "search"), ("operand", toJson q)]]
  | _ => Json.arr #[]

def fetchMessages (narrow : Json) (anchor : String := "newest")
    (numBefore : Nat := 200) (numAfter : Nat := 0) (includeAnchor : Bool := true) :
    Task AppEffects (Except ApiFailure MessagesResponse) :=
  let params := [
    ("anchor", anchor),
    ("num_before", toString numBefore),
    ("num_after", toString numAfter),
    ("include_anchor", if includeAnchor then "true" else "false"),
    ("narrow", narrow.compress),
    ("apply_markdown", "true"),
    ("allow_empty_topic_name", "true")
  ]
  (sendJson apiClient "GET" "/json/messages" "" params).bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j => (JsonCodec.decodeMessagesResponse j).mapError .message

def fetchMessagesByIds (ids : Array Nat) : Task AppEffects (Except ApiFailure MessagesResponse) :=
  let params := [
    ("message_ids", (toJson ids).compress),
    ("apply_markdown", "true"),
    ("allow_empty_topic_name", "true")
  ]
  (sendJson apiClient "GET" "/json/messages" "" params).bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j => (JsonCodec.decodeMessagesResponse j).mapError .message

def fetchRawMessage (msgId : Nat) : Task AppEffects (Except ApiFailure String) :=
  let params := [("apply_markdown", "false"), ("allow_empty_topic_name", "true")]
  (sendJson apiClient "GET" s!"/json/messages/{msgId}" "" params).bind fun res =>
    .pure <| match res with
      | .error err => .error err
      | .ok j =>
        match j.getObjVal? "message" with
        | .ok msgObj => .ok (JsonCodec.getStr msgObj "content")
        | .error _ => .ok (JsonCodec.getStr j "raw_content")

def fetchChannelTopics (streamId : Nat) : Task AppEffects (Except ApiFailure (Array String)) :=
  -- Use the server's nonempty display name for general chat.
  (sendJson apiClient "GET" s!"/json/users/me/{streamId}/topics" "").bind fun res =>
    .pure <| res.bind fun j => (JsonCodec.decodeChannelTopics j).mapError .message

def sendChannelMessage (csrf : String) (streamId : Nat) (topic content : String) :
    Task AppEffects (Except ApiFailure Nat) :=
  let params := [
    ("type", "stream"),
    ("to", toString streamId),
    ("topic", topic),
    ("content", content)
  ]
  (sendJson apiClient "POST" "/json/messages" csrf params).bind fun res =>
    .pure <| res.map (fun j => JsonCodec.getNat j "id" 0)

def sendDirectMessage (csrf : String) (userIds : Array Nat) (content : String) :
    Task AppEffects (Except ApiFailure Nat) :=
  let params := [
    ("type", "direct"),
    ("to", (toJson userIds).compress),
    ("content", content)
  ]
  (sendJson apiClient "POST" "/json/messages" csrf params).bind fun res =>
    .pure <| res.map (fun j => JsonCodec.getNat j "id" 0)

def updateMessageContent (csrf : String) (msgId : Nat) (content : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "PATCH" s!"/json/messages/{msgId}" csrf [("content", content)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def moveMessage (csrf : String) (msgId : Nat) (streamId : Option Nat) (topic propagateMode : String) :
    Task AppEffects (Except ApiFailure (Nat × Option Nat)) :=
  let base := [
    ("topic", topic),
    ("propagate_mode", propagateMode),
    ("send_notification_to_old_thread", "false"),
    ("send_notification_to_new_thread", "false")
  ]
  let params := match streamId with
    | some sid => ("stream_id", toString sid) :: base
    | none => base
  (sendJson apiClient "PATCH" s!"/json/messages/{msgId}" csrf params).bind fun res =>
    .pure <| res.bind fun j => do
      let rev := JsonCodec.getNat j "rev"
      if rev == 0 then throw (.message "Missing or invalid message revision")
      return (rev, JsonCodec.getOptNat j "stream_id")

def deleteMessage (csrf : String) (msgId : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "DELETE" s!"/json/messages/{msgId}" csrf).bind fun res =>
    .pure <| res.map (fun _ => ())

def renderMarkdown (csrf content : String) : Task AppEffects (Except ApiFailure String) :=
  (sendJson apiClient "POST" "/json/messages/render" csrf [("content", content)]).bind fun res =>
    .pure <| res.map (fun j => JsonCodec.getStr j "rendered")

def fetchReadReceipts (msgId : Nat) : Task AppEffects (Except ApiFailure (Array Nat)) :=
  (sendJson apiClient "GET" s!"/json/messages/{msgId}/read_receipts" "").bind fun res =>
    .pure <| res.map (fun j => JsonCodec.getNatArr j "user_ids")

def toggleReaction (csrf : String) (msgId : Nat) (add : Bool) (emojiName emojiCode reactionType : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let method := if add then "POST" else "DELETE"
  let params := [
    ("emoji_name", emojiName),
    ("emoji_code", emojiCode),
    ("reaction_type", reactionType)
  ]
  (sendJson apiClient method s!"/json/messages/{msgId}/reactions" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def updateMessageFlags (csrf : String) (msgIds : Array Nat) (flag op : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let params := [
    ("messages", (toJson msgIds).compress),
    ("flag", flag),
    ("op", op)
  ]
  (sendJson apiClient "POST" "/json/messages/flags" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def markStreamRead (csrf : String) (streamId : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "POST" "/json/mark_stream_as_read" csrf [("stream_id", toString streamId)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def markTopicRead (csrf : String) (streamId : Nat) (topic : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "POST" "/json/mark_topic_as_read" csrf
    [("stream_id", toString streamId), ("topic", topic)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def subscribeChannel (csrf name description : String) (isPrivate : Bool := false) :
    Task AppEffects (Except ApiFailure Unit) :=
  let sub := Json.arr #[Json.mkObj [("name", toJson name), ("description", toJson description)]]
  let params := [
    ("subscriptions", sub.compress),
    ("invite_only", if isPrivate then "true" else "false")
  ]
  (sendJson apiClient "POST" "/json/users/me/subscriptions" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def unsubscribeChannel (csrf name : String) : Task AppEffects (Except ApiFailure Unit) :=
  let params := [("subscriptions", (toJson #[name]).compress)]
  (sendJson apiClient "DELETE" "/json/users/me/subscriptions" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def updateChannelInfo (csrf : String) (streamId : Nat) (name description : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let params := [("new_name", name), ("description", description)]
  (sendJson apiClient "PATCH" s!"/json/streams/{streamId}" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def updateSubscriptionMuted (csrf : String) (streamId : Nat) (muted : Bool) :
    Task AppEffects (Except ApiFailure Unit) :=
  let data := Json.arr #[Json.mkObj [
    ("stream_id", toJson streamId),
    ("property", toJson "is_muted"),
    ("value", toJson muted)
  ]]
  (sendJson apiClient "POST" "/json/users/me/subscriptions/properties" csrf
    [("subscription_data", data.compress)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def createDraft (csrf draftType : String) (to : Array Nat) (topic content : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let draft := Json.arr #[Json.mkObj [
    ("type", toJson draftType),
    ("to", toJson to),
    ("topic", toJson topic),
    ("content", toJson content)
  ]]
  (sendJson apiClient "POST" "/json/drafts" csrf [("drafts", draft.compress)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def deleteDraft (csrf : String) (draftId : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "DELETE" s!"/json/drafts/{draftId}" csrf).bind fun res =>
    .pure <| res.map (fun _ => ())

/-- Read the server clock at submission time, independently of bootstrap and presence updates. -/
private def withDeliveryTime (delayMinutes : Nat)
    (submit : Nat → Task AppEffects (Except ApiFailure Unit)) : Task AppEffects (Except ApiFailure Unit) := do
  match ← sendJson apiClient "GET" "/json/realm/presence" "" with
  | .error err => return .error err
  | .ok data =>
    let some now := (JsonCodec.getOptNat data "server_timestamp").filter (· > 0)
      | return .error (.message "Could not get the current server time. Please try again.")
    submit (now + max 1 delayMinutes * 60)

def createScheduledMessage (csrf msgType : String) (toJsonVal : Json) (topic content : String) (delayMinutes : Nat) :
    Task AppEffects (Except ApiFailure Unit) := withDeliveryTime delayMinutes fun deliverAt =>
  let params := [
    ("type", msgType),
    ("to", toJsonVal.compress),
    ("topic", topic),
    ("content", content),
    ("scheduled_delivery_timestamp", toString deliverAt)
  ]
  (sendJson apiClient "POST" "/json/scheduled_messages" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def deleteScheduledMessage (csrf : String) (schedId : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "DELETE" s!"/json/scheduled_messages/{schedId}" csrf).bind fun res =>
    .pure <| res.map (fun _ => ())

def createReminder (csrf : String) (msgId delayMinutes : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  withDeliveryTime delayMinutes fun deliverAt =>
  let params := [
    ("message_id", toString msgId),
    ("scheduled_delivery_timestamp", toString deliverAt)
  ]
  (sendJson apiClient "POST" "/json/reminders" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def deleteReminder (csrf : String) (remId : Nat) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "DELETE" s!"/json/reminders/{remId}" csrf).bind fun res =>
    .pure <| res.map (fun _ => ())

def sendPresence (csrf : String) (status : String := "active") : Task AppEffects (Except ApiFailure Json) :=
  let params := [("status", status), ("ping_only", "false"), ("slim_presence", "true")]
  sendJson apiClient "POST" "/json/users/me/presence" csrf params

def sendTypingStream (csrf : String) (streamId : Nat) (topic op : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let params := [
    ("op", op),
    ("type", "stream"),
    ("stream_id", toString streamId),
    ("topic", topic)
  ]
  (sendJson apiClient "POST" "/json/typing" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def sendTypingDm (csrf : String) (userIds : Array Nat) (op : String) :
    Task AppEffects (Except ApiFailure Unit) :=
  let params := [
    ("op", op),
    ("type", "direct"),
    ("to", (toJson userIds).compress)
  ]
  (sendJson apiClient "POST" "/json/typing" csrf params).bind fun res =>
    .pure <| res.map (fun _ => ())

def updateSettings (csrf : String) (pairs : List (String × String)) :
    Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "PATCH" "/json/settings" csrf pairs).bind fun res =>
    .pure <| res.map (fun _ => ())

def updateUserStatus (csrf statusText : String) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "POST" "/json/users/me/status" csrf [("status_text", statusText)]).bind fun res =>
    .pure <| res.map (fun _ => ())

def fetchOAuthStatus : Task AppEffects (Except ApiFailure OAuthStatus) :=
  (sendJson apiClient "GET" "/json/oauth/status" "").bind fun res =>
    .pure <| res.map JsonCodec.decodeOAuthStatus

def revokeGoogleGrant (csrf : String) : Task AppEffects (Except ApiFailure Unit) :=
  (sendJson apiClient "POST" "/json/oauth/google/revoke" csrf).bind fun res =>
    .pure <| res.map (fun _ => ())

def linkGoogleAccount (csrf : String) : Task AppEffects (Except ApiFailure String) :=
  (sendJson apiClient "POST" "/json/oauth/google/link" csrf).bind fun res =>
    .pure <| res.bind fun j =>
      let url := JsonCodec.getStr j "authorize_url"
      if url.startsWith "https://accounts.google.com/" then .ok url
      else .error (.message "Invalid Google authorization URL.")

def logout (csrf : String) : Task AppEffects (Except ApiFailure Unit) :=
  let req : HttpLean.Request := {
    method := "POST"
    url := "/accounts/logout/"
    headers := #[
      ("Accept", "application/json"),
      ("X-CSRFToken", csrf),
      ("Content-Type", "application/x-www-form-urlencoded; charset=utf-8")
    ]
    body := (Util.encodeForm [("csrfmiddlewaretoken", csrf)]).toUTF8
  }
  liftHttp <| (apiClient.send req).bind fun result =>
    .pure <| match result with
      | .error fail => .error (transportError fail)
      | .ok resp =>
        if resp.responseType.filtered || resp.status < 200 || resp.status >= 300 then
          .error (.message s!"HTTP {resp.status}")
        else .ok ()

/-- The batch owns the file handles until completion or cancellation. -/
private def readBrowserFile (handle : LeanWasm.Browser.Handle) :
    Task AppEffects (Except String ByteArray) := do
  let chunkSize : UInt64 := 512 * 1024
  let maxTotal : Nat := 16 * 1024 * 1024
  let mut acc := ByteArray.empty
  let mut offset : UInt64 := 0
  for _ in [:33] do
    match ← liftBrowser (Web.Wasm.Browser.fileRead handle offset chunkSize) with
    | .error err => return .error err.message
    | .ok chunk =>
      if chunk.isEmpty then break
      acc := acc ++ chunk
      offset := offset + chunk.size.toUInt64
      if acc.size >= maxTotal || chunk.size.toUInt64 < chunkSize then break
  return .ok acc

def uploadSingleFile (csrf : String) (file : Forms.File) (seq : Nat) :
    Task AppEffects (Except ApiFailure String) := do
  if file.size > 16 * 1024 * 1024 then return .error (.message "File exceeds the upload limit")
  let some fh := file.handle | return .error (.message "Selected file has no browser handle")
  match ← readBrowserFile ⟨fh.slot, fh.generation⟩ with
  | .error err => return .error (.message err)
  | .ok bytes =>
    if bytes.size != file.size then return .error (.message "Could not read the complete file")
    let boundary := Util.multipartBoundary seq bytes
    let body := Util.buildMultipartFile boundary file.name file.mediaType bytes
    let req : HttpLean.Request := {
      method := "POST"
      url := "/json/user_uploads"
      headers := #[
        ("X-CSRFToken", csrf),
        ("X-Zulip-Client", "lip-wasm"),
        ("Content-Type", s!"multipart/form-data; boundary={boundary}")
      ]
      body
    }
    -- Wasm checks the declared limit even for small bodies. Its default Fetch
    -- budget is 16 MiB, so request extra headroom only when framing needs it.
    let send := if body.size > apiClient.requestByteLimit then uploadClient.send req else apiClient.send req
    match ← liftHttp send with
    | .error fail => return .error (transportError fail)
    | .ok resp =>
      match parseJsonResponse resp with
      | .error err => return .error err
      | .ok j =>
        let url := JsonCodec.getStr j "url" (JsonCodec.getStr j "uri")
        let label := Util.sanitizeFilename (JsonCodec.getStr j "filename" file.name)
        if url.isEmpty then return .error (.message "Upload did not return a URL")
        let md := if Util.isImageFile label then s!"![{label}]({url})" else s!"[{label}]({url})"
        return .ok md

def releaseFiles (files : List Forms.File) : Task AppEffects Unit := do
  for file in files do
    if let some fh := file.handle then
      discard <| liftBrowser (Web.Wasm.Browser.fileRelease ⟨fh.slot, fh.generation⟩)

-- Browser window & DOM helpers (`Web.Wasm.Window` + `Web.Wasm.Dom`)

def hostGetHash : Task AppEffects String :=
  liftBrowser <| Web.Wasm.Window.hash.bind fun res =>
    .pure (res.toOption.getD "")

def hostSetHash (hash : String) (replace : Bool := false) : Task AppEffects Unit :=
  liftBrowser <| (Web.Wasm.Window.setHash hash replace).bind fun _ => .pure ()

def hostScrollToBottom (selector : String) : Task AppEffects Unit :=
  liftBrowser <| (Web.Wasm.Window.scrollToBottom selector).bind fun _ => .pure ()

def hostFocus (selector : String) : Task AppEffects Unit :=
  liftBrowser <| (Web.Wasm.Window.focus selector).bind fun _ => .pure ()

def hostClick (selector : String) : Task AppEffects Unit :=
  liftBrowser do
    match ← Web.Wasm.Browser.domQuery selector with
    | .ok (some handle) =>
      let _ ← Web.Wasm.Dom.invoke handle Web.Wasm.Dom.click ()
      let _ ← Web.Wasm.Browser.domRelease handle
      return ()
    | _ => return ()

def hostApplyColorScheme (scheme : Nat) : Task AppEffects Unit :=
  let themeClass := match scheme with
    | 2 => "nyc-theme-dark"
    | 3 => "nyc-theme-light"
    | _ => "nyc-theme-auto"
  liftBrowser do
    match ← Web.Wasm.Browser.domQuery ":root" with
    | .ok (some handle) =>
      let _ ← Web.Wasm.Browser.domCall handle (.setAttribute "class" themeClass)
      let _ ← Web.Wasm.Browser.domRelease handle
      return ()
    | _ => return ()

def hostCopyText (text : String) : Task AppEffects Bool :=
  liftBrowser <| (Web.Wasm.Window.writeClipboard text).bind fun res =>
    .pure (res.toOption.getD false)

def hostRedirect (url : String) : Task AppEffects Unit :=
  liftBrowser <| (Web.Wasm.Window.assign url).bind fun _ => .pure ()

def hostGetTzOffsetMinutes : Task AppEffects Int :=
  liftBrowser <| Web.Wasm.Window.timezoneOffsetMinutes.bind fun res =>
    .pure (res.toOption.getD 0)

def sleepMs (ms : UInt64) : Task AppEffects Unit :=
  liftBrowser <| (Web.Wasm.Browser.sleep ms).bind fun _ => .pure ()

end LipWeb.Api
