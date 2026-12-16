import Forms.Model
import Lean.Data.Json
import LipWeb.Api
import LipWeb.Json
import LipWeb.Model
import LipWeb.Msg
import LipWeb.State
import LipWeb.Util
import Wasm.BrowserEvents
import Wasm.Window

namespace LipWeb.Update

open Lean Web LipWeb.Api

private def runTask (key : String) (task : Task AppEffects Msg) : Directive AppEffects Msg :=
  .start ⟨key⟩ { task }

private def taskUnit (task : Task AppEffects Unit) : Task AppEffects Msg :=
  task.bind fun _ => .pure .noop

private def handleFailure (model : Model) (err : ApiFailure) : Step AppEffects Model Msg Unit :=
  match err with
  | .unauthorized =>
    { state := { model with statusBanner := some "Session expired. Redirecting to sign in…" }
      plan := .single (runTask "redirect-login" (taskUnit (Api.hostRedirect "/login/"))) }
  | .badEventQueue =>
    { state := { model with pollingActive := false, statusBanner := some "Reconnecting live event stream…" }
      plan := .single (runTask "reregister" ((Api.registerQueue model.csrfToken).bind fun r => .pure (.reRegisterDone r))) }
  | .message text =>
    .stay { model with statusBanner := some text }

private def startPollDirective (model : Model) : List (Directive AppEffects Msg) :=
  if model.queueId.isEmpty then []
  else [runTask "events-poll" ((Api.pollEvents model.queueId model.lastEventId).bind fun r => .pure (.pollDone r))]

private def loadFeedDirective (route : ViewRoute) (anchor : String := "newest")
    (numBefore : Nat := 200) (numAfter : Nat := 0) (includeAnchor : Bool := true) (prepend : Bool := false) :
    List (Directive AppEffects Msg) :=
  match route with
  | .channel _ _ | .topic _ _ _ | .dm _ | .mentions | .saved | .search _ =>
    [runTask "load-feed" ((Api.fetchMessages (Api.narrowJson route) anchor numBefore numAfter includeAnchor).bind
      fun r => .pure (.feedLoaded route prepend r))]
  | _ => []

private def loadDmPreviewsDirective (model : Model) : List (Directive AppEffects Msg) :=
  let missing := model.recentDms.filterMap fun d =>
    if d.maxMessageId == 0 || model.messages.any (·.id == d.maxMessageId) ||
        model.dmPreviews.any (·.1 == d.maxMessageId) then none
    else some d.maxMessageId
  if missing.isEmpty then []
  else [runTask "dm-previews" ((Api.fetchMessagesByIds missing).bind fun r => .pure (.dmPreviewsLoaded r))]

private def loadThreadDirective (streamId : Nat) (topic : String)
    (anchor : String := "newest") (numBefore : Nat := 200) (includeAnchor : Bool := true) (prepend : Bool := false) :
    Directive AppEffects Msg :=
  let narrow := Api.narrowJson (.topic streamId topic none)
  runTask "load-thread" ((Api.fetchMessages narrow anchor numBefore 0 includeAnchor).bind
    fun r => .pure (.threadLoaded streamId topic prepend r))

private def loadThreadRootDirective (streamId : Nat) (topic : String) : Directive AppEffects Msg :=
  let narrow := Api.narrowJson (.topic streamId topic none)
  runTask "load-thread-root" ((Api.fetchMessages narrow "oldest" 0 1 true).bind
    fun r => .pure (.threadRootLoaded streamId topic r))

private def markRouteReadDirective (model : Model) (msgs : Array LipWeb.Message) : List (Directive AppEffects Msg) :=
  let unread : Array LipWeb.Message := match model.route with
    | .channel _ _ =>
      -- Slack mode: opening a channel marks general-chat (`subject == ""`) messages read, not thread replies
      msgs.filter fun (m : LipWeb.Message) => m.subject.isEmpty && model.unreadIds.contains m.id
    | .topic _ _ _ | .dm _ =>
      msgs.filter fun (m : LipWeb.Message) => model.unreadIds.contains m.id
    | _ => #[]
  let ids := unread.map LipWeb.Message.id
  if ids.isEmpty || model.csrfToken.isEmpty then []
  else [runTask "mark-read" ((Api.updateMessageFlags model.csrfToken ids "read" "add").bind
    fun r => .pure (.apiDone none r))]

private def markThreadReadDirective (model : Model) (tp : ThreadPanelState) (msgs : Array LipWeb.Message) :
    List (Directive AppEffects Msg) :=
  if tp.markReadPaused || model.csrfToken.isEmpty then []
  else
    let ids := (msgs.filter fun m => model.unreadIds.contains m.id).map (·.id)
    if ids.isEmpty then []
    else [runTask "mark-thread-read" ((Api.updateMessageFlags model.csrfToken ids "read" "add").bind
      fun r => .pure (.apiDone none r))]

private def navigateTo (model : Model) (route : ViewRoute) (updateHash : Bool := true)
    (keepNewMessage : Bool := false) : Step AppEffects Model Msg Unit :=
  let railTab := match route with
    | .channel _ _ | .topic _ _ _ | .channels _ => .home
    | .dm _ => .dms
    | .mentions => .mentions
    | .saved => .saved
    | .drafts => .drafts
    | _ => model.railTab
  let shouldLoad := match route with
    | .channel _ _ | .topic _ _ _ | .dm _ | .mentions | .saved | .search _ => true
    | _ => false
  let next : Model := {
    model with
    route
    railTab
    mobileShowSidebar := false
    feedLoading := shouldLoad
    feedError := ""
    feedMessageIds := #[]
    feedFoundOldest := true
    feedFoundNewest := true
    composerError := ""
    composerPreview := none
    openActionMenu := none
    accountMenuAnchor := none
    gearMenuOpen := false
    mentionPickerTarget := none
    emojiInsertTarget := none
    newMessageActive := keepNewMessage && model.newMessageActive
  }
  let hashDir := if updateHash then
    [runTask "set-hash" (taskUnit (Api.hostSetHash (Util.routeHash route next.channels) false))]
  else []
  let feedDirs := match route with
    | .channel _ (some nearId) => loadFeedDirective route (toString nearId) 100 100 true false
    | .topic _ _ (some nearId) => loadFeedDirective route (toString nearId) 100 100 true false
    | _ => loadFeedDirective route "newest" 200 0 true false
  let dmDirs := if railTab == .dms then loadDmPreviewsDirective next else []
  let oauthDirs := match route with
    | .settings => [runTask "oauth-status" (Api.fetchOAuthStatus.bind fun r => .pure (.oauthStatusLoaded r))]
    | _ => []
  { state := next, plan := ⟨hashDir ++ feedDirs ++ dmDirs ++ oauthDirs⟩ }

private def hashSubscription : Subscription AppEffects Msg :=
  Api.liftEvents <| Web.Wasm.Window.hashChanges .hashChanged (fun _ => .noop)

def activate (_ : Unit) (_ : Model) : Plan AppEffects Msg :=
  let bootTask : Task AppEffects Msg :=
    Api.hostGetHash.bind fun h =>
      Api.hostGetTzOffsetMinutes.bind fun tz =>
        Api.fetchBootstrap.bind fun res =>
          .pure (.bootstrapDone res h tz)
  ⟨[
    .setSubscription ⟨"hashchange"⟩ hashSubscription,
    runTask "bootstrap" bootTask
  ]⟩

private def openThreadPanel (model : Model) (streamId : Nat) (topic : String) (rootId : Option Nat) :
    Step AppEffects Model Msg Unit :=
  let cached := (model.messages.filter fun m =>
    m.msgType == "stream" && m.streamId == some streamId && m.subject.toLower == topic.toLower)
    |>.qsort (·.id < ·.id)
  let tp : ThreadPanelState := {
    panelId := model.localSeq + 1
    streamId
    topic
    rootMessageId := rootId.or (cached[0]?.map (·.id))
    messages := cached
    loading := true
    foundOldest := true
  }
  let next : Model := {
    model with
    localSeq := tp.panelId
    threadPanel := some tp
    rightSidebarOpen := false
    openActionMenu := none
  }
  { state := next
    plan := ⟨[
      loadThreadDirective streamId topic "newest" 200 true false,
      runTask "focus-thread" (taskUnit (Api.hostFocus "#thread-compose-input"))
    ]⟩ }

private def updateComposerByTarget (model : Model) (target : String) (fn : Forms.EditingState → Forms.EditingState) :
    Model :=
  if target == "thread" then
    { model with threadPanel := model.threadPanel.map fun tp => { tp with composer := fn tp.composer } }
  else
    model.setComposer (fn model.composer)

private def appendText (ed : Forms.EditingState) (addition : String) (sep : String := " ") : Forms.EditingState :=
  let cur := editingText ed
  let next :=
    if cur.isEmpty then addition
    else if cur.endsWith " " || cur.endsWith "\n" then cur ++ addition
    else cur ++ sep ++ addition
  replaceText ed next

private def mainSubmission (model : Model) : ComposerSubmission :=
  ⟨none, model.composerRoute, model.composer⟩

private def threadSubmission (tp : ThreadPanelState) : ComposerSubmission :=
  ⟨some tp.panelId, .topic tp.streamId tp.topic, tp.composer⟩

private def setSending (model : Model) (submitted : ComposerSubmission) (sending : Bool) : Model :=
  if let some id := submitted.panelId then
    { model with threadPanel := model.threadPanel.map fun tp =>
        if tp.panelId == id then { tp with sending, error := "" } else tp }
  else { model with
    composerSending := sending
    composerError := if model.composerRoute == submitted.route then "" else model.composerError }

/-- A response may arrive after typing, inserting an attachment, or opening a different thread. -/
private def confirmSubmission (model : Model) (submitted : ComposerSubmission) : Model :=
  let unchanged (editor : Forms.EditingState) :=
    editor.editRevision == submitted.editor.editRevision &&
    editor.externalRevision == submitted.editor.externalRevision &&
    editingText editor == editingText submitted.editor
  if let some id := submitted.panelId then
    { model with threadPanel := model.threadPanel.map fun tp =>
        if !tp.sending || tp.panelId != id then tp
        else if (threadSubmission tp).route != submitted.route || !unchanged tp.composer then { tp with sending := false }
        else { tp with sending := false, composer := replaceText tp.composer "", alsoSendToChannel := false } }
  else
    let model := { model with composerSending := false }
    let editor := model.composerAt submitted.route
    if !unchanged editor then model
    else
      let cleared := model.setComposerAt submitted.route (replaceText editor "")
      if model.composerRoute != submitted.route then cleared
      else { cleared with
        composerPreview := none
        newMessageActive := false
        newMessageRecipients := #[]
        newMessageInput := replaceText model.newMessageInput "" }

def update (_ : Unit) (model : Model) (msg : Msg) : Step AppEffects Model Msg Unit :=
  match msg with
  | .noop => .stay model

  | .bootstrapDone (.error err) _ _ =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | _ => .stay { model with bootError := Api.failureText err }

  | .bootstrapDone (.ok data) initialHash tzOffsetMinutes =>
    let next := State.applyBootstrap model data initialHash
    let next := { next with pollingActive := true, tzOffsetMinutes }
    let dirs :=
      [runTask "apply-theme" (taskUnit (Api.hostApplyColorScheme next.colorScheme)),
       runTask "set-hash" (taskUnit (Api.hostSetHash (Util.routeHash next.route next.channels) true)),
       runTask "presence-ping" ((Api.sendPresence next.csrfToken "active").bind fun r => .pure (.presenceDone r)),
       runTask "presence-timer" ((Api.sleepMs 60000).bind fun _ => .pure .presenceTick)] ++
      startPollDirective next ++
      loadFeedDirective next.route "newest" 200 0 true false ++
      loadDmPreviewsDirective next
    { state := next, plan := ⟨dirs⟩ }

  | .reRegisterDone (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | _ =>
      { state := { model with statusBanner := some (Api.failureText err) }
        plan := .single (runTask "poll-retry" ((Api.sleepMs 3000).bind fun _ => .pure .pollRetryTick)) }

  | .reRegisterDone (.ok data) =>
    let next : Model := {
      model with
      queueId := data.queueId
      lastEventId := data.lastEventId
      pollingActive := true
      users := data.users
      channels := data.channels
      presence := data.presence
      statuses := data.statuses
      recentDms := data.recentDms
      unreadIds := data.unreadIds
      unreadStreamEntries := data.unreadStreamEntries
      unreadDmEntries := data.unreadDmEntries
      unreadMentionIds := data.unreadMentionIds
      starredIds := data.starredIds
      drafts := data.drafts
      scheduledMessages := data.scheduledMessages
      reminders := data.reminders
      statusBanner := none
    }
    { state := next, plan := ⟨startPollDirective next ++ loadFeedDirective next.route⟩ }

  | .pollDone (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | .badEventQueue => handleFailure model .badEventQueue
    | .message _ =>
      { state := { model with pollingActive := false }
        plan := .single (runTask "poll-retry" ((Api.sleepMs 2500).bind fun _ => .pure .pollRetryTick)) }

  | .pollDone (.ok events) =>
    let prevCount := model.feedMessageIds.size
    let prevThreadCount := (model.threadPanel.map (·.messages.size)).getD 0
    let next := State.applyEvents model events
    let feedDirs :=
      if next.feedMessageIds.size > prevCount then
        let newMsgs := (next.feedMessageIds.extract prevCount next.feedMessageIds.size).filterMap (State.findMessage next)
        [runTask "scroll-feed" (taskUnit (Api.hostScrollToBottom "#message_feed_container"))] ++
          markRouteReadDirective next newMsgs
      else []
    let threadDirs := match next.threadPanel with
      | some tp =>
        if tp.messages.size > prevThreadCount then
          [runTask "scroll-thread" (taskUnit (Api.hostScrollToBottom "#slack-thread-messages"))] ++
            markThreadReadDirective next tp tp.messages
        else []
      | none => []
    let themeDirs :=
      if next.colorScheme != model.colorScheme then
        [runTask "apply-theme" (taskUnit (Api.hostApplyColorScheme next.colorScheme))]
      else []
    { state := next, plan := ⟨startPollDirective next ++ feedDirs ++ threadDirs ++ themeDirs⟩ }

  | .pollRetryTick =>
    if !model.bootstrapped then .stay model
    else if model.queueId.isEmpty then
      { state := model
        plan := .single (runTask "reregister" ((Api.registerQueue model.csrfToken).bind fun r => .pure (.reRegisterDone r))) }
    else
      { state := { model with pollingActive := true }, plan := ⟨startPollDirective model⟩ }

  | .presenceTick =>
    if !model.bootstrapped then .stay model
    else
      { state := model
        plan := ⟨[
          runTask "presence-ping" ((Api.sendPresence model.csrfToken "active").bind fun r => .pure (.presenceDone r)),
          runTask "presence-timer" ((Api.sleepMs 60000).bind fun _ => .pure .presenceTick)
        ]⟩ }

  | .presenceDone (.ok j) =>
    let updates := match j.getObjVal? "presences" with
      | .ok obj => JsonCodec.decodePresenceMap obj model.users
      | _ => #[]
    let presence := updates.foldl (init := model.presence) fun acc (id, entry) =>
      (acc.filter (·.1 != id)).push (id, entry)
    let ts := JsonCodec.getNat j "server_timestamp" model.serverTimestamp
    .stay { model with presence, serverTimestamp := ts }

  | .presenceDone (.error _) => .stay model

  | .hashChanged rawHash =>
    if !model.bootstrapped then .stay model
    else
      match Util.parseHash rawHash with
      | none =>
        let defRoute := State.defaultRoute model
        if defRoute == model.route then .stay model else navigateTo model defRoute true
      | some nextRoute =>
        if nextRoute == model.route then .stay model else navigateTo model nextRoute false

  | .dismissBanner => .stay { model with statusBanner := none }

  | .selectRail tab =>
    match tab with
    | .home =>
      if model.mobileShowSidebar then
        .stay { model with railTab := .home, mobileSearchOpen := false }
      else
        let next := { model with railTab := .home, mobileShowSidebar := false }
        let route := match model.route with
          | .channel _ _ => model.route
          | _ => State.defaultRoute model
        navigateTo next route true
    | .dms =>
      if model.mobileShowSidebar then
        let next := { model with railTab := .dms, mobileSearchOpen := false }
        { state := next, plan := ⟨loadDmPreviewsDirective next⟩ }
      else
        let next := { model with railTab := .dms, mobileShowSidebar := false }
        match model.recentDms[0]? with
        | some recent =>
          let step := navigateTo next (.dm recent.userIds) true
          { step with plan := ⟨step.plan.directives ++ loadDmPreviewsDirective step.state⟩ }
        | none =>
          -- Open DM sidebar + New Message if no DMs yet
          { state := { next with newMessageActive := true, newMessageRecipients := #[] }
            plan := ⟨loadDmPreviewsDirective next⟩ }
    | .mentions => navigateTo { model with railTab := .mentions } .mentions true
    | .saved => navigateTo { model with railTab := .saved } .saved true
    | .drafts => navigateTo { model with railTab := .drafts } .drafts true

  | .navigate route => navigateTo model route true

  | .toggleMobileSidebar =>
    .stay { model with mobileShowSidebar := !model.mobileShowSidebar, mobileSearchOpen := false }

  | .toggleMobileSearch =>
    let next := !model.mobileSearchOpen
    { state := { model with mobileSearchOpen := next }
      plan := if next then .single (runTask "focus-search" (taskUnit (Api.hostFocus "#global-search"))) else .empty }

  | .toggleRightSidebar =>
    let nextOpen := !model.rightSidebarOpen
    .stay { model with rightSidebarOpen := nextOpen, threadPanel := if nextOpen then none else model.threadPanel }

  | .toggleAccountMenu anchor =>
    let next := if model.accountMenuAnchor == some anchor then none else some anchor
    .stay { model with accountMenuAnchor := next, gearMenuOpen := false, openActionMenu := none }

  | .toggleGearMenu =>
    .stay { model with gearMenuOpen := !model.gearMenuOpen, accountMenuAnchor := none, openActionMenu := none }

  | .closePopovers =>
    .stay { model with
      openActionMenu := none
      accountMenuAnchor := none
      gearMenuOpen := false
      mentionPickerTarget := none
      emojiInsertTarget := none }

  | .sidebarFilterInput input =>
    .stay { model with sidebarFilter := Forms.reduce {} model.sidebarFilter input }

  | .dmFilterInput input =>
    .stay { model with dmFilter := Forms.reduce {} model.dmFilter input }

  | .searchInput input =>
    .stay { model with searchInput := Forms.reduce {} model.searchInput input }

  | .submitSearch =>
    let q := Util.trimStr (editingText model.searchInput)
    if q.isEmpty then .stay model
    else navigateTo { model with mobileSearchOpen := false } (.search q) true

  | .clearSearch =>
    let cleared := { model with searchInput := replaceText model.searchInput "", mobileSearchOpen := false }
    match model.route with
    | .search _ => navigateTo cleared (State.defaultRoute cleared) true
    | _ => .stay cleared

  | .feedLoaded route prepend result =>
    if route != model.route then .stay model
    else match result with
    | .error err =>
      match err with
      | .unauthorized => handleFailure model .unauthorized
      | _ => .stay { model with feedLoading := false, feedError := Api.failureText err }
    | .ok resp =>
      let messages := State.mergeMessages model.messages resp.messages
      let incomingIds := (resp.messages.qsort (·.id < ·.id)).map (·.id)
      let feedMessageIds :=
        if prepend then
          let combined := incomingIds ++ model.feedMessageIds.filter (fun id => !incomingIds.contains id)
          combined
        else incomingIds
      let next : Model := {
        model with
        messages
        feedMessageIds
        feedLoading := false
        feedError := ""
        feedFoundOldest := resp.foundOldest
        feedFoundNewest := if prepend then model.feedFoundNewest else resp.foundNewest
      }
      let scrollDir := if !prepend then [runTask "scroll-feed" (taskUnit (Api.hostScrollToBottom "#message_feed_container"))] else []
      let readDir := markRouteReadDirective next resp.messages
      { state := next, plan := ⟨scrollDir ++ readDir⟩ }

  | .loadOlderFeed =>
    if model.feedLoading || model.feedFoundOldest then .stay model
    else match model.feedMessageIds[0]? with
    | none => .stay model
    | some oldestId =>
      { state := { model with feedLoading := true }
        plan := ⟨loadFeedDirective model.route (toString oldestId) 200 0 false true⟩ }

  | .dmPreviewsLoaded (.ok msgs) =>
    let merged := State.mergeMessages model.messages msgs
    let dmPreviews := msgs.foldl (init := model.dmPreviews) fun acc m =>
      (acc.filter (·.1 != m.id)).push (m.id, m)
    .stay { model with messages := merged, dmPreviews }

  | .dmPreviewsLoaded (.error _) => .stay model

  | .composerInput input =>
    .stay { model.setComposer (Forms.reduce {} model.composer input) with composerError := "" }

  | .composerFormat kind =>
    let nextText := Util.applyMarkdownFormat kind (editingText model.composer)
    { state := model.setComposer (replaceText model.composer nextText)
      plan := .single (runTask "focus-main-compose" (taskUnit (Api.hostFocus "#main-compose-input"))) }

  | .toggleMentionPicker target =>
    let next := if model.mentionPickerTarget == some target then none else some target
    .stay { model with mentionPickerTarget := next, emojiInsertTarget := none }

  | .toggleEmojiInsert target =>
    let next := if model.emojiInsertTarget == some target then none else some target
    .stay { model with emojiInsertTarget := next, mentionPickerTarget := none }

  | .insertMention target user =>
    let snippet := s!"@**{user.fullName}|{user.id}** "
    let next := updateComposerByTarget model target (appendText · snippet " ")
    let sel := if target == "thread" then "#thread-compose-input" else "#main-compose-input"
    { state := { next with mentionPickerTarget := none }
      plan := .single (runTask "focus-after-mention" (taskUnit (Api.hostFocus sel))) }

  | .insertEmoji target emojiName =>
    let snippet := s!":{emojiName}: "
    let next := updateComposerByTarget model target (appendText · snippet " ")
    let sel := if target == "thread" then "#thread-compose-input" else "#main-compose-input"
    { state := { next with emojiInsertTarget := none }
      plan := .single (runTask "focus-after-emoji" (taskUnit (Api.hostFocus sel))) }

  | .toggleComposerPreview =>
    if model.composerPreview.isSome then
      .stay { model with composerPreview := none }
    else
      let content := editingText model.composer
      if Util.trimStr content |>.isEmpty then .stay model
      else
        let route := model.composerRoute
        { state := { model with composerPreview := some "<p>Rendering preview…</p>" }
          plan := .single (runTask "preview" ((Api.renderMarkdown model.csrfToken content).bind fun r => .pure (.previewRendered route r))) }

  | .previewRendered route result =>
    if model.composerRoute != route || model.composerPreview.isNone then .stay model
    else match result with
      | .ok html => .stay { model with composerPreview := some html }
      | .error err => .stay { model with composerPreview := none, composerError := Api.failureText err }

  | .triggerUpload target =>
    let sel := if target == "thread" then "#thread-file-upload" else "#main-file-upload"
    { state := model, plan := .single (runTask "click-file-input" (taskUnit (Api.hostClick sel))) }

  | .composerFilesInput input =>
    let nextFiles := Forms.reduce {} model.composerFileInput input
    match nextFiles.snapshot.draft with
    | .files files =>
      if files.isEmpty then .stay { model with composerFileInput := nextFiles }
      else
        let seq := model.localSeq + 1
        let target := mainSubmission model
        { state := { model with composerFileInput := clearFiles nextFiles, uploading := true, localSeq := seq, composerError := "" }
          plan := .single (runTask "upload-main" ((Api.uploadFiles model.csrfToken files seq).bind fun r => .pure (.uploadDone target r))) }
    | _ => .stay { model with composerFileInput := nextFiles }

  | .threadFilesInput input =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      let nextFiles := Forms.reduce {} tp.fileInput input
      match nextFiles.snapshot.draft with
      | .files files =>
        if files.isEmpty then .stay { model with threadPanel := some { tp with fileInput := nextFiles } }
        else
          let seq := model.localSeq + 1
          let target := threadSubmission tp
          { state := { model with threadPanel := some { tp with fileInput := clearFiles nextFiles, error := "" }, uploading := true, localSeq := seq }
            plan := .single (runTask "upload-thread" ((Api.uploadFiles model.csrfToken files seq).bind fun r => .pure (.uploadDone target r))) }
      | _ => .stay { model with threadPanel := some { tp with fileInput := nextFiles } }

  | .uploadDone target result =>
    let model := { model with uploading := false }
    if let some id := target.panelId then
      .stay { model with threadPanel := model.threadPanel.map fun tp =>
        if tp.panelId != id || (threadSubmission tp).route != target.route then tp
        else match result with
          | .ok md => { tp with composer := appendText tp.composer md "\n" }
          | .error err => { tp with error := Api.failureText err } }
    else match result with
      | .ok md => .stay (model.setComposerAt target.route (appendText (model.composerAt target.route) md "\n"))
      | .error err => .stay { model with composerError := Api.failureText err }

  | .sendMainMessage =>
    let submitted := mainSubmission model
    let content := Util.trimStr (editingText model.composer)
    if content.isEmpty || model.composerSending then .stay model
    else
      let sendTask? : Option (Task AppEffects (Except ApiFailure Nat)) :=
        match submitted.route with
          | .channel sid _ => some (Api.sendChannelMessage model.csrfToken sid "" content)
          | .topic sid topic _ => some (Api.sendChannelMessage model.csrfToken sid topic content)
          | .dm ids => if ids.isEmpty then none else some (Api.sendDirectMessage model.csrfToken ids content)
          | _ => none
      match sendTask? with
      | none => .stay { model with composerError := "Pick a channel or recipient to send a message." }
      | some task =>
        { state := { model with composerSending := true, composerError := "", composerPreview := none }
          plan := .single (runTask "send-main" (task.bind fun r => .pure (.mainMessageSent submitted r))) }

  | .mainMessageSent submitted (.ok _) =>
    { state := confirmSubmission model submitted
      plan := .single (runTask "scroll-feed" (taskUnit (Api.hostScrollToBottom "#message_feed_container"))) }

  | .mainMessageSent _ (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | _ => .stay { model with composerSending := false, composerError := Api.failureText err }

  | .saveCurrentDraft =>
    let submitted := mainSubmission model
    let content := Util.trimStr (editingText model.composer)
    if content.isEmpty || model.composerSending then .stay model
    else
      let (dtype, toIds, topic) := match submitted.route with
        | .channel sid _ => ("stream", #[sid], "")
        | .topic sid t _ => ("stream", #[sid], t)
        | .dm ids => ("private", ids, "")
        | _ => ("stream", #[], "")
      if toIds.isEmpty then .stay { model with composerError := "Open a channel or DM to save a draft." }
      else
        { state := setSending model submitted true
          plan := .single (runTask "save-draft" ((Api.createDraft model.csrfToken dtype toIds topic content).bind
            fun r => .pure (.draftSaved submitted r))) }

  | .draftSaved submitted (.ok _) =>
    .stay { confirmSubmission model submitted with statusBanner := some "Draft saved." }
  | .draftSaved submitted (.error err) =>
    handleFailure (setSending model submitted false) err

  -- New Message "To:" Screen
  | .openNewMessage =>
    { state := { model with
        newMessageActive := true
        newMessageRecipients := #[]
        newMessageInput := replaceText model.newMessageInput ""
        mobileShowSidebar := false
        openActionMenu := none }
      plan := .single (runTask "focus-new-msg" (taskUnit (Api.hostFocus "#slack-new-message-input"))) }

  | .closeNewMessage =>
    .stay { model with newMessageActive := false, newMessageRecipients := #[], newMessageInput := replaceText model.newMessageInput "" }

  | .newMessageInput input =>
    .stay { model with newMessageInput := Forms.reduce {} model.newMessageInput input }

  | .pickFirstNewMessageSuggestion =>
    let suggestions : Array State.NewMsgSuggestion := State.newMessageSuggestions model (editingText model.newMessageInput)
    match suggestions[0]? with
    | some (State.NewMsgSuggestion.channel ch) =>
      let cleared := { model with newMessageActive := false, newMessageRecipients := #[], newMessageInput := replaceText model.newMessageInput "" }
      navigateTo cleared (.channel ch.id none) true
    | some (State.NewMsgSuggestion.user u) =>
      let recips := Util.sortDedupNat (model.newMessageRecipients.push u.id)
      let next := { model with newMessageRecipients := recips, newMessageInput := replaceText model.newMessageInput "" }
      navigateTo next (.dm recips) true (keepNewMessage := true)
    | none => .stay model

  | .pickNewMessageChannel streamId =>
    let cleared := { model with newMessageActive := false, newMessageRecipients := #[], newMessageInput := replaceText model.newMessageInput "" }
    navigateTo cleared (.channel streamId none) true

  | .addNewMessageRecipient userId =>
    let recips := Util.sortDedupNat (model.newMessageRecipients.push userId)
    let next := { model with newMessageRecipients := recips, newMessageInput := replaceText model.newMessageInput "" }
    navigateTo next (.dm recips) true (keepNewMessage := true)

  | .removeNewMessageRecipient userId =>
    let recips := model.newMessageRecipients.filter (· != userId)
    let next := { model with newMessageRecipients := recips }
    if recips.isEmpty then .stay next
    else navigateTo next (.dm recips) true (keepNewMessage := true)

  -- Thread Panel & Slack-mode "Reply in thread"
  | .replyInThread msgId =>
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      if m.msgType != "stream" then .stay model
      else match m.streamId with
      | none => .stay model
      | some sid =>
        if !m.subject.isEmpty then
          openThreadPanel model sid m.subject (some m.id)
        else
          -- General chat message: fetch existing topics, generate unique topic, PATCH message, open thread!
          { state := { model with openActionMenu := none }
            plan := .single (runTask "thread-topics" ((Api.fetchChannelTopics sid).bind
              fun r => .pure (.channelTopicsForThread msgId sid r))) }

  | .channelTopicsForThread msgId streamId result =>
    let existing := match result with | .ok ts => ts | .error _ => #[]
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      let newTopic := Util.generateThreadTopic m.content m.senderFullName existing
      { state := model
        plan := .single (runTask "start-thread-move"
          ((Api.moveMessage model.csrfToken msgId none newTopic "change_one").bind
            fun r => .pure (.threadStarted streamId newTopic msgId r))) }

  | .threadStarted streamId topic msgId (.ok _) =>
    -- Optimistically update message subject locally so thread panel immediately sees root
    let messages := model.messages.map fun m =>
      if m.id == msgId then { m with subject := topic } else m
    openThreadPanel { model with messages } streamId topic (some msgId)

  | .threadStarted _ _ _ (.error err) => handleFailure model err

  | .openThread streamId topic rootId =>
    openThreadPanel model streamId topic rootId

  | .closeThread =>
    .stay { model with threadPanel := none, openActionMenu := none }

  | .threadLoaded streamId topic prepend result =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if tp.streamId != streamId || tp.topic.toLower != topic.toLower then .stay model
      else match result with
      | .error err =>
        .stay { model with threadPanel := some { tp with loading := false, loadingEarlier := false, error := Api.failureText err } }
      | .ok resp =>
        let merged := State.mergeMessages tp.messages resp.messages
        let allMessages := State.mergeMessages model.messages resp.messages
        let nextTp : ThreadPanelState := {
          tp with
          messages := merged
          rootMessageId := merged[0]?.map (·.id) |>.or tp.rootMessageId
          loading := false
          loadingEarlier := false
          foundOldest := resp.foundOldest
          error := ""
        }
        let next := { model with messages := allMessages, threadPanel := some nextTp }
        let readDirs := markThreadReadDirective next nextTp resp.messages
        let rootDirs := if !prepend && !resp.foundOldest then [loadThreadRootDirective streamId topic] else []
        let scrollDirs := if !prepend then [runTask "scroll-thread" (taskUnit (Api.hostScrollToBottom "#slack-thread-messages"))] else []
        { state := next, plan := ⟨readDirs ++ rootDirs ++ scrollDirs⟩ }

  | .threadRootLoaded streamId topic (.ok resp) =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if tp.streamId != streamId || tp.topic.toLower != topic.toLower then .stay model
      else
        let merged := State.mergeMessages tp.messages resp.messages
        let rootId := resp.messages[0]?.map (·.id) |>.or tp.rootMessageId
        .stay { model with
          messages := State.mergeMessages model.messages resp.messages
          threadPanel := some { tp with messages := merged, rootMessageId := rootId } }

  | .threadRootLoaded _ _ (.error _) => .stay model

  | .loadEarlierThread =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if tp.loadingEarlier || tp.foundOldest then .stay model
      else
        -- Anchor at oldest loaded reply (index 1 if root pinned separately, else index 0)
        let anchor? := if tp.messages.size > 1 then tp.messages[1]? else tp.messages[0]?
        match anchor? with
        | none => .stay model
        | some a =>
          { state := { model with threadPanel := some { tp with loadingEarlier := true } }
            plan := .single (loadThreadDirective tp.streamId tp.topic (toString a.id) 200 false true) }

  | .threadComposerInput input =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      .stay { model with threadPanel := some { tp with composer := Forms.reduce {} tp.composer input, error := "" } }

  | .threadComposerFormat kind =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      let nextText := Util.applyMarkdownFormat kind (editingText tp.composer)
      { state := { model with threadPanel := some { tp with composer := replaceText tp.composer nextText } }
        plan := .single (runTask "focus-thread-compose" (taskUnit (Api.hostFocus "#thread-compose-input"))) }

  | .toggleAlsoSendToChannel =>
    match model.threadPanel with
    | none => .stay model
    | some tp => .stay { model with threadPanel := some { tp with alsoSendToChannel := !tp.alsoSendToChannel } }

  | .sendThreadReply =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      let content := Util.trimStr (editingText tp.composer)
      if content.isEmpty || tp.sending then .stay model
      else
        let also := tp.alsoSendToChannel
        let submitted := threadSubmission tp
        { state := setSending model submitted true
          plan := .single (runTask s!"send-thread-{tp.panelId}"
            ((Api.sendChannelMessage model.csrfToken tp.streamId tp.topic content).bind
              fun r => .pure (.threadReplySent submitted also r))) }

  | .threadReplySent submitted alsoChannel (.ok _) =>
    let content := Util.trimStr (editingText submitted.editor)
    let alsoDir := match submitted.route, alsoChannel with
    | .topic streamId _ _, true =>
      [runTask "send-also-channel" ((Api.sendChannelMessage model.csrfToken streamId "" content).bind
        fun r => .pure (.apiDone none (r.map fun _ => ())))]
    | _, _ => []
    { state := confirmSubmission model submitted
      plan := ⟨alsoDir ++ [runTask "scroll-thread" (taskUnit (Api.hostScrollToBottom "#slack-thread-messages"))]⟩ }

  | .threadReplySent submitted _ (.error err) =>
    match model.threadPanel with
    | some tp =>
      if submitted.panelId != some tp.panelId || err == .unauthorized then handleFailure model err
      else .stay { model with threadPanel := some { tp with sending := false, error := Api.failureText err } }
    | none => handleFailure model err

  -- Message Actions
  | .toggleActionMenu msgId inThread =>
    let target : MessageActionMenu := { messageId := msgId, inThread }
    let next := if model.openActionMenu == some target then none else some target
    .stay { model with openActionMenu := next, accountMenuAnchor := none, gearMenuOpen := false }

  | .toggleReaction msgId emojiName emojiCode reactionType =>
    let alreadyReacted := match State.findMessage model msgId with
      | some m => m.reactions.any fun r => r.userId == model.selfUserId && r.emojiCode == emojiCode && r.reactionType == reactionType
      | none => false
    let add := !alreadyReacted
    { state := { model with openActionMenu := none, modal := match model.modal with | .emojiPicker _ _ => .none | other => other }
      plan := .single (runTask s!"react-{msgId}"
        ((Api.toggleReaction model.csrfToken msgId add emojiName emojiCode reactionType).bind
          fun r => .pure (.apiDone none r))) }

  | .toggleStar msgId =>
    let op := if State.isMessageStarred model msgId then "remove" else "add"
    { state := { model with openActionMenu := none }
      plan := .single (runTask s!"star-{msgId}"
        ((Api.updateMessageFlags model.csrfToken #[msgId] "starred" op).bind
          fun r => .pure (.apiDone none r))) }

  | .openEmojiPicker msgId inThread =>
    .stay { model with openActionMenu := none, modal := .emojiPicker msgId inThread }

  | .startEditMessage msgId inThread readOnly =>
    { state := { model with openActionMenu := none }
      plan := .single (runTask s!"fetch-raw-{msgId}"
        ((Api.fetchRawMessage msgId).bind fun r => .pure (.rawMessageLoaded msgId inThread readOnly r))) }

  | .rawMessageLoaded msgId inThread readOnly (.ok raw) =>
    if inThread then
      let tp := model.threadPanel.map fun t => {
        t with
        editingMessageId := some msgId
        editDraft := replaceText t.editDraft raw
        editReadOnly := readOnly
      }
      .stay { model with threadPanel := tp }
    else
      .stay { model with
        mainEditMessageId := some msgId
        mainEditDraft := replaceText model.mainEditDraft raw
        mainEditReadOnly := readOnly }

  | .rawMessageLoaded _ _ _ (.error err) => handleFailure model err

  | .mainEditInput input =>
    .stay { model with mainEditDraft := Forms.reduce {} model.mainEditDraft input }

  | .threadEditInput input =>
    .stay { model with threadPanel := model.threadPanel.map fun tp => { tp with editDraft := Forms.reduce {} tp.editDraft input } }

  | .saveEditMessage inThread =>
    if inThread then
      match model.threadPanel with
      | some tp =>
        match tp.editingMessageId with
        | some msgId =>
          let content := Util.trimStr (editingText tp.editDraft)
          if content.isEmpty then .stay model
          else
            { state := { model with threadPanel := some { tp with editingMessageId := none } }
              plan := .single (runTask s!"save-edit-{msgId}"
                ((Api.updateMessageContent model.csrfToken msgId content).bind fun r => .pure (.apiDone none r))) }
        | none => .stay model
      | none => .stay model
    else
      match model.mainEditMessageId with
      | some msgId =>
        let content := Util.trimStr (editingText model.mainEditDraft)
        if content.isEmpty then .stay model
        else
          { state := { model with mainEditMessageId := none }
            plan := .single (runTask s!"save-edit-{msgId}"
              ((Api.updateMessageContent model.csrfToken msgId content).bind fun r => .pure (.apiDone none r))) }
      | none => .stay model

  | .cancelEditMessage inThread =>
    if inThread then
      .stay { model with threadPanel := model.threadPanel.map fun tp => { tp with editingMessageId := none } }
    else
      .stay { model with mainEditMessageId := none }

  | .quoteMessage msgId inThread =>
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      let plain := Util.collapseWhitespace (Util.stripHtml m.content)
      let quote := s!"> @_**{m.senderFullName}|{m.senderId}** said:\n> {plain}\n\n"
      let target := if inThread then "thread" else "main"
      let next := updateComposerByTarget { model with openActionMenu := none } target (appendText · quote "\n")
      let sel := if inThread then "#thread-compose-input" else "#main-compose-input"
      { state := next, plan := .single (runTask "focus-quote" (taskUnit (Api.hostFocus sel))) }

  | .forwardMessage msgId =>
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      let plain := Util.collapseWhitespace (Util.stripHtml m.content)
      let fwd := s!"> Forwarded from **{m.senderFullName}**:\n> {plain}\n"
      let next := { model.setComposer (appendText model.composer fwd "\n") with
        threadPanel := none
        openActionMenu := none }
      { state := next, plan := .single (runTask "focus-fwd" (taskUnit (Api.hostFocus "#main-compose-input"))) }

  | .markUnreadFrom msgId inThread =>
    let ids :=
      if inThread then
        match model.threadPanel with
        | some tp => (tp.messages.filter (·.id >= msgId)).map (·.id)
        | none => #[msgId]
      else
        let feed := State.feedMessages model
        let tail := (feed.filter (·.id >= msgId)).map (·.id)
        if tail.isEmpty then #[msgId] else tail
    let nextTp := if inThread then model.threadPanel.map fun tp => { tp with markReadPaused := true } else model.threadPanel
    { state := { model with openActionMenu := none, threadPanel := nextTp }
      plan := .single (runTask "mark-unread"
        ((Api.updateMessageFlags model.csrfToken ids "read" "remove").bind
          fun r => .pure (.apiDone (some "Marked as unread.") r))) }

  | .copyMessageLink msgId =>
    let link := match State.findMessage model msgId with
      | some m =>
        match m.streamId with
        | some sid =>
          let slug := (State.findChannel model sid).map (fun c => Util.slugify c.name) |>.getD "channel"
          if m.subject.isEmpty then s!"#narrow/channel/{sid}-{slug}/near/{msgId}"
          else s!"#narrow/channel/{sid}-{slug}/topic/{Util.urlEncode m.subject}/near/{msgId}"
        | none => s!"#narrow/dm/{Util.dmKey (Util.dmOtherIds model.selfUserId m.dmUserIds)}"
      | none => s!"#narrow/id/{msgId}"
    { state := { model with openActionMenu := none }
      plan := .single (runTask "copy-link" ((Api.hostCopyText link).bind fun ok => .pure (.copiedFeedback ok))) }

  | .copiedFeedback ok =>
    .stay { model with statusBanner := some (if ok then "Link copied to clipboard." else "Could not copy link.") }

  | .openMoveModal msgId =>
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      let sid := m.streamId.getD ((State.subscribedChannels model)[0]?.map (·.id) |>.getD 1)
      .stay { model with
        openActionMenu := none
        modal := .moveMessage msgId sid (textEditing m.subject) "change_one" "" }

  | .moveModalStream sid =>
    match model.modal with
    | .moveMessage msgId _ topic mode err =>
      .stay { model with modal := .moveMessage msgId sid topic mode err }
    | _ => .stay model

  | .moveModalTopic input =>
    match model.modal with
    | .moveMessage msgId sid topic mode err =>
      .stay { model with modal := .moveMessage msgId sid (Forms.reduce {} topic input) mode err }
    | _ => .stay model

  | .moveModalPropagate mode =>
    match model.modal with
    | .moveMessage msgId sid topic _ err =>
      .stay { model with modal := .moveMessage msgId sid topic mode err }
    | _ => .stay model

  | .submitMoveMessage =>
    match model.modal with
    | .moveMessage msgId sid topic mode _ =>
      let topicStr := Util.trimStr (editingText topic)
      { state := { model with modal := .none }
        plan := .single (runTask s!"move-{msgId}"
          ((Api.moveMessage model.csrfToken msgId (some sid) topicStr mode).bind
            fun r => .pure (.apiDone (some "Message moved.") r))) }
    | _ => .stay model

  | .openDeleteConfirm msgId =>
    .stay { model with openActionMenu := none, modal := .deleteConfirm msgId }

  | .confirmDeleteMessage msgId =>
    { state := { model with modal := .none }
      plan := .single (runTask s!"delete-{msgId}"
        ((Api.deleteMessage model.csrfToken msgId).bind fun r => .pure (.apiDone (some "Message deleted.") r))) }

  | .openReadReceipts msgId =>
    { state := { model with openActionMenu := none, modal := .readReceipts msgId true #[] }
      plan := .single (runTask s!"receipts-{msgId}"
        ((Api.fetchReadReceipts msgId).bind fun r => .pure (.readReceiptsLoaded msgId r))) }

  | .readReceiptsLoaded msgId (.ok userIds) =>
    match model.modal with
    | .readReceipts id _ _ =>
      if id == msgId then .stay { model with modal := .readReceipts msgId false userIds } else .stay model
    | _ => .stay model

  | .readReceiptsLoaded _ (.error err) =>
    { state := { model with modal := .none, statusBanner := some (Api.failureText err) } }

  | .openReminderModal msgId =>
    .stay { model with openActionMenu := none, modal := .reminder msgId 30 "" }

  | .reminderDelay minutes =>
    match model.modal with
    | .reminder msgId _ err => .stay { model with modal := .reminder msgId minutes err }
    | _ => .stay model

  | .submitReminder =>
    match model.modal with
    | .reminder msgId delayMin _ =>
      { state := { model with modal := .none }
        plan := .single (runTask "create-reminder"
          ((Api.createReminder model.csrfToken msgId delayMin).bind
            fun r => .pure (.apiDone (some s!"Reminder set for {delayMin} min from now.") r))) }
    | _ => .stay model

  | .deleteReminder remId =>
    { state := model
      plan := .single (runTask s!"del-rem-{remId}"
        ((Api.deleteReminder model.csrfToken remId).bind fun r => .pure (.apiDone (some "Reminder removed.") r))) }

  -- Scheduled Messages & Drafts
  | .openScheduleModal inThread =>
    -- Browser history can change the active conversation while the dialog is open.
    let submitted? := if inThread then model.threadPanel.map threadSubmission else some (mainSubmission model)
    match submitted? with
    | none => .stay model
    | some submitted => .stay { model with modal := .scheduleMessage submitted 30 "" }

  | .scheduleDelay minutes =>
    match model.modal with
    | .scheduleMessage submitted _ err => .stay { model with modal := .scheduleMessage submitted minutes err }
    | _ => .stay model

  | .submitScheduledMessage =>
    match model.modal with
    | .scheduleMessage submitted delayMin _ =>
      let sending : Bool := match submitted.panelId with
        | some id => model.threadPanel.any fun tp => tp.panelId == id && tp.sending
        | none => model.composerSending
      let content := Util.trimStr (editingText submitted.editor)
      if sending then .stay { model with modal := .scheduleMessage submitted delayMin "A submission is in progress." }
      else if content.isEmpty then .stay { model with modal := .scheduleMessage submitted delayMin "Message cannot be empty." }
      else
        let target? : Option (String × Json × String) := match submitted.route with
          | .channel sid _ => some ("stream", toJson sid, "")
          | .topic sid t _ => some ("stream", toJson sid, t)
          | .dm ids => if ids.isEmpty then none else some ("direct", toJson ids, "")
          | _ => none
        match target? with
        | none => .stay { model with modal := .scheduleMessage submitted delayMin "Open a channel or DM first." }
        | some (mtype, toVal, topic) =>
          let key := submitted.panelId.map (s!"create-sched-thread-{·}") |>.getD "create-sched"
          { state := setSending { model with modal := .none } submitted true
            plan := .single (runTask key
              ((Api.createScheduledMessage model.csrfToken mtype toVal topic content delayMin).bind
                fun r => .pure (.messageScheduled submitted delayMin r))) }
    | _ => .stay model

  | .messageScheduled submitted delayMin (.ok _) =>
    .stay { confirmSubmission model submitted with statusBanner := some s!"Message scheduled for {delayMin} min from now." }
  | .messageScheduled submitted delayMin (.error err) =>
    let next := setSending model submitted false
    let retry := { next with modal := .scheduleMessage submitted delayMin (Api.failureText err) }
    match err with
    | .message _ => .stay retry
    | _ => handleFailure retry err

  | .restoreDraft draft =>
    match draft.to[0]? with
    | none => .stay { model with statusBanner := some "This draft has no destination." }
    | some id =>
      let targetRoute : ViewRoute :=
        if draft.draftType != "stream" then .dm (Util.dmOtherIds model.selfUserId draft.to)
        else if draft.topic.isEmpty then .channel id else .topic id draft.topic
      let step := navigateTo model targetRoute true
      { step with state := step.state.setComposer (replaceText step.state.composer draft.content) }

  | .deleteDraft draftId =>
    { state := model
      plan := .single (runTask s!"del-draft-{draftId}"
        ((Api.deleteDraft model.csrfToken draftId).bind fun r => .pure (.apiDone (some "Draft deleted.") r))) }

  | .deleteScheduled schedId =>
    { state := model
      plan := .single (runTask s!"del-sched-{schedId}"
        ((Api.deleteScheduledMessage model.csrfToken schedId).bind fun r => .pure (.apiDone (some "Scheduled message cancelled.") r))) }

  -- Channels
  | .openCreateChannelModal =>
    .stay { model with modal := .createChannel (textEditing "") (textEditing "") false "" }

  | .createChannelName input =>
    match model.modal with
    | .createChannel name desc priv _ =>
      .stay { model with modal := .createChannel (Forms.reduce {} name input) desc priv "" }
    | _ => .stay model

  | .createChannelDesc input =>
    match model.modal with
    | .createChannel name desc priv _ =>
      .stay { model with modal := .createChannel name (Forms.reduce {} desc input) priv "" }
    | _ => .stay model

  | .toggleCreateChannelPrivate =>
    match model.modal with
    | .createChannel name desc priv err =>
      .stay { model with modal := .createChannel name desc (!priv) err }
    | _ => .stay model

  | .submitCreateChannel =>
    match model.modal with
    | .createChannel name desc priv _ =>
      let n := Util.trimStr (editingText name)
      let d := Util.trimStr (editingText desc)
      if n.isEmpty then
        .stay { model with modal := .createChannel name desc priv "Channel name is required." }
      else
        { state := { model with modal := .none }
          plan := .single (runTask "create-channel"
            ((Api.subscribeChannel model.csrfToken n d priv).bind
              fun r => .pure (.apiDone (some s!"Created #{n}.") r))) }
    | _ => .stay model

  | .openChannelSettings streamId =>
    match State.findChannel model streamId with
    | none => .stay model
    | some ch =>
      .stay { model with
        modal := .channelSettings ch.id (textEditing ch.name) (textEditing ch.description) ch.isMuted "" }

  | .channelSettingsName input =>
    match model.modal with
    | .channelSettings sid name desc muted _ =>
      .stay { model with modal := .channelSettings sid (Forms.reduce {} name input) desc muted "" }
    | _ => .stay model

  | .channelSettingsDesc input =>
    match model.modal with
    | .channelSettings sid name desc muted _ =>
      .stay { model with modal := .channelSettings sid name (Forms.reduce {} desc input) muted "" }
    | _ => .stay model

  | .toggleChannelSettingsMuted =>
    match model.modal with
    | .channelSettings sid name desc muted err =>
      .stay { model with modal := .channelSettings sid name desc (!muted) err }
    | _ => .stay model

  | .submitChannelSettings =>
    match model.modal with
    | .channelSettings sid name desc muted _ =>
      let n := Util.trimStr (editingText name)
      let d := Util.trimStr (editingText desc)
      let muteDir := runTask "ch-mute" ((Api.updateSubscriptionMuted model.csrfToken sid muted).bind
        fun r => .pure (.apiDone (some "Channel settings updated.") r))
      let infoDir := if model.selfIsAdmin && !n.isEmpty then
        [runTask "ch-info" ((Api.updateChannelInfo model.csrfToken sid n d).bind fun r => .pure (.apiDone none r))]
      else []
      { state := { model with modal := .none }, plan := ⟨muteDir :: infoDir⟩ }
    | _ => .stay model

  | .joinChannel name =>
    { state := model
      plan := .single (runTask s!"join-{name}"
        ((Api.subscribeChannel model.csrfToken name "" false).bind
          fun r => .pure (.apiDone (some s!"Joined #{name}.") r))) }

  | .leaveChannel name =>
    { state := model
      plan := .single (runTask s!"leave-{name}"
        ((Api.unsubscribeChannel model.csrfToken name).bind
          fun r => .pure (.apiDone (some s!"Left #{name}.") r))) }

  -- Settings & Auth
  | .setColorScheme scheme =>
    { state := { model with colorScheme := scheme }
      plan := ⟨[
        runTask "apply-theme" (taskUnit (Api.hostApplyColorScheme scheme)),
        runTask "save-theme" ((Api.updateSettings model.csrfToken [("color_scheme", toString scheme)]).bind
          fun r => .pure (.settingsSaved "Theme updated." r))
      ]⟩ }

  | .toggleEnterSends =>
    let next := !model.enterSends
    { state := { model with enterSends := next }
      plan := .single (runTask "save-enter"
        ((Api.updateSettings model.csrfToken [("enter_sends", if next then "true" else "false")]).bind
          fun r => .pure (.settingsSaved "Composer preference updated." r))) }

  | .settingsFullNameInput input =>
    .stay { model with settingsFullName := Forms.reduce {} model.settingsFullName input, settingsMessage := "" }

  | .settingsStatusInput input =>
    .stay { model with settingsStatusText := Forms.reduce {} model.settingsStatusText input, settingsMessage := "" }

  | .settingsOldPwInput input =>
    .stay { model with settingsOldPw := Forms.reduce {} model.settingsOldPw input, settingsMessage := "" }

  | .settingsNewPwInput input =>
    .stay { model with settingsNewPw := Forms.reduce {} model.settingsNewPw input, settingsMessage := "" }

  | .saveProfileSettings =>
    let name := Util.trimStr (editingText model.settingsFullName)
    if name.isEmpty then .stay { model with settingsMessage := "Display name cannot be empty." }
    else
      { state := model
        plan := .single (runTask "save-name"
          ((Api.updateSettings model.csrfToken [("full_name", name)]).bind
            fun r => .pure (.settingsSaved "Profile updated." r))) }

  | .saveUserStatus =>
    let status := Util.trimStr (editingText model.settingsStatusText)
    { state := model
      plan := .single (runTask "save-status"
        ((Api.updateUserStatus model.csrfToken status).bind
          fun r => .pure (.settingsSaved "Status updated." r))) }

  | .submitChangePassword =>
    let oldPw := editingText model.settingsOldPw
    let newPw := editingText model.settingsNewPw
    if oldPw.isEmpty || newPw.length < 8 then
      .stay { model with settingsMessage := "Enter your current password and a new password (8+ chars)." }
    else
      { state := { model with
          settingsOldPw := replaceText model.settingsOldPw ""
          settingsNewPw := replaceText model.settingsNewPw "" }
        plan := .single (runTask "change-pw"
          ((Api.updateSettings model.csrfToken [("old_password", oldPw), ("new_password", newPw)]).bind
            fun r => .pure (.settingsSaved "Password updated." r))) }

  | .settingsSaved message (.ok _) =>
    .stay { model with settingsMessage := message }

  | .settingsSaved _ (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | _ => .stay { model with settingsMessage := Api.failureText err }

  | .openHelpModal =>
    .stay { model with gearMenuOpen := false, accountMenuAnchor := none, modal := .help }

  | .closeModal =>
    .stay { model with modal := .none }

  | .copySelfEmail =>
    { state := { model with accountMenuAnchor := none }
      plan := .single (runTask "copy-email" ((Api.hostCopyText model.selfEmail).bind fun ok =>
        .pure (.apiDone (some (if ok then "Copied email address." else "Could not copy email address.")) (.ok ())))) }

  | .startGoogleAuth returnPath loginHint =>
    let params :=
      let base := if returnPath.isEmpty then [] else [("next", returnPath)]
      match loginHint with
      | some hint => if hint.isEmpty then base else base ++ [("login_hint", hint)]
      | none => base
    let url := "/auth/google/start" ++ Util.encodeQuery params
    { state := { model with accountMenuAnchor := none, gearMenuOpen := false }
      plan := .single (runTask "google-auth" (taskUnit (Api.hostRedirect url))) }

  | .linkGoogleAccount =>
    { state := { model with accountMenuAnchor := none, settingsMessage := "" }
      plan := .single (runTask "link-google"
        ((Api.linkGoogleAccount model.csrfToken).bind fun r => .pure (.googleLinkStarted r))) }

  | .googleLinkStarted (.ok url) =>
    { state := model, plan := .single (runTask "google-link-redirect" (taskUnit (Api.hostRedirect url))) }

  | .googleLinkStarted (.error err) => handleFailure model err

  | .revokeGoogleGrant =>
    if model.revokingGoogle then .stay model
    else
      { state := { model with revokingGoogle := true, settingsMessage := "" }
        plan := .single (runTask "revoke-google" ((Api.revokeGoogleGrant model.csrfToken).bind
          fun r => .pure (.googleGrantRevoked r))) }

  | .googleGrantRevoked (.ok _) =>
    { state := { model with revokingGoogle := false, settingsMessage := "Revoked stored Google OAuth tokens." }
      plan := .single (runTask "oauth-status" (Api.fetchOAuthStatus.bind fun r => .pure (.oauthStatusLoaded r))) }

  | .googleGrantRevoked (.error err) =>
    match err with
    | .unauthorized => handleFailure { model with revokingGoogle := false } .unauthorized
    | _ => .stay { model with revokingGoogle := false, settingsMessage := Api.failureText err }

  | .oauthStatusLoaded (.ok status) =>
    .stay { model with oauthStatus := status }

  | .oauthStatusLoaded (.error _) =>
    .stay model

  | .signOut =>
    { state := { model with accountMenuAnchor := none, statusBanner := none }
      plan := .single (runTask "logout" ((Api.logout model.csrfToken).bind fun r => .pure (.signOutDone r))) }

  | .signOutDone (.ok _) =>
    { state := model, plan := .single (runTask "redirect-logout" (taskUnit (Api.hostRedirect "/login/"))) }

  | .signOutDone (.error err) =>
    .stay { model with statusBanner := some s!"Sign out failed. {Api.failureText err}" }

  | .apiDone banner (.ok _) =>
    .stay { model with statusBanner := banner.or model.statusBanner }

  | .apiDone _ (.error err) => handleFailure model err

end LipWeb.Update
