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
    { state := { State.replaceQueue model "" with
        pollingActive := false, statusBanner := some "Reconnecting live event stream…" }
      plan := .single (runTask "reregister" ((Api.registerQueue model.csrfToken).bind fun r => .pure (.reRegisterDone r))) }
  | .message _ | .payloadLimit =>
    .stay { model with statusBanner := some (Api.failureText err) }

private def startPollDirective (model : Model) : List (Directive AppEffects Msg) :=
  if model.queueId.isEmpty then []
  else [runTask "events-poll" ((Api.pollEvents model.queueId model.lastEventId).bind fun r => .pure (.pollDone r))]

-- Retry inside the same task so the anchor, generation and pending live changes
-- still belong to the original request. Never open an unrequested direction.
private def fetchHistory (narrow : Json) (anchor : String) (numBefore numAfter : Nat) (includeAnchor : Bool) :
    Task AppEffects (Except ApiFailure MessagesResponse) :=
  (Api.fetchMessages narrow anchor numBefore numAfter includeAnchor).bind fun result =>
    match result with
    | .error .payloadLimit =>
      let halve (n : Nat) := if n > 1 then n / 2 else n
      let before := halve numBefore
      let after := halve numAfter
      if _ : before + after < numBefore + numAfter then
        fetchHistory narrow anchor before after includeAnchor
      else .pure result
    | _ => .pure result
termination_by numBefore + numAfter

private def loadFeedDirective (model : Model) (anchor : String := "newest")
    (numBefore : Nat := 200) (numAfter : Nat := 0) (includeAnchor : Bool := true) :
    List (Directive AppEffects Msg) :=
  let route := model.route
  if !route.hasFeed then []
  else
    [runTask "load-feed" ((fetchHistory (Api.narrowJson route) anchor numBefore numAfter includeAnchor).bind
      fun r => .pure (.feedLoaded model.queueEpoch model.historyRequestGen route r))]

private def initialFeed (model : Model) : List (Directive AppEffects Msg) :=
  match model.route.anchor? with
  | some id => loadFeedDirective model (toString id) 100 100
  | none => loadFeedDirective model

private def withFeedReload (before : Model) (step : Step AppEffects Model Msg Unit) : Step AppEffects Model Msg Unit :=
  if before.historyRequestGen == step.state.historyRequestGen then step
  else { step with plan := ⟨step.plan.directives ++ initialFeed step.state⟩ }

private def paginateFeed (model : Model) (newer : Bool) : Step AppEffects Model Msg Unit :=
  let anchor := if newer then model.newestHistoryAnchor else model.feedHistoryAnchor
  let foundEnd := if newer then model.feedFoundNewest else model.feedFoundOldest
  if model.feedLoading || foundEnd then .stay model
  else match anchor with
  | none => .stay model
  | some id =>
    let next := { model with
      historyRequestGen := model.historyRequestGen + 1
      feedLoad := if newer then FeedLoad.newer else .older
      feedError := if model.feedError == State.unavailableAnchorError then model.feedError else "" }
    let dirs := if newer then loadFeedDirective next (toString id) 0 200 false
      else loadFeedDirective next (toString id) 200 0 false
    { state := next, plan := ⟨dirs⟩ }

-- ID pages are sorted ascending and can stop at the byte limit.
private def batchRemaining (batch : List Nat) (result : Except ApiFailure MessagesResponse) : List Nat :=
  match result with
  | .error _ => batch
  | .ok resp =>
    if !resp.historyLimited then [] else
    match resp.messages.back? with
    | some last => batch.filter (· > last.id)
    | none => batch

private def previewBatch (step : Step AppEffects Model Msg Unit) (ids : List Nat) : Step AppEffects Model Msg Unit :=
  let model := step.state
  let gen := model.previewGen + 1
  let batch := ids.take messageIdBatchSize
  let rest := ids.drop messageIdBatchSize
  let fetch := runTask "dm-previews" ((Api.fetchMessagesByIds batch.toArray).bind fun r =>
    -- A failed preview must still release the batch and let later previews load.
    let remaining := if r.isOk then batchRemaining batch r ++ rest else rest
    .pure (.dmPreviewsLoaded model.queueEpoch gen remaining r))
  { step with state := { model with previewGen := gen }, plan := ⟨step.plan.directives ++ [fetch]⟩ }

private def savedBatch (step : Step AppEffects Model Msg Unit) (retry : Array Nat := #[]) :
    Step AppEffects Model Msg Unit := Id.run do
  let mut model := step.state
  let mut pendingStars := #[]
  let mut satisfied := #[]
  for req in model.pendingStars do
    if State.starInvalidated model req.id req.requiredRev then continue
    if let some m := (State.findMessage model req.id).filter (State.satisfiesStar model req) then
      let bodyRev := model.messageRev.getD m.id 0
      model := State.confirmSavedStars model #[m] bodyRev
      if model.feedMessageIds.contains m.id || model.hasLiveStar m.id ||
          (State.inFeedWindow model m.id && bodyRev > model.feedRevAt m.id) then
        satisfied := satisfied.push m.id
    else
      pendingStars := pendingStars.push req
  if model.route == .saved && !satisfied.isEmpty then
    model := (State.reconcileFeed model satisfied).1
  -- Keep fresh IDs in FIFO order and try the second half of a failed batch first.
  let mut limit := model.savedBatchLimit
  if !retry.isEmpty then
    let (retried, fresh) := pendingStars.partition (fun req => retry.contains req.id)
    let mid := max 1 (retried.size / 2)
    pendingStars := fresh ++ retried.drop mid ++ retried.take mid
    if !fresh.isEmpty then limit := min limit fresh.size
  let batch := (pendingStars.take limit).map (·.id)
  let gen := model.savedGen + 1
  let next := { model with savedGen := gen, savedInFlight := !batch.isEmpty, pendingStars, savedChanges := #[] }
  if batch.isEmpty then return { step with state := { next with savedBatchLimit := messageIdBatchSize } }
  let request := Api.fetchMessagesByIds batch
  let request := if retry.isEmpty then request else (Api.sleepMs 2500).bind fun _ => request
  let fetch := runTask "saved-messages" (request.bind fun r =>
    .pure (.savedMessagesLoaded model.queueEpoch gen batch r))
  return { step with state := next, plan := ⟨step.plan.directives ++ [fetch]⟩ }

private def withDmPreviews (step : Step AppEffects Model Msg Unit) : Step AppEffects Model Msg Unit :=
  let model := step.state
  if model.dmPreviewChanges.isSome then step else
  let missing := model.recentDms.filterMap fun d =>
    if d.maxMessageId == 0 || model.messages.any (·.id == d.maxMessageId) then none
    else some d.maxMessageId
  if missing.isEmpty then step
  else previewBatch { step with state := { model with dmPreviewChanges := some #[] } } missing.toList

private def loadThreadDirective (tp : ThreadPanelState)
    (anchor : String := "newest") (numBefore : Nat := 200) (includeAnchor : Bool := true) (prepend : Bool := false) :
    Directive AppEffects Msg :=
  let narrow := Api.narrowJson (.topic tp.streamId tp.topic none)
  runTask "load-thread" ((fetchHistory narrow anchor numBefore 0 includeAnchor).bind
    fun r => .pure (.threadLoaded tp.panelId tp.historyRequestGen prepend r))

private def loadThreadRootDirective (tp : ThreadPanelState) : Directive AppEffects Msg :=
  let narrow := Api.narrowJson (.topic tp.streamId tp.topic none)
  runTask "load-thread-root" ((Api.fetchMessages narrow "oldest" 0 1 true).bind
    fun r => .pure (.threadRootLoaded tp.panelId tp.historyRequestGen r))

private def initialHistory (model : Model) : List (Directive AppEffects Msg) :=
  initialFeed model ++ model.threadPanel.toList.map (fun tp => loadThreadDirective tp)

private def isPausedByThread (model : Model) (m : LipWeb.Message) : Bool :=
  model.threadPanel.any fun tp => tp.markReadPaused &&
    State.conversation model m == some (.topic tp.streamId (model.topicKey tp.topic))

-- The runtime replaces a task with the same key. Only identical batches
-- can safely replace one another. Return the IDs so the other view can defer.
private def markReadDirective (model : Model) (name : String) (msgs : Array LipWeb.Message) :
    Array Nat × List (Directive AppEffects Msg) :=
  let eligible := msgs.filter fun m => State.isUnreadFor model m && !State.isReadSuppressed model m.id
  let ids := Util.sortDedupNat (eligible.map (·.id))
  if ids.isEmpty || model.csrfToken.isEmpty then (#[], []) else
  let key := name ++ ":" ++ String.intercalate "," (ids.toList.map toString)
  (ids, [runTask key ((Api.updateMessageFlags model.csrfToken ids "read" "add").bind
    fun r => .pure (.apiDone none r))])

private def markRouteReadDirective (model : Model) (msgs : Array LipWeb.Message) :
    Array Nat × List (Directive AppEffects Msg) :=
  let eligible (m : LipWeb.Message) := match model.route with
    | .channel .. => model.isEmptyTopic m.subject
    | .topic .. | .dm _ => true
    | _ => false
  markReadDirective model "mark-read" (msgs.filter fun m => eligible m && !isPausedByThread model m)

private def markThreadReadDirective (model : Model) (tp : ThreadPanelState) (msgs : Array LipWeb.Message) :
    Array Nat × List (Directive AppEffects Msg) :=
  if tp.markReadPaused then (#[], []) else markReadDirective model "mark-thread-read" msgs

private def rememberFeedReads (model : Model) (ids : Array Nat) : Model :=
  if model.feedLoading && !ids.isEmpty then
    { model with feedHandledReadIds := Util.sortDedupNat (model.feedHandledReadIds ++ ids) }
  else model

private def rememberThreadReads (tp : ThreadPanelState) (ids : Array Nat) : ThreadPanelState :=
  if (tp.loading || tp.loadingEarlier || tp.loadingRoot) && !ids.isEmpty then
    { tp with handledReadIds := Util.sortDedupNat (tp.handledReadIds ++ ids) }
  else tp

private def finishThreadPage (model : Model) (tp : ThreadPanelState) (page : Array LipWeb.Message) :
    Model × List (Directive AppEffects Msg) :=
  let (ids, reads) := markThreadReadDirective model tp (page.filter (!tp.handledReadIds.contains ·.id))
  -- The initial page and its root lookup share the same outstanding reads.
  let tp := if tp.loadingRoot then rememberThreadReads tp ids else { tp with handledReadIds := #[] }
  (rememberFeedReads { model with threadPanel := some tp } ids, reads)

private def navigateTo (model : Model) (route : ViewRoute) (updateHash : Bool := true)
    (keepNewMessage : Bool := false) : Step AppEffects Model Msg Unit :=
  let railTab := match route with
    | .channel _ _ | .topic _ _ _ | .channels _ => .home
    | .dm _ => .dms
    | .mentions => .mentions
    | .saved => .saved
    | .drafts => .drafts
    | _ => model.railTab
  let next : Model := {
    State.resetFeed model route with
    suppressedReadIds := if route == model.route then model.suppressedReadIds else #[]
    -- Only DMs have a stable conversation across cache reads.
    nearPreview := match route with
      | .near id => ((State.findMessage model id).filter (·.msgType == "private")).bind (State.conversation model)
      | _ => none
    railTab
    mobileShowSidebar := false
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
  let feedDirs := initialFeed next
  let oauthDirs := match route with
    | .settings => [runTask "oauth-status" (Api.fetchOAuthStatus.bind fun r => .pure (.oauthStatusLoaded r))]
    | _ => []
  let step : Step AppEffects Model Msg Unit := { state := next, plan := ⟨hashDir ++ feedDirs ++ oauthDirs⟩ }
  if railTab == .dms then withDmPreviews step else step

private def addNewMessageRecipient (model : Model) (userId : Nat) : Step AppEffects Model Msg Unit :=
  let recips := Util.normalizeDmIds model.selfUserId (model.newMessageRecipients.push userId)
  let next := { model with newMessageRecipients := recips, newMessageInput := replaceText model.newMessageInput "" }
  navigateTo next (.dm recips) true (keepNewMessage := true)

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
  let owner := Conversation.topic streamId (model.topicKey topic)
  let cached := (model.messages.filter fun m => State.conversation model m == some owner)
    |>.qsort (·.id < ·.id)
  let tp : ThreadPanelState := {
    panelId := model.localSeq + 1
    streamId
    topic
    rootMessageId := rootId.or (cached[0]?.map (·.id))
    messages := cached
    panelReturnRev := State.panelRowRevs model cached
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
      loadThreadDirective tp,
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

-- Commit each successful link to the original draft before starting the next
-- file. The cancellation message owns exactly the same outstanding handles.
private def uploadNext (model : Model) (target : ComposerSubmission) (files : List Forms.File) :
    Step AppEffects Model Msg Unit :=
  match files with
  | [] => .stay model
  | file :: _ =>
    let seq := model.localSeq + 1
    let finish := fun result => Msg.uploadDone target result files
    { state := { model with localSeq := seq }
      plan := .single (.start ⟨s!"upload-{seq}"⟩ {
        task := finish <$> Api.uploadSingleFile model.csrfToken file seq
        cancelled := some (finish (.error (.message "Upload cancelled"))) }) }

-- Both input and change observe the same selection and retain the same handles.
private def startUploads (model : Model) (target : ComposerSubmission) (files : List Forms.File) :
    Step AppEffects Model Msg Unit :=
  let fresh := files.filter fun f => !f.handle.any model.uploading.contains
  uploadNext { model with uploading := fresh.filterMap (·.handle) ++ model.uploading } target fresh

private def releaseDirective (seq : Nat) (files : List Forms.File) : Directive AppEffects Msg :=
  runTask s!"release-files-{seq}" (taskUnit (Api.releaseFiles files))

private def uploadResult (model : Model) (target : ComposerSubmission) (result : Except ApiFailure String) :
    Model :=
  if let some tp := model.threadPanel.filter fun tp =>
      target.panelId == some tp.panelId && (threadSubmission tp).route == target.route then
    let tp := match result with
      | .ok md => { tp with composer := appendText tp.composer md "\n" }
      | .error err => { tp with error := Api.failureText err }
    { model with threadPanel := some tp }
  else match result with
    | .ok md => model.setComposerAt target.route (appendText (model.composerAt target.route) md "\n")
    | .error err =>
      if target.panelId.isNone && model.composerRoute == target.route then
        { model with composerError := Api.failureText err }
      else { model with statusBanner := some (Api.failureText err) }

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
      initialHistory next
    withDmPreviews { state := next, plan := ⟨dirs⟩ }

  | .reRegisterDone (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | _ =>
      { state := { model with statusBanner := some (Api.failureText err) }
        plan := .single (runTask "poll-retry" ((Api.sleepMs 3000).bind fun _ => .pure .pollRetryTick)) }

  | .reRegisterDone (.ok data) =>
    let next := { State.installRegistration model data with pollingActive := true, statusBanner := none }
    withDmPreviews { state := next, plan := ⟨startPollDirective next ++ initialHistory next⟩ }

  | .pollDone (.error err) =>
    match err with
    | .unauthorized => handleFailure model .unauthorized
    | .badEventQueue | .payloadLimit => handleFailure model .badEventQueue
    | .message _ =>
      { state := { model with pollingActive := false }
        plan := .single (runTask "poll-retry" ((Api.sleepMs 2500).bind fun _ => .pure .pollRetryTick)) }

  | .pollDone (.ok events) =>
    let priorIds := Std.HashSet.ofArray model.feedMessageIds
    let next := State.applyEvents model events
    -- applyEvent already reset each history at the move and kept later events in this poll.
    let reloadDirs := match model.threadPanel, next.threadPanel with
      | some old, some tp => if old.historyRequestGen != tp.historyRequestGen then [loadThreadDirective tp] else []
      | _, _ => []
    let reloadFeed := next.historyRequestGen != model.historyRequestGen
    -- History can reveal a destination before the queue transfers its unread.
    let feedArrivals := if reloadFeed then #[] else next.feedMessageIds.filterMap fun id => do
      let added := !priorIds.contains id
      guard (added || model.unreadRev[id]? != next.unreadRev[id]?)
      guard (!model.feedHandledReadIds.contains id)
      let m ← State.findMessage next id
      guard (State.messageMatchesRoute next m && (added || !State.isUnreadFor model m))
      return m
    let (feedReadIds, reads) := markRouteReadDirective next feedArrivals
    let feedDirs := if reloadFeed then initialFeed next else
      let scroll := if next.feedFoundNewest && next.feedMessageIds.any (!priorIds.contains ·) then
          [runTask "scroll-feed" (taskUnit (Api.hostScrollToBottom "#message_feed_container"))]
        else []
      scroll ++ reads
    let (threadReadIds, threadDirs) : Array Nat × List (Directive AppEffects Msg) := match next.threadPanel with
      | some tp =>
        let previous := (model.threadPanel.map ThreadPanelState.messages).getD #[]
        let scroll := if tp.messages.size > previous.size then
            [runTask "scroll-thread" (taskUnit (Api.hostScrollToBottom "#slack-thread-messages"))]
          else []
        let prior := Std.HashSet.ofArray (previous.map LipWeb.Message.id)
        let arrivals := tp.messages.filter fun (m : LipWeb.Message) =>
          let added := !prior.contains m.id
          (added || model.unreadRev[m.id]? != next.unreadRev[m.id]?) &&
            !tp.handledReadIds.contains m.id && next.unreadIds.contains m.id && (added || !State.isUnreadFor model m)
        let (threadReadIds, reads) := markThreadReadDirective next tp (arrivals.filter (!feedReadIds.contains ·.id))
        (threadReadIds, scroll ++ reads)
      | none => (#[], [])
    -- A candidate rejected by the unread ownership check may become eligible on a later poll.
    let handled := feedReadIds ++ threadReadIds
    let next := rememberFeedReads next handled
    let next := { next with threadPanel := next.threadPanel.map (rememberThreadReads · handled) }
    let themeDirs :=
      if next.colorScheme != model.colorScheme then
        [runTask "apply-theme" (taskUnit (Api.hostApplyColorScheme next.colorScheme))]
      else []
    let step : Step AppEffects Model Msg Unit :=
      { state := next, plan := ⟨startPollDirective next ++ feedDirs ++ reloadDirs ++ threadDirs ++ themeDirs⟩ }
    if !next.savedInFlight && !next.pendingStars.isEmpty then savedBatch step else step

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
      match Util.parseHash rawHash model.selfUserId with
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
        withDmPreviews (.stay next)
      else
        let next := { model with railTab := .dms, mobileShowSidebar := false }
        match model.recentDms[0]? with
        | some recent => navigateTo next (.dm recent.userIds) true
        | none =>
          -- Open DM sidebar + New Message if no DMs yet
          .stay { next with newMessageActive := true, newMessageRecipients := #[] }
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

  | .feedLoaded epoch gen route result =>
    if epoch != model.queueEpoch || gen != model.historyRequestGen || route != model.route ||
        !model.feedLoading then .stay model
    else match result with
    | .error err =>
      match err with
      | .unauthorized => handleFailure model .unauthorized
      | _ =>
        let feedError := if model.feedError.isEmpty then Api.failureText err else model.feedError
        .stay { model with
          feedLoad := .idle, nearPreview := none, outsideAnchor := none
          feedChanges := #[], feedHandledReadIds := #[], feedError }
    | .ok resp => Id.run do
      let initial := model.feedLoad == .initial
      let replay := State.reconcileHistory model route resp model.feedChanges
      let omitted := route.anchor?.filter fun id =>
        initial && !resp.foundAnchor && !resp.messages.any (·.id == id)
      let accepted := match omitted with
        | some id => State.recordMissingAnchor replay.cache id resp.snapshotRev
        | none => replay.cache
      if accepted.historyRequestGen != model.historyRequestGen then
        return withFeedReload model (.stay accepted)
      -- A "with" narrow resolves the center afresh on each request. Never
      -- join pages from two different conversations.
      let mut nearConversation := model.nearConversation
      if let .near id := route then
        let center := (State.findMessage accepted id).bind (State.conversation accepted)
        let mismatch := if initial then
            center != ((resp.messages.find? (·.id == id)).bind (State.conversation model))
          else resp.messages.any fun m =>
            nearConversation.isNone || State.conversation model m != nearConversation
        if mismatch then
          let preview := if initial then center else none
          let next := { State.resetFeed model route preview with feedError := model.feedError }
          return { state := next, plan := ⟨initialFeed next⟩ }
        if initial then nearConversation := center
      let lo := resp.messages[0]?.map (·.id)
      let hi := resp.messages.back?.map (·.id)
      let visible := if initial then {} else Std.HashSet.ofArray model.feedMessageIds
      let current : Model := { accepted with
        nearConversation, nearPreview := none, feedLoad := .idle
        feedSnapshotRev := if initial then resp.snapshotRev else model.feedSnapshotRev
        olderSnapshots := if model.feedLoad == .older then
            (model.feedHistoryAnchor.getD 0, resp.snapshotRev) :: model.olderSnapshots else model.olderSnapshots
        newerSnapshots := if model.feedLoad == .newer then
            (model.newestHistoryAnchor.getD 0, resp.snapshotRev) :: model.newerSnapshots else model.newerSnapshots
        outsideAnchor := none, feedChanges := #[], feedHandledReadIds := #[]
        feedHistoryAnchor := if model.feedLoad == FeedLoad.newer then model.feedHistoryAnchor else lo.or model.feedHistoryAnchor
        newestHistoryAnchor := if model.feedLoad == FeedLoad.older then model.newestHistoryAnchor else hi.or model.newestHistoryAnchor
        feedFoundOldest := if model.feedLoad == FeedLoad.newer then model.feedFoundOldest else resp.foundOldest
        feedFoundNewest := if model.feedLoad == FeedLoad.older then model.feedFoundNewest else resp.foundNewest }
      -- Re-evaluate live rows in the range newly covered by this page.
      let prior := if initial then #[] else accepted.feedMessageIds.filter fun id =>
        State.inFeedWindow model id || !State.inFeedWindow current id
      let ids := replay.feedMessages.map (·.id)
      let (current, page) : Model × Array LipWeb.Message := match route with
        | .search _ => ({ current with feedMessageIds := Util.sortDedupNat (prior ++ ids) }, replay.feedMessages)
        | _ =>
          -- Outside the server bounds the page establishes no absence, even
          -- for events older than its snapshot. Recheck the current rows.
          let live := (model.feedChanges.flatMap (State.liveFeedIds current)).filter (!State.inFeedWindow current ·)
          let ids := ids.filter (State.inFeedWindow current) ++ live
          let overlap := current.messages.filter fun (m : LipWeb.Message) =>
            (current.hasLiveStar m.id ||
              (current.messageRev.getD m.id 0 > current.feedRevAt m.id && State.inFeedWindow current m.id)) &&
              State.messageMatchesRoute current m
          State.reconcileFeed { current with feedMessageIds := prior } (Util.sortDedupNat (ids ++ overlap.map LipWeb.Message.id))
      let current := match route, page.back? with
        | .dm _, some latest | .near _, some latest => State.updateRecentDms current latest
        | _, _ => current
      let next := { current with
        feedError := if route.anchor?.any (!current.feedMessageIds.contains ·) then State.unavailableAnchorError else "" }
      let scrollDir := if model.feedLoad != FeedLoad.initial then [] else
        let scroll := match route.anchor? with
          | some id => Api.hostFocus s!"#message_feed_container [data-message-id='{id}']"
          | none => Api.hostScrollToBottom "#message_feed_container"
        [runTask "scroll-feed" (taskUnit scroll)]
      let arrivals := page.filter fun m => !visible.contains m.id && !model.feedHandledReadIds.contains m.id
      let (ids, readDir) := markRouteReadDirective next arrivals
      let next := { next with threadPanel := next.threadPanel.map (rememberThreadReads · ids) }
      return { state := next, plan := ⟨scrollDir ++ readDir⟩ }

  | .loadOlderFeed => paginateFeed model false
  | .loadNewerHistory => paginateFeed model true

  | .dmPreviewsLoaded epoch gen rest result =>
    if epoch != model.queueEpoch || gen != model.previewGen then .stay model
    else match model.dmPreviewChanges with
    | none => .stay model
    | some changes =>
      let next := match result with
        | .ok resp =>
          let messages := resp.messages.filter fun m =>
            m.msgType == "private" && model.recentDms.any (·.maxMessageId == m.id)
          (State.acceptBackgroundHistory model (.dm #[]) { resp with messages } changes).1
        | .error _ => model
      withFeedReload model <| if rest.isEmpty then .stay { next with dmPreviewChanges := none }
        else previewBatch (.stay next) rest

  | .savedMessagesLoaded epoch gen batch result =>
    -- History can satisfy the pending stars before a newer lookup arrives.
    if epoch != model.queueEpoch || gen != model.savedGen || model.route != .saved then .stay model else
    let model := { model with savedInFlight := false }
    let unfinished := batchRemaining batch.toList result
    let next := match result with
      | .ok resp =>
        let messages := resp.messages.filter (fun (m : LipWeb.Message) => batch.contains m.id)
        let model := State.confirmSavedStars model messages resp.snapshotRev
        let next := (State.acceptBackgroundHistory model .saved { resp with messages } model.savedChanges).1
        let omitted := batch.filter fun id => !unfinished.contains id && !messages.any (·.id == id)
        if omitted.isEmpty then next else
        let affected := omitted.filter next.feedMessageIds.contains
        let next := omitted.foldl (fun m id => State.recordGlobalAbsence m id resp.snapshotRev) next
        (State.reconcileFeed next affected).1
      | .error _ => model
    let remaining := next.pendingStars.filter fun req =>
      !batch.contains req.id || unfinished.contains req.id ||
        result.toOption.any (·.snapshotRev < req.requiredRev)
    let progress := result.isOk && batch.any (fun id => !remaining.any (·.id == id))
    let savedBatchLimit :=
      if remaining.isEmpty then messageIdBatchSize
      else if result.isOk && unfinished.isEmpty then model.savedBatchLimit
      else max 1 (min model.savedBatchLimit (batch.size / 2))
    let next := { next with pendingStars := remaining, savedBatchLimit }
    let step := match result with
      | .error err => if remaining.isEmpty then .stay next else handleFailure next err
      | .ok _ => .stay next
    savedBatch step (retry := if progress then #[] else batch)

  | .composerInput input =>
    let editor := Forms.reduce {} model.composer input
    let changed := editingText editor != editingText model.composer
    .stay { model.setComposer editor with composerError := if changed then "" else model.composerError }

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
    | .files (files@(_ :: _)) =>
      startUploads { model with composerFileInput := clearFiles nextFiles, composerError := "" }
        (mainSubmission model) files
    | _ => .stay { model with composerFileInput := nextFiles }

  | .threadFilesInput input =>
    let nextFiles := Forms.reduce {} (model.threadPanel.map (·.fileInput) |>.getD filesEditing) input
    match nextFiles.snapshot.draft, model.threadPanel with
    | .files (files@(_ :: _)), some tp =>
      let tp := { tp with fileInput := clearFiles nextFiles, error := "" }
      startUploads { model with threadPanel := some tp } (threadSubmission tp) files
    | .files (files@(_ :: _)), none =>
      let seq := model.localSeq + 1
      let fresh := files.filter fun f => !f.handle.any model.uploading.contains
      { state := { model with localSeq := seq }, plan := .single (releaseDirective seq fresh) }
    | _, _ => .stay { model with threadPanel := model.threadPanel.map fun tp => { tp with fileInput := nextFiles } }

  | .uploadDone target result files =>
    let seq := model.localSeq + 1
    let (release, remaining) := if result.isOk then (files.take 1, files.drop 1) else (files, [])
    let handles := release.filterMap (·.handle)
    let uploading := model.uploading.filter (!handles.contains ·)
    let model := uploadResult { model with localSeq := seq, uploading } target result
    let next := uploadNext model target remaining
    { next with plan := .single (releaseDirective seq release) ++ next.plan }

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
    | some (State.NewMsgSuggestion.user u) => addNewMessageRecipient model u.id
    | none => .stay model

  | .pickNewMessageChannel streamId =>
    let cleared := { model with newMessageActive := false, newMessageRecipients := #[], newMessageInput := replaceText model.newMessageInput "" }
    navigateTo cleared (.channel streamId none) true

  | .addNewMessageRecipient userId => addNewMessageRecipient model userId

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
        if !model.isEmptyTopic m.subject then
          openThreadPanel model sid m.subject (some m.id)
        else
          -- General chat message: fetch existing topics, generate unique topic, PATCH message, open thread!
          { state := { model with openActionMenu := none }
            plan := .single (runTask "thread-topics" ((Api.fetchChannelTopics sid).bind
              fun r => .pure (.channelTopicsForThread msgId sid r))) }

  | .channelTopicsForThread _ _ (.error err) => handleFailure model err

  | .channelTopicsForThread msgId streamId (.ok existing) =>
    match State.findMessage model msgId with
    | none => .stay model
    | some m =>
      if m.streamId != some streamId then .stay model
      else if !model.isEmptyTopic m.subject then openThreadPanel model streamId m.subject (some msgId)
      else
        let newTopic := Util.generateThreadTopic m.content m.senderFullName existing model.emptyTopicDisplayName
        { state := model
          plan := .single (runTask "start-thread-move"
            ((Api.moveMessage model.csrfToken msgId none newTopic "change_one").bind
              fun r => .pure (.threadStarted model.queueEpoch streamId newTopic msgId r))) }

  | .threadStarted epoch fallbackStreamId topic msgId (.ok (rev, ackStreamId)) => Id.run do
    if epoch != model.queueEpoch then return .stay model
    let canOpen := ackStreamId.filter fun sid => State.canOpenThreadAt model msgId sid topic rev
    let before := model
    let model := State.startThread model msgId fallbackStreamId topic rev ackStreamId
    let target := match State.findMessage model msgId with
      | some root =>
        if root.msgType != "stream" || model.isEmptyTopic root.subject then none
        else root.streamId.map (·, root.subject)
      | none => canOpen.map (·, topic)
    let some (sid, topic) := target | return withFeedReload before (.stay model)
    -- Either the PATCH or the move event can arrive first. The first one
    -- that changes the centered conversation owns its reload.
    let destination := some (Conversation.topic sid (model.topicKey topic))
    let opened := openThreadPanel model sid topic (some msgId)
    if model.route != .near msgId || State.nearConversation model msgId == destination then return opened
    let next := State.resetFeed opened.state model.route destination
    return { opened with state := next, plan := ⟨opened.plan.directives ++ initialFeed next⟩ }

  | .threadStarted epoch _ _ _ (.error err) =>
    if epoch == model.queueEpoch then handleFailure model err else .stay model

  | .openThread streamId topic rootId =>
    openThreadPanel model streamId topic rootId

  | .closeThread =>
    .stay { model with threadPanel := none, openActionMenu := none }

  | .threadLoaded panelId gen prepend result =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if tp.panelId != panelId || tp.historyRequestGen != gen ||
          !(if prepend then tp.loadingEarlier else tp.loading) then .stay model
      else match result with
      | .error err =>
        .stay { model with threadPanel := some { tp with
          loading := false, loadingEarlier := false, historyChanges := #[], handledReadIds := #[], error := Api.failureText err } }
      | .ok resp =>
        let (accepted, tp, page) := State.acceptThreadHistory model tp resp
          (complete := !prepend && resp.foundOldest && resp.foundNewest)
        let nextTp : ThreadPanelState := {
          tp with
          loading := false
          loadingEarlier := false
          loadingRoot := !prepend && !resp.foundOldest
          emptyAtRev := if !prepend && resp.messages.isEmpty && tp.messages.isEmpty then some resp.snapshotRev else none
          historyAnchor := (resp.messages[0]?.map (·.id)).or tp.historyAnchor
          foundOldest := resp.foundOldest
          error := ""
        }
        let (next, readDirs) := finishThreadPage accepted nextTp page
        let rootDirs := if nextTp.loadingRoot then [loadThreadRootDirective nextTp] else []
        let scrollDirs := if !prepend then [runTask "scroll-thread" (taskUnit (Api.hostScrollToBottom "#slack-thread-messages"))] else []
        withFeedReload model { state := next, plan := ⟨readDirs ++ rootDirs ++ scrollDirs⟩ }

  | .threadRootLoaded panelId gen result =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if !tp.loadingRoot || tp.panelId != panelId || tp.historyRequestGen != gen then .stay model
      else match result with
      | .error _ => .stay { model with threadPanel := some { tp with
          loadingRoot := false, historyChanges := #[], handledReadIds := #[] } }
      | .ok resp =>
        let complete := resp.foundOldest && resp.foundNewest
        let (accepted, tp, page) := State.acceptThreadHistory model tp resp (complete := complete)
        let tp := { tp with
          loadingRoot := false
          foundOldest := tp.foundOldest || complete
          emptyAtRev := if complete && resp.messages.isEmpty && tp.messages.isEmpty then some resp.snapshotRev else tp.emptyAtRev }
        let (next, readDirs) := finishThreadPage accepted tp (if complete then page else #[])
        withFeedReload model { state := next, plan := ⟨readDirs⟩ }

  | .loadEarlierThread =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      if tp.loading || tp.loadingRoot || tp.loadingEarlier || tp.foundOldest then .stay model
      else
        let tp := { tp with historyRequestGen := tp.historyRequestGen + 1 }
        match tp.historyAnchor with
        | none =>
          { state := { model with threadPanel := some { tp with
              loading := true, prunedMovedIds := #[], panelLeftRev := {}
              panelReturnRev := State.panelRowRevs model tp.messages
              emptyAtRev := none, pendingRenameHops := #[] } }
            plan := .single (loadThreadDirective tp) }
        | some id =>
          { state := { model with threadPanel := some { tp with loadingEarlier := true } }
            plan := .single (loadThreadDirective tp (toString id) 200 false true) }

  | .threadComposerInput input =>
    match model.threadPanel with
    | none => .stay model
    | some tp =>
      let composer := Forms.reduce {} tp.composer input
      let error := if editingText composer == editingText tp.composer then tp.error else ""
      .stay { model with threadPanel := some { tp with composer, error } }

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
    let model := State.suppressReads model ids
    let nextTp := model.threadPanel.map fun tp =>
      let owner := Conversation.topic tp.streamId (model.topicKey tp.topic)
      let sameRoute := match model.route with
        | .topic sid topic _ => owner == .topic sid (model.topicKey topic)
        | _ => false
      if inThread || sameRoute || ids.any (fun id => tp.messages.any (·.id == id) ||
          (State.findMessage model id).bind (State.conversation model) == some owner) then
        { tp with markReadPaused := true }
      else tp
    { state := { model with openActionMenu := none, threadPanel := nextTp }
      plan := .single (runTask "mark-unread"
        ((Api.updateMessageFlags model.csrfToken ids "read" "remove").bind
          fun r => .pure (.apiDone (some "Marked as unread.") r))) }

  | .copyMessageLink msgId =>
    let link := match State.findMessage model msgId with
      | some m =>
        match m.streamId with
        | some sid =>
          let route := if model.isEmptyTopic m.subject then ViewRoute.channel sid (some msgId)
            else .topic sid m.subject (some msgId)
          Util.routeHash route model.channels
        | none => Util.routeHash (.near msgId) model.channels
      | none => Util.routeHash (.near msgId) model.channels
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
            fun r => .pure (.apiDone (some "Message moved.") (r.map fun _ => ())))) }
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
        if draft.draftType != "stream" then .dm (Util.normalizeDmIds model.selfUserId draft.to)
        else if model.isEmptyTopic draft.topic then .channel id else .topic id draft.topic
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
