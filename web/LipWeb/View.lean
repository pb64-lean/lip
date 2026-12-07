import Forms.Controls
import Html.Model
import LipWeb.Model
import LipWeb.Msg
import LipWeb.State
import LipWeb.Util

namespace LipWeb.View

open Web Html

private def attr (k v : String) : Attribute := .text ⟨none, k⟩ (some v)
private def cls (v : String) : Attribute := attr "class" v
private def idAttr (v : String) : Attribute := attr "id" v
private def boolAttr (k : String) (b : Bool) : Attribute := .boolean ⟨none, k⟩ b

private def onClick (m : Msg) : EventBinding Msg :=
  { eventType := .click, handle := fun _ => some m }

private def onClickStop (m : Msg) : EventBinding Msg :=
  { eventType := .click, policy := { propagation := .stop }, handle := fun _ => some m }

private def el (tag : String) (attrs : List Attribute := []) (events : List (EventBinding Msg) := [])
    (children : List (Html Msg) := []) : Html Msg :=
  .element ⟨.html, tag⟩ attrs [] events children

private def div (className : String) (children : List (Html Msg))
    (extraAttrs : List Attribute := []) (events : List (EventBinding Msg) := []) : Html Msg :=
  el "div" (cls className :: extraAttrs) events children

private def span (className : String) (text : String) (extraAttrs : List Attribute := []) : Html Msg :=
  el "span" (cls className :: extraAttrs) [] [.text text]

private def btn (className : String) (m : Msg) (children : List (Html Msg))
    (extraAttrs : List Attribute := []) (stopProp : Bool := false) : Html Msg :=
  let ev := if stopProp then onClickStop m else onClick m
  el "button" (attr "type" "button" :: cls className :: extraAttrs) [ev] children

private def svgIcon (viewBox : String) (paths : List String) (size : Nat := 18) : Html Msg :=
  let pathNodes := paths.map fun d =>
    .element ⟨.svg, "path"⟩ [attr "d" d] [] [] []
  .element ⟨.svg, "svg"⟩
    [attr "viewBox" viewBox, attr "width" (toString size), attr "height" (toString size),
     attr "fill" "none", attr "stroke" "currentColor", attr "stroke-width" "2",
     attr "stroke-linecap" "round", attr "stroke-linejoin" "round", attr "aria-hidden" "true"]
    [] [] pathNodes

private def iconHome : Html Msg :=
  svgIcon "0 0 24 24" ["M3 10.5L12 3l9 7.5", "M5 9.5V20a1 1 0 0 0 1 1h12a1 1 0 0 0 1-1V9.5"] 19
private def iconDm : Html Msg :=
  svgIcon "0 0 24 24" ["M21 15a2 2 0 0 1-2 2H7l-4 4V5a2 2 0 0 1 2-2h14a2 2 0 0 1 2 2z"] 19
private def iconAt : Html Msg :=
  svgIcon "0 0 24 24" ["M16 12a4 4 0 1 1-8 0 4 4 0 0 1 8 0z", "M16 12v1.5a2.5 2.5 0 0 0 5 0V12a9 9 0 1 0-4.5 7.8"] 19
private def iconStar : Html Msg :=
  svgIcon "0 0 24 24" ["M12 2l3.1 6.3 6.9 1-5 4.9 1.2 6.8L12 17.8 5.8 21 7 14.2 2 9.3l6.9-1z"] 18
private def iconDrafts : Html Msg :=
  svgIcon "0 0 24 24" ["M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z", "M14 2v6h6", "M8 13h8", "M8 17h5"] 18
private def iconSearch : Html Msg :=
  svgIcon "0 0 24 24" ["M11 19a8 8 0 1 0 0-16 8 8 0 0 0 0 16z", "M21 21l-4.3-4.3"] 15
private def iconHelp : Html Msg :=
  svgIcon "0 0 24 24" ["M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20z", "M9.1 9a3 3 0 0 1 5.8 1c0 2-3 3-3 3", "M12 17h.01"] 17
private def iconGear : Html Msg :=
  svgIcon "0 0 24 24" ["M12 15a3 3 0 1 0 0-6 3 3 0 0 0 0 6z", "M19.4 15a1.65 1.65 0 0 0 .33 1.82l.06.06a2 2 0 1 1-2.83 2.83l-.06-.06a1.65 1.65 0 0 0-1.82-.33 1.65 1.65 0 0 0-1 1.51V21a2 2 0 1 1-4 0v-.09A1.65 1.65 0 0 0 9 19.4a1.65 1.65 0 0 0-1.82.33l-.06.06a2 2 0 1 1-2.83-2.83l.06-.06a1.65 1.65 0 0 0 .33-1.82 1.65 1.65 0 0 0-1.51-1H3a2 2 0 1 1 0-4h.09A1.65 1.65 0 0 0 4.6 9a1.65 1.65 0 0 0-.33-1.82l-.06-.06a2 2 0 1 1 2.83-2.83l.06.06a1.65 1.65 0 0 0 1.82.33H9a1.65 1.65 0 0 0 1-1.51V3a2 2 0 1 1 4 0v.09a1.65 1.65 0 0 0 1 1.51 1.65 1.65 0 0 0 1.82-.33l.06-.06a2 2 0 1 1 2.83 2.83l-.06.06a1.65 1.65 0 0 0-.33 1.82V9a1.65 1.65 0 0 0 1.51 1H21a2 2 0 1 1 0 4h-.09a1.65 1.65 0 0 0-1.51 1z"] 17
private def iconCompose : Html Msg :=
  svgIcon "0 0 24 24" ["M12 20h9", "M16.5 3.5a2.1 2.1 0 0 1 3 3L7 19l-4 1 1-4Z"] 17
private def iconUsers : Html Msg :=
  svgIcon "0 0 24 24" ["M17 21v-2a4 4 0 0 0-4-4H5a4 4 0 0 0-4 4v2", "M9 11a4 4 0 1 0 0-8 4 4 0 0 0 0 8z", "M23 21v-2a4 4 0 0 0-3-3.87", "M16 3.13a4 4 0 0 1 0 7.75"] 15
private def iconBell : Html Msg :=
  svgIcon "0 0 24 24" ["M18 8A6 6 0 0 0 6 8c0 7-3 9-3 9h18s-3-2-3-9", "M13.73 21a2 2 0 0 1-3.46 0"] 15
private def iconThread : Html Msg :=
  svgIcon "0 0 24 24" ["M21 11.5a8.4 8.4 0 0 1-.9 3.8 8.5 8.5 0 0 1-7.6 4.7 8.4 8.4 0 0 1-3.8-.9L3 21l1.9-5.7a8.4 8.4 0 0 1-.9-3.8 8.5 8.5 0 0 1 4.7-7.6 8.4 8.4 0 0 1 3.8-.9h.5a8.5 8.5 0 0 1 8 8v.5z"] 15
private def iconMore : Html Msg :=
  svgIcon "0 0 24 24" ["M12 12h.01", "M19 12h.01", "M5 12h.01"] 16
private def iconSend : Html Msg :=
  svgIcon "0 0 24 24" ["M22 2L11 13", "M22 2l-7 20-4-9-9-4 20-7z"] 15
private def iconClock : Html Msg :=
  svgIcon "0 0 24 24" ["M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20z", "M12 6v6l4 2"] 15
private def iconBack : Html Msg :=
  svgIcon "0 0 24 24" ["M15 18l-6-6 6-6"] 20
private def iconLink : Html Msg :=
  svgIcon "0 0 24 24" ["M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71", "M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"] 15
private def iconSmile : Html Msg :=
  svgIcon "0 0 24 24" ["M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20z", "M8 14s1.5 2 4 2 4-2 4-2", "M9 9h.01", "M15 9h.01"] 15
private def iconLock : Html Msg :=
  svgIcon "0 0 24 24" ["M19 11H5a2 2 0 0 0-2 2v7a2 2 0 0 0 2 2h14a2 2 0 0 0 2-2v-7a2 2 0 0 0-2-2z", "M7 11V7a5 5 0 0 1 10 0v4"] 13

private def avatarEl (userId : Nat) (fullName : String) (sizeCls : String := "") : Html Msg :=
  let bg := Util.avatarColor userId
  let initials := Util.userInitials fullName
  let classes := if sizeCls.isEmpty then "nyc-avatar" else s!"nyc-avatar {sizeCls}"
  el "span" [cls classes, attr "style" s!"background:{bg}", attr "aria-hidden" "true"] [] [.text initials]

private def rawContent (identity htmlStr : String) (className : String := "nyc-msg-raw") : Html Msg :=
  .raw {
    identity
    host := ⟨.html, "div"⟩
    attributes := [cls className]
    source := .deliberatelyTrusted htmlStr
    server := .render
  }

-- Top Frame Bar
private def viewTopbar (model : Model) : Html Msg :=
  let hasSearch := !(Util.trimStr (editingText model.searchInput)).isEmpty
  el "header" [cls "nyc-topbar"] [] [
    Forms.form {
      identity := "global-search-form"
      mode := .intercept
      handle := fun inp => match inp with | .submit _ => some .submitSearch | _ => none
    } [cls "nyc-search-form"] [
      div "nyc-search-box" [
        el "span" [cls "nyc-search-icon"] [] [iconSearch],
        Forms.textInput {
          identity := "global-search"
          state := model.searchInput
          handle := some ∘ .searchInput
        } [idAttr "global-search", cls "nyc-search-input", attr "type" "search",
           attr "placeholder" s!"Search {model.realmName}…", attr "aria-label" "Search messages"],
        if hasSearch then
          btn "nyc-search-clear" .clearSearch [.text "×"] [attr "aria-label" "Clear search"]
        else .fragment []
      ]
    ],
    div "nyc-topbar-actions" [
      btn "nyc-topbar-btn" .openHelpModal [iconHelp] [attr "title" "Keyboard shortcuts & help", attr "aria-label" "Help"],
      btn "nyc-topbar-btn" .toggleGearMenu [iconGear] [idAttr "gear-menu-btn", attr "title" "Menu", attr "aria-label" "Menu"] true,
      if model.gearMenuOpen then
        div "nyc-popover-menu nyc-popover-right" [
          btn "nyc-popover-item" (.navigate (.channels "available")) [.text "Browse channels"] [] true,
          btn "nyc-popover-item" .openCreateChannelModal [.text "Create a channel"] [] true,
          btn "nyc-popover-item" (.navigate .settings) [.text "Personal settings"] [] true,
          div "nyc-popover-sep" [],
          btn "nyc-popover-item" (.setColorScheme (if model.colorScheme == 2 then 3 else 2))
            [.text (if model.colorScheme == 2 then "Switch to Light theme" else "Switch to Dark theme")] [] true,
          btn "nyc-popover-item" .openHelpModal [.text "Keyboard shortcuts"] [] true
        ]
      else .fragment []
    ]
  ]

-- Far-Left Navigation Rail (#slack-rail)
private def railItem (active : Bool) (viewKey label : String) (icon : Html Msg) (msg : Msg)
    (badge : Nat := 0) (extraCls : String := "") : Html Msg :=
  let classes := "slack-rail-item" ++ (if active then " is-active" else "") ++
    (if extraCls.isEmpty then "" else " " ++ extraCls)
  btn classes msg [
    el "span" [cls "slack-rail-icon"] [] [icon],
    span "slack-rail-label" label,
    if badge > 0 then span "slack-rail-badge" (toString badge) else .fragment []
  ] [attr "data-rail-view" viewKey, attr "aria-label" label]

private def viewRail (model : Model) : Html Msg :=
  let dmUnreads := State.totalDmUnreads model
  let mentionUnreads := State.totalMentionUnreads model
  el "nav" [idAttr "slack-rail", cls "slack-rail", attr "aria-label" "Primary navigation"] [] [
    btn "slack-rail-brand" (.selectRail .home) [
      el "img" [attr "src" "/static/images/nyc-lean/apple.png", attr "alt" model.realmName] [] []
    ] [attr "title" model.realmName],
    div "slack-rail-nav" [
      railItem (model.railTab == .home) "home" "Home" iconHome (.selectRail .home),
      railItem (model.railTab == .dms) "dms" "DMs" iconDm (.selectRail .dms) dmUnreads,
      railItem (model.railTab == .mentions) "mentions" "Mentions" iconAt (.selectRail .mentions) mentionUnreads,
      railItem (model.railTab == .saved) "saved" "Saved" iconStar (.selectRail .saved) 0 "slack-rail-desktop-only",
      railItem (model.railTab == .drafts) "drafts" "Drafts" iconDrafts (.selectRail .drafts) model.drafts.size "slack-rail-desktop-only",
      railItem model.mobileSearchOpen "search" "Search" iconSearch .toggleMobileSearch 0 "slack-rail-mobile-search"
    ],
    div "slack-rail-bottom" [
      btn "slack-rail-avatar-btn" .togglePersonalMenu [
        avatarEl model.selfUserId model.selfFullName
      ] [idAttr "personal-menu", attr "title" model.selfFullName, attr "aria-label" "Personal menu"] true,
      if model.personalMenuOpen then
        div "nyc-popover-menu nyc-popover-up" [
          div "nyc-card-title" [.text model.selfFullName] [attr "style" "padding:6px 10px 2px"],
          div "nyc-card-meta" [.text model.selfEmail] [attr "style" "padding:0 10px 6px"],
          div "nyc-popover-sep" [],
          btn "nyc-popover-item" (.navigate .settings) [.text "Settings & Theme"] [] true,
          btn "nyc-popover-item" (.setColorScheme (if model.colorScheme == 2 then 3 else 2))
            [.text (if model.colorScheme == 2 then "Light theme" else "Dark theme")] [] true,
          div "nyc-popover-sep" [],
          btn "nyc-popover-item is-danger" .signOut [.text "Sign out"] [idAttr "sign-out-btn"] true
        ]
      else .fragment []
    ]
  ]

-- Left Sidebar (Channels + DMs OR Dedicated DM List View)
private def viewDmSidebarList (model : Model) : Html Msg :=
  let filter := Util.trimStr (editingText model.dmFilter)
  let items := model.recentDms.filter fun d =>
    filter.isEmpty || Util.containsCI (State.dmLabel model d.userIds) filter
  let activeKey := match model.route with | .dm ids => some (Util.dmKey ids) | _ => none
  div "nyc-sidebar-scroll" [
    if items.isEmpty then
      div "slack-dm-empty" [.text (if filter.isEmpty then "No direct messages yet. Click the compose button to start one." else "No matching conversations.")]
    else
      .keyed "dm-sidebar-list" (items.toList.map fun d =>
        let key := Util.dmKey d.userIds
        let isActive := activeKey == some key
        let unread := State.dmUnreadCount model d.userIds
        let label := State.dmLabel model d.userIds
        let preview? := State.dmPreviewMessage model d.userIds
        let previewStr := preview?.map (State.dmPreviewText model) |>.getD "Open conversation"
        let timeStr := preview?.map (fun m => Util.formatRelativeDmTime m.timestamp model.serverTimestamp) |>.getD ""
        let classes := "slack-dm-row" ++ (if isActive then " is-active" else "") ++ (if unread > 0 then " is-unread" else "")
        let avatars :=
          if d.userIds.size >= 2 then
            let u1 := d.userIds[0]!
            let u2 := d.userIds[1]!
            div "slack-dm-avatars slack-dm-avatars-group" [
              avatarEl u1 (State.userName model u1),
              avatarEl u2 (State.userName model u2) "nyc-avatar-second"
            ]
          else
            let u1 := d.userIds[0]?.getD model.selfUserId
            div "slack-dm-avatars" [avatarEl u1 (State.userName model u1)]
        (key, btn classes (.navigate (.dm d.userIds)) [
          avatars,
          div "slack-dm-text" [
            div "slack-dm-heading" [
              span "slack-dm-name" label,
              if !timeStr.isEmpty then span "slack-dm-time" timeStr else .fragment []
            ],
            div "slack-dm-preview-line" [
              span "slack-dm-preview" previewStr,
              if unread > 0 then span "nyc-unread-pill" (toString unread) else .fragment []
            ]
          ]
        ] [attr "data-dm-key" key]))
  ] [idAttr "slack-dm-list"]

private def viewHomeSidebarList (model : Model) : Html Msg :=
  let filter := Util.trimStr (editingText model.sidebarFilter)
  let subs := (State.subscribedChannels model).filter fun c =>
    filter.isEmpty || Util.containsCI c.name filter
  let activeStreamId := match model.route with
    | .channel sid _ | .topic sid _ _ => some sid
    | _ => none
  let activeDmKey := match model.route with | .dm ids => some (Util.dmKey ids) | _ => none
  let dms := (model.recentDms.filter fun d =>
    filter.isEmpty || Util.containsCI (State.dmLabel model d.userIds) filter).extract 0 12
  div "nyc-sidebar-scroll" [
    div "nyc-sidebar-section-label" [.text "Channels"],
    .keyed "sidebar-channels" (subs.toList.map fun ch =>
      let isActive := activeStreamId == some ch.id
      let unread := State.channelUnreadCount model ch.id
      let classes := "nyc-sidebar-row" ++
        (if isActive then " is-active" else "") ++
        (if unread > 0 then " is-unread" else "") ++
        (if ch.isMuted then " is-muted" else "")
      (toString ch.id, btn classes (.navigate (.channel ch.id none)) [
        if ch.isPrivate then el "span" [cls "nyc-sidebar-hash"] [] [iconLock] else span "nyc-sidebar-hash" "#",
        span "nyc-sidebar-row-name" ch.name,
        if unread > 0 then span "nyc-unread-pill" (toString unread) else .fragment []
      ] [attr "data-channel-id" (toString ch.id)])),
    btn "nyc-add-channels-btn" (.navigate (.channels "available")) [
      span "nyc-add-plus" "+",
      .text "Add channels"
    ] [idAttr "add-channels-btn"],
    div "nyc-sidebar-section-label" [.text "Direct messages"],
    .keyed "sidebar-dms" (dms.toList.map fun d =>
      let key := Util.dmKey d.userIds
      let isActive := activeDmKey == some key
      let unread := State.dmUnreadCount model d.userIds
      let classes := "nyc-sidebar-row" ++ (if isActive then " is-active" else "") ++ (if unread > 0 then " is-unread" else "")
      let firstUid := d.userIds[0]?.getD model.selfUserId
      (key, btn classes (.navigate (.dm d.userIds)) [
        avatarEl firstUid (State.userName model firstUid) "nyc-avatar-xs",
        span "nyc-sidebar-row-name" (State.dmLabel model d.userIds),
        if unread > 0 then span "nyc-unread-pill" (toString unread) else .fragment []
      ])),
    btn "nyc-add-channels-btn" .openNewMessage [
      span "nyc-add-plus" "+",
      .text "New direct message"
    ]
  ]

private def viewLeftSidebar (model : Model) : Html Msg :=
  let inDms := model.railTab == .dms
  el "aside" [idAttr "left-sidebar", cls "nyc-sidebar", attr "aria-label" "Conversations"] [] [
    div "nyc-sidebar-header" [
      el "img" [cls "nyc-brand-mobile-logo", attr "src" "/static/images/nyc-lean/apple.png", attr "alt" ""] [] [],
      span "nyc-brand-name" (if inDms then "Direct messages" else model.realmName),
      btn ("slack-new-message-button" ++ if model.newMessageActive then " is-active" else "")
        .openNewMessage [iconCompose]
        [idAttr "new-message-btn", attr "title" "New message", attr "aria-label" "New message"]
    ],
    div "nyc-sidebar-filter" [
      if inDms then
        Forms.textInput {
          identity := "dm-filter"
          state := model.dmFilter
          handle := some ∘ .dmFilterInput
        } [idAttr "dm-filter-input", attr "type" "search", attr "placeholder" "Find a DM…", attr "aria-label" "Find a DM"]
      else
        Forms.textInput {
          identity := "sidebar-filter"
          state := model.sidebarFilter
          handle := some ∘ .sidebarFilterInput
        } [idAttr "sidebar-filter-input", attr "type" "search", attr "placeholder" "Find a conversation…", attr "aria-label" "Find a conversation"]
    ],
    if inDms then viewDmSidebarList model else viewHomeSidebarList model
  ]

-- Message Row (shared between Main Feed and Thread Panel)
private def viewMessageRow (model : Model) (msg : Message) (showSender : Bool) (inThread : Bool)
    (summary? : Option ThreadSummary) (isOpenThreadRoot : Bool) : Html Msg :=
  let reactions := Util.groupReactions msg.reactions model.selfUserId
  let starred := State.isMessageStarred model msg.id
  let isMenuOpen := model.openActionMenu == some { messageId := msg.id, inThread }
  let isEditing :=
    if inThread then (model.threadPanel.bind (·.editingMessageId)) == some msg.id
    else model.mainEditMessageId == some msg.id
  let editDraft :=
    if inThread then (model.threadPanel.map (·.editDraft)).getD (textEditing "")
    else model.mainEditDraft
  let editReadOnly :=
    if inThread then (model.threadPanel.map (·.editReadOnly)).getD false
    else model.mainEditReadOnly
  let canEdit := msg.senderId == model.selfUserId
  let canDelete := msg.senderId == model.selfUserId || model.selfIsAdmin
  let isEdited := msg.lastEditTimestamp.isSome
  let htmlBody := match model.route with
    | .search _ => msg.matchContent.getD msg.content
    | _ => msg.content
  let rowClasses := "nyc-message-row" ++
    (if showSender then " has-sender" else "") ++
    (if isOpenThreadRoot then " slack-open-thread-root" else "") ++
    (if isMenuOpen then " has-open-menu" else "")
  let scopePrefix := if inThread then "thread" else "feed"
  div rowClasses [
    -- Avatar / hover timestamp gutter
    div "nyc-msg-avatar-col" [
      if showSender then avatarEl msg.senderId msg.senderFullName
      else span "nyc-msg-hover-time" (Util.formatTime msg.timestamp)
    ],
    -- Sender header
    if showSender then
      div "nyc-msg-header" [
        span "nyc-msg-sender" msg.senderFullName,
        span "nyc-msg-time" (Util.formatTime msg.timestamp),
        if starred then span "nyc-msg-star-badge" "★" [attr "title" "Starred"] else .fragment []
      ]
    else .fragment [],
    -- Body or inline editor
    if isEditing then
      div "nyc-inline-edit" [
        Forms.textArea {
          identity := s!"{scopePrefix}-edit-{msg.id}"
          state := editDraft
          handle := some ∘ (if inThread then .threadEditInput else .mainEditInput)
        } [idAttr s!"{scopePrefix}-edit-input", boolAttr "readonly" editReadOnly],
        div "nyc-inline-edit-actions" [
          btn "nyc-btn-subtle" (.cancelEditMessage inThread) [.text (if editReadOnly then "Close" else "Cancel")],
          if !editReadOnly then
            btn "nyc-btn-primary" (.saveEditMessage inThread) [.text "Save changes"] [idAttr s!"{scopePrefix}-edit-save"]
          else .fragment []
        ]
      ]
    else
      div ("nyc-msg-body" ++ if isEdited then " is-edited" else "") [
        rawContent s!"{scopePrefix}-msg-{msg.id}" htmlBody
      ],
    -- Reactions
    if !reactions.isEmpty then
      div "nyc-reactions" [
        .keyed s!"{scopePrefix}-rx-{msg.id}" (reactions.toList.map fun g =>
          let key := s!"{g.emojiCode}:{g.reactionType}"
          let who := String.intercalate ", " (g.userIds.toList.map (State.userName model))
          let glyph := Util.emojiGlyph g.emojiName g.emojiCode
          (key, btn ("nyc-reaction-pill" ++ if g.reacted then " is-reacted" else "")
            (.toggleReaction msg.id g.emojiName g.emojiCode g.reactionType)
            [.text glyph, span "nyc-reaction-count" (toString g.userIds.size)]
            [attr "title" s!":{g.emojiName}: — {who}"]))
      ]
    else .fragment [],
    -- Thread summary (in collapsed channel feed)
    match summary? with
    | none => .fragment []
    | some s =>
      let label := if s.replyCount == 1 then "1 reply" else s!"{s.replyCount} replies"
      let sid := msg.streamId.getD 0
      btn "slack-thread-summary" (.openThread sid s.topic (some s.rootMessageId)) [
        div "slack-thread-summary-avatars"
          (s.replierIds.toList.map fun uid => avatarEl uid (State.userName model uid) "nyc-avatar-sm"),
        span "slack-thread-summary-count" label,
        if s.unreadCount > 0 then span "slack-thread-summary-unread" s!"{s.unreadCount} new" else .fragment [],
        span "slack-thread-summary-view" "View thread ›"
      ] [attr "data-thread-topic" s.topic],
    -- Floating hover action toolbar
    div "nyc-hover-actions" ([
      .fragment (Util.quickReactions.toList.map fun (ename, ecode, glyph) =>
        btn "nyc-action-btn" (.toggleReaction msg.id ename ecode "unicode_emoji") [.text glyph]
          [attr "title" s!"React with :{ename}:", attr "aria-label" s!"React {ename}"] true),
      btn "nyc-action-btn" (.openEmojiPicker msg.id inThread) [iconSmile]
        [attr "title" "Add reaction", attr "aria-label" "Add reaction"] true
    ] ++ (if !inThread && msg.msgType == "stream" then [
      btn "nyc-action-btn" (.replyInThread msg.id) [iconThread]
        [attr "title" "Reply in thread", attr "aria-label" "Reply in thread", attr "data-action" "reply-in-thread"] true
    ] else []) ++ [
      btn ("nyc-action-btn" ++ if starred then " is-starred" else "") (.toggleStar msg.id)
        [.text (if starred then "★" else "☆")]
        [attr "title" (if starred then "Unstar message" else "Star message"), attr "aria-label" "Star message"] true,
      btn "nyc-action-btn" (.toggleActionMenu msg.id inThread) [iconMore]
        [attr "title" "More actions", attr "aria-label" "More actions", attr "data-action" "more-actions"] true,
      if isMenuOpen then
        div "nyc-popover-menu" ([
          btn "nyc-popover-item" (.quoteMessage msg.id inThread) [.text "Quote message"] [] true,
          if inThread then btn "nyc-popover-item" (.forwardMessage msg.id) [.text "Forward to main compose"] [] true else .fragment [],
          if canEdit then btn "nyc-popover-item" (.startEditMessage msg.id inThread false) [.text "Edit message"] [] true
          else btn "nyc-popover-item" (.startEditMessage msg.id inThread true) [.text "View original message"] [] true,
          if msg.msgType == "stream" then btn "nyc-popover-item" (.openMoveModal msg.id) [.text "Move message"] [] true else .fragment [],
          btn "nyc-popover-item" (.markUnreadFrom msg.id inThread) [.text "Mark as unread from here"] [] true,
          btn "nyc-popover-item" (.openReminderModal msg.id) [.text "Remind me"] [] true,
          btn "nyc-popover-item" (.openReadReceipts msg.id) [.text "View read receipts"] [] true,
          btn "nyc-popover-item" (.copyMessageLink msg.id) [.text "Copy link"] [] true
        ] ++ (if canDelete then [
          div "nyc-popover-sep" [],
          btn "nyc-popover-item is-danger" (.openDeleteConfirm msg.id) [.text "Delete message"] [] true
        ] else []))
      else .fragment []
    ])
  ] [attr "data-message-id" (toString msg.id)]

-- Composer Box (Main or Thread)
private def viewComposer (model : Model) (target : String) (placeholder : String)
    (state : Forms.EditingState) (fileState : Forms.EditingState) (sending : Bool) (errText : String)
    (onInput : Forms.Input → Msg) (onFiles : Forms.Input → Msg) (onFormat : String → Msg)
    (onSend : Msg) (extraFooter : List (Html Msg) := []) (showPreview : Bool := false) : Html Msg :=
  let isMain := target == "main"
  let inputId := if isMain then "main-compose-input" else "thread-compose-input"
  let sendId := if isMain then "main-send-btn" else "thread-send-btn"
  let fileId := if isMain then "main-file-upload" else "thread-file-upload"
  let textVal := editingText state
  let canSend := !sending && !(Util.trimStr textVal).isEmpty
  let keyDownSend : EventBinding Msg := {
    eventType := .keyDown
    handle := fun ev =>
      if ev.key == "Enter" && !ev.composing && !ev.modifiers.shiftKey &&
          (model.enterSends || ev.modifiers.controlKey || ev.modifiers.metaKey) then
        some onSend
      else none
  }
  div "nyc-compose-wrap" [
    -- @Mention picker popover
    if model.mentionPickerTarget == some target then
      div "nyc-picker-popover" (
        (model.users.filter (·.isActive)).toList.map fun u =>
          btn "nyc-popover-item" (.insertMention target u) [
            avatarEl u.id u.fullName "nyc-avatar-xs",
            .text u.fullName
          ] [] true
      )
    else .fragment [],
    -- Emoji insertion picker popover
    if model.emojiInsertTarget == some target then
      div "nyc-picker-popover" [
        div "nyc-emoji-grid" (
          Util.emojiCatalog.toList.map fun (ename, _, glyph) =>
            btn "nyc-emoji-cell" (.insertEmoji target ename) [.text glyph] [attr "title" s!":{ename}:"] true
        )
      ]
    else .fragment [],
    if !errText.isEmpty then div "nyc-compose-error" [.text errText] else .fragment [],
    div "nyc-compose-card" [
      -- Split top formatting toolbar
      div "nyc-compose-format-bar" [
        btn "nyc-fmt-btn" (onFormat "bold") [.text "B"] [attr "title" "Bold"],
        btn "nyc-fmt-btn" (onFormat "italic") [.text "I"] [attr "title" "Italic", attr "style" "font-style:italic"],
        btn "nyc-fmt-btn" (onFormat "strike") [.text "S"] [attr "title" "Strikethrough", attr "style" "text-decoration:line-through"],
        btn "nyc-fmt-btn" (onFormat "link") [iconLink] [attr "title" "Link"],
        btn "nyc-fmt-btn" (onFormat "ol") [.text "1."] [attr "title" "Numbered list"],
        btn "nyc-fmt-btn" (onFormat "ul") [.text "•"] [attr "title" "Bulleted list"],
        btn "nyc-fmt-btn" (onFormat "quote") [.text "❝"] [attr "title" "Quote"],
        btn "nyc-fmt-btn" (onFormat "code") [.text "</>"] [attr "title" "Code"]
      ],
      -- Textarea with Enter-to-send handler on wrapper
      div "" [
        Forms.textArea {
          identity := inputId
          state
          handle := some ∘ onInput
        } [idAttr inputId, cls "nyc-compose-textarea", attr "rows" "2",
           attr "placeholder" placeholder, attr "aria-label" placeholder]
      ] [] [keyDownSend],
      -- Optional markdown preview
      if showPreview then
        match model.composerPreview with
        | some html => div "nyc-compose-preview" [rawContent "compose-preview" html]
        | none => .fragment []
      else .fragment [],
      -- Hidden file input
      Forms.fileInput {
        identity := fileId
        state := fileState
        handle := some ∘ onFiles
      } [idAttr fileId, cls "nyc-hidden-file-input", boolAttr "multiple" true],
      -- Bottom action bar
      div "nyc-compose-bottom-bar" ([
        btn "nyc-attach-btn" (.triggerUpload target) [.text "+"]
          [attr "title" (if model.uploading then "Uploading…" else "Upload file"), attr "aria-label" "Upload file"],
        btn "nyc-fmt-btn" (.toggleEmojiInsert target) [iconSmile] [attr "title" "Insert emoji"] true,
        btn "nyc-fmt-btn" (.toggleMentionPicker target) [.text "@"] [attr "title" "Mention user"] true
      ] ++ (if isMain then [
        btn "nyc-fmt-btn" .toggleComposerPreview [.text (if model.composerPreview.isSome then "Hide preview" else "Preview")] [attr "title" "Toggle Markdown preview"],
        btn "nyc-fmt-btn" .saveCurrentDraft [.text "Save draft"] [idAttr "save-draft-btn", attr "title" "Save draft"]
      ] else []) ++ [
        div "nyc-compose-send-group" [
          btn "nyc-schedule-btn" (.openScheduleModal (!isMain)) [iconClock]
            [attr "title" "Schedule send", attr "aria-label" "Schedule send", attr "data-action" "schedule-send"],
          btn "nyc-send-btn" onSend [iconSend, .text (if sending then "Sending…" else "Send")]
            [idAttr sendId, boolAttr "disabled" (!canSend)]
        ]
      ])
    ],
    .fragment extraFooter
  ]

-- New Message "To:" Bar
private def viewNewMessageBar (model : Model) : Html Msg :=
  let query := editingText model.newMessageInput
  let suggestions := State.newMessageSuggestions model query
  div "slack-new-message-bar" [
    div "slack-new-message-to-row" [
      span "slack-new-message-to-label" "To:",
      .fragment (model.newMessageRecipients.toList.map fun uid =>
        div "slack-new-message-recipient" [
          avatarEl uid (State.userName model uid) "nyc-avatar-xs",
          .text (State.userName model uid),
          btn "slack-new-message-recipient-remove" (.removeNewMessageRecipient uid) [.text "×"]
            [attr "aria-label" "Remove recipient"]
        ]),
      Forms.textInput {
        identity := "slack-new-message-input"
        state := model.newMessageInput
        handle := some ∘ .newMessageInput
      } [idAttr "slack-new-message-input", cls "slack-new-message-input",
         attr "placeholder" "#a-channel or @somebody", attr "aria-label" "New message recipient"],
      btn "slack-new-message-close" .closeNewMessage [.text "Cancel"]
    ],
    if !suggestions.isEmpty then
      div "slack-new-message-suggestions" (suggestions.toList.map fun item =>
        match item with
        | .channel ch =>
          btn "slack-new-message-suggestion" (.pickNewMessageChannel ch.id) [
            span "nyc-sidebar-hash" (if ch.isPrivate then "🔒" else "#"),
            span "nyc-card-title" ch.name,
            span "slack-new-message-suggestion-meta" ch.description
          ]
        | .user u =>
          btn "slack-new-message-suggestion" (.addNewMessageRecipient u.id) [
            avatarEl u.id u.fullName "nyc-avatar-sm",
            span "nyc-card-title" u.fullName,
            span "slack-new-message-suggestion-meta" u.email
          ])
    else .fragment []
  ] [idAttr "slack-new-message-bar"]

-- Middle Conversation Feed
private def viewConversationFeed (model : Model) : Html Msg :=
  let visible := State.visibleFeedMessages model
  let showContext := match model.route with
    | .mentions | .saved | .search _ => true
    | _ => false
  let openThreadRootId : Option Nat := model.threadPanel.bind fun tp =>
    tp.rootMessageId.or (tp.messages[0]?.map (·.id))
  let channelIntro : Html Msg := match model.route with
    | .channel sid _ =>
      if model.feedFoundOldest then
        match State.findChannel model sid with
        | some ch =>
          div "slack-channel-intro" [
            el "h2" [cls "slack-channel-intro-name"] [] [.text s!"#{ch.name}"],
            el "p" [cls "slack-channel-intro-text"] []
              [.text (if ch.description.isEmpty then s!"This is the very beginning of the #{ch.name} channel." else ch.description)]
          ]
        | none => .fragment []
      else .fragment []
    | .dm ids =>
      if model.feedFoundOldest then
        div "slack-channel-intro" [
          el "h2" [cls "slack-channel-intro-name"] [] [.text (State.dmLabel model ids)],
          el "p" [cls "slack-channel-intro-text"] [] [.text "This is the start of your direct message history."]
        ]
      else .fragment []
    | _ => .fragment []
  let rows : List (String × Html Msg) := Id.run do
    let mut acc : List (String × Html Msg) := []
    let mut prevDay : Option Nat := none
    let mut prevSender : Option Nat := none
    let mut prevTs : Nat := 0
    let mut prevHadSummary : Bool := false
    for msg in visible do
      let dKey := Util.dayKey msg.timestamp
      let needDay := prevDay != some dKey
      let needSender := needDay || showContext || prevHadSummary || prevSender != some msg.senderId ||
        (msg.timestamp >= prevTs && msg.timestamp - prevTs > 600)
      let summary? := match model.route with
        | .channel sid _ => State.threadSummaryFor model sid msg
        | _ => none
      let isOpenRoot := openThreadRootId == some msg.id
      let contextBar : Html Msg :=
        if showContext then
          match msg.streamId with
          | some sid =>
            let chName := (State.findChannel model sid).map (·.name) |>.getD msg.displayRecipientName
            div "nyc-msg-context" [
              btn "" (.navigate (.channel sid (some msg.id))) [.text s!"#{chName}"],
              if !msg.subject.isEmpty then
                .fragment [.text " › ", btn "" (.openThread sid msg.subject (some msg.id)) [.text msg.subject]]
              else .fragment []
            ]
          | none =>
            let dmIds := Util.dmOtherIds model.selfUserId msg.dmUserIds
            div "nyc-msg-context" [
              btn "" (.navigate (.dm dmIds)) [.text s!"DM · {State.dmLabel model dmIds}"]
            ]
        else .fragment []
      let itemNode := .fragment [
        if needDay then
          div "nyc-date-divider" [span "nyc-date-pill" (Util.formatDateDivider msg.timestamp)]
        else .fragment [],
        contextBar,
        viewMessageRow model msg needSender false summary? isOpenRoot
      ]
      acc := (toString msg.id, itemNode) :: acc
      prevDay := some dKey
      prevSender := some msg.senderId
      prevTs := msg.timestamp
      prevHadSummary := summary?.isSome
    return acc.reverse
  div "nyc-feed" [
    if !model.feedFoundOldest && !model.feedMessageIds.isEmpty then
      div "nyc-load-older" [
        btn "nyc-btn-subtle" .loadOlderFeed [.text (if model.feedLoading then "Loading…" else "Load earlier messages")]
      ]
    else .fragment [],
    channelIntro,
    if !model.feedError.isEmpty then
      div "nyc-load-older" [span "nyc-compose-error" model.feedError]
    else .fragment [],
    if model.feedLoading && visible.isEmpty then
      div "nyc-load-older" [span "nyc-card-meta" "Loading messages…"]
    else if visible.isEmpty then
      div "nyc-load-older" [
        span "nyc-card-meta" (match model.route with
          | .mentions => "No mentions yet."
          | .saved => "No saved (starred) messages yet."
          | .search q => s!"No messages matched \"{q}\"."
          | _ => "No messages yet. Say hello below!")
      ]
    else
      .keyed "main-feed-messages" rows
  ] [idAttr "message_feed_container"]

-- Right Thread Panel (#slack-thread-panel)
private def viewThreadPanel (model : Model) (tp : ThreadPanelState) : Html Msg :=
  let chName := (State.findChannel model tp.streamId).map (·.name) |>.getD "channel"
  let root? := tp.messages[0]?
  let replies := if tp.messages.size > 1 then tp.messages.extract 1 tp.messages.size else #[]
  let replyCountLabel :=
    let n := replies.size
    if !tp.foundOldest then s!"More than {n} replies"
    else if n == 0 then "No replies yet"
    else if n == 1 then "1 reply"
    else s!"{n} replies"
  let replyRows : List (String × Html Msg) := Id.run do
    let mut acc : List (String × Html Msg) := []
    let mut prevSender : Option Nat := none
    let mut prevTs : Nat := 0
    for idx in [:replies.size] do
      let m := replies[idx]!
      let showSender := idx == 0 || prevSender != some m.senderId ||
        (m.timestamp >= prevTs && m.timestamp - prevTs > 600)
      acc := (toString m.id, viewMessageRow model m showSender true none false) :: acc
      prevSender := some m.senderId
      prevTs := m.timestamp
    return acc.reverse
  el "aside" [idAttr "slack-thread-panel", cls "slack-thread-panel", attr "aria-label" "Thread"] [] [
    div "slack-thread-header" [
      div "slack-thread-title" [
        span "slack-thread-title-text" "Thread",
        span "slack-thread-channel" s!"#{chName}"
      ],
      btn "slack-thread-close" .closeThread [.text "×"] [idAttr "thread-close-btn", attr "aria-label" "Close thread"]
    ],
    div "slack-thread-messages" [
      if tp.loading && tp.messages.isEmpty then
        div "nyc-load-older" [span "nyc-card-meta" "Loading thread…"]
      else .fragment [
        match root? with
        | some root => viewMessageRow model root true true none false
        | none => .fragment [],
        div "slack-thread-divider" [.text replyCountLabel],
        if !tp.foundOldest then
          div "nyc-load-older" [
            btn "nyc-btn-subtle" .loadEarlierThread
              [.text (if tp.loadingEarlier then "Loading earlier replies…" else "Load earlier replies")]
          ]
        else .fragment [],
        .keyed "thread-replies" replyRows
      ]
    ] [idAttr "slack-thread-messages"],
    viewComposer model "thread" "Reply…" tp.composer tp.fileInput tp.sending tp.error
      .threadComposerInput .threadFilesInput .threadComposerFormat .sendThreadReply
      [el "label" [cls "slack-thread-also-send"] [] [
        el "input" [idAttr "thread-also-send", attr "type" "checkbox", boolAttr "checked" tp.alsoSendToChannel]
          [onClick .toggleAlsoSendToChannel] [],
        .text s!"Also send to #{chName}"
      ]]
  ]

-- Right Member / Buddy Sidebar
private def viewRightSidebar (model : Model) : Html Msg :=
  let (title, memberList) : String × Array UserProfile := match model.route with
    | .channel sid _ | .topic sid _ _ =>
      match State.findChannel model sid with
      | some ch =>
        let members := model.users.filter fun (u : UserProfile) => u.isActive && ch.subscribers.contains u.id
        (s!"Members ({members.size})", members)
      | none => ("People", model.users.filter UserProfile.isActive)
    | _ =>
      let people := model.users.filter UserProfile.isActive
      (s!"People ({people.size})", people)
  let sorted : Array UserProfile := memberList.qsort fun a b =>
    let rank (s : String) := if s == "active" then 0 else if s == "idle" then 1 else 2
    let ra := rank (State.userPresenceStatus model a.id)
    let rb := rank (State.userPresenceStatus model b.id)
    if ra != rb then ra < rb else a.fullName.toLower < b.fullName.toLower
  el "aside" [idAttr "right-sidebar", cls "nyc-right-sidebar", attr "aria-label" "Members"] [] [
    div "nyc-right-header" [
      .text title,
      btn "slack-thread-close" .toggleRightSidebar [.text "×"] [attr "aria-label" "Close members"]
    ],
    div "nyc-right-list" (sorted.toList.map fun (u : UserProfile) =>
      let st := State.userPresenceStatus model u.id
      let dotCls := s!"nyc-presence-dot nyc-presence-{st}"
      let statusTxt := ((State.userStatusText model u.id).map UserStatus.statusText).getD ""
      btn "nyc-member-row" (.navigate (.dm #[u.id])) [
        el "span" [cls dotCls, attr "title" st] [] [],
        avatarEl u.id u.fullName "nyc-avatar-sm",
        div "" [
          div "" [.text u.fullName],
          if !statusTxt.isEmpty then div "nyc-member-status" [.text statusTxt] else .fragment []
        ] [attr "style" "min-width:0;flex:1"]
      ])
  ]

-- Auxiliary Views: Channels Browser, Drafts/Scheduled/Reminders, Settings
private def viewChannelsPage (model : Model) (tab : String) : Html Msg :=
  let list := if tab == "subscribed" then model.channels.filter (·.subscribed) else model.channels
  div "nyc-page-scroll" [
    div "nyc-tabs" [
      btn ("nyc-tab-btn" ++ if tab != "subscribed" then " is-active" else "") (.navigate (.channels "available")) [.text s!"All channels ({model.channels.size})"],
      btn ("nyc-tab-btn" ++ if tab == "subscribed" then " is-active" else "") (.navigate (.channels "subscribed")) [.text s!"Subscribed ({(State.subscribedChannels model).size})"],
      btn "nyc-btn-primary" .openCreateChannelModal [.text "+ Create channel"] [idAttr "open-create-channel-btn", attr "style" "margin-left:auto"]
    ],
    if list.isEmpty then
      div "nyc-card" [.text "No channels found yet. Create the first channel!"]
    else
      .fragment (list.toList.map fun ch =>
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text ((if ch.isPrivate then "🔒 " else "#") ++ ch.name)],
            div "nyc-card-meta" [.text (if ch.description.isEmpty then s!"{ch.subscribers.size} members" else s!"{ch.description} · {ch.subscribers.size} members")]
          ],
          div "" [
            if ch.subscribed then
              .fragment [
                btn "nyc-btn-subtle" (.navigate (.channel ch.id none)) [.text "Open"] [attr "style" "margin-right:6px"],
                btn "nyc-btn-subtle" (.leaveChannel ch.name) [.text "Leave"]
              ]
            else
              btn "nyc-btn-primary" (.joinChannel ch.name) [.text "Join"]
          ]
        ])
  ]

private def viewDraftsPage (model : Model) : Html Msg :=
  div "nyc-page-scroll" [
    el "h3" [] [] [.text s!"Drafts ({model.drafts.size})"],
    if model.drafts.isEmpty then
      div "nyc-card" [span "nyc-card-meta" "No saved drafts."]
    else
      .fragment (model.drafts.toList.map fun d =>
        let targetName :=
          if d.draftType == "stream" then
            d.to[0]?.bind (State.findChannel model) |>.map (fun c => s!"#{c.name}") |>.getD "Channel"
          else State.dmLabel model d.to
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text targetName],
            div "nyc-card-meta" [.text d.content]
          ],
          div "" [
            btn "nyc-btn-primary" (.restoreDraft d) [.text "Edit in compose"] [attr "style" "margin-right:6px"],
            match d.id with
            | some did => btn "nyc-btn-subtle" (.deleteDraft did) [.text "Delete"]
            | none => .fragment []
          ]
        ]),
    el "h3" [attr "style" "margin-top:24px"] [] [.text s!"Scheduled messages ({model.scheduledMessages.size})"],
    if model.scheduledMessages.isEmpty then
      div "nyc-card" [span "nyc-card-meta" "No scheduled messages."]
    else
      .fragment (model.scheduledMessages.toList.map fun sm =>
        let targetName := match sm.streamId with
          | some sid => ((State.findChannel model sid).map (fun (c : Channel) => s!"#{c.name}")).getD s!"Channel {sid}"
          | none => State.dmLabel model sm.dmUserIds
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text s!"{targetName} · {Util.formatShortDateTime sm.scheduledDeliveryTimestamp}"],
            div "nyc-card-meta" [.text sm.content]
          ],
          btn "nyc-btn-subtle" (.deleteScheduled sm.id) [.text "Cancel"]
        ]),
    el "h3" [attr "style" "margin-top:24px"] [] [.text s!"Reminders ({model.reminders.size})"],
    if model.reminders.isEmpty then
      div "nyc-card" [span "nyc-card-meta" "No reminders scheduled."]
    else
      .fragment (model.reminders.toList.map fun r =>
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text (Util.formatShortDateTime r.scheduledDeliveryTimestamp)],
            div "nyc-card-meta" [.text r.content]
          ],
          btn "nyc-btn-subtle" (.deleteReminder r.id) [.text "Remove"]
        ])
  ]

private def viewSettingsPage (model : Model) : Html Msg :=
  div "nyc-page-scroll" [
    if !model.settingsMessage.isEmpty then
      div "nyc-card" [.text model.settingsMessage]
    else .fragment [],
    div "nyc-card nyc-card-stack" [
      div "nyc-card-title" [.text "Appearance"],
      div "nyc-theme-pills" [
        btn ("nyc-theme-pill" ++ if model.colorScheme == 1 then " is-active" else "") (.setColorScheme 1) [.text "Automatic"] [idAttr "theme-auto"],
        btn ("nyc-theme-pill" ++ if model.colorScheme == 3 then " is-active" else "") (.setColorScheme 3) [.text "Light"] [idAttr "theme-light"],
        btn ("nyc-theme-pill" ++ if model.colorScheme == 2 then " is-active" else "") (.setColorScheme 2) [.text "Dark"] [idAttr "theme-dark"]
      ],
      el "label" [cls "slack-thread-also-send"] [] [
        el "input" [attr "type" "checkbox", boolAttr "checked" model.enterSends] [onClick .toggleEnterSends] [],
        .text "Press Enter to send messages (Shift+Enter for newline)"
      ]
    ],
    div "nyc-card nyc-card-stack" [
      div "nyc-card-title" [.text "Profile & Status"],
      div "nyc-field" [
        el "label" [attr "for" "settings-fullname"] [] [.text "Display name"],
        Forms.textInput {
          identity := "settings-fullname"
          state := model.settingsFullName
          handle := some ∘ .settingsFullNameInput
        } [idAttr "settings-fullname"]
      ],
      div "" [btn "nyc-btn-primary" .saveProfileSettings [.text "Save name"]],
      div "nyc-field" [
        el "label" [attr "for" "settings-status"] [] [.text "Custom status"],
        Forms.textInput {
          identity := "settings-status"
          state := model.settingsStatusText
          handle := some ∘ .settingsStatusInput
        } [idAttr "settings-status", attr "placeholder" "What are you working on?"]
      ],
      div "" [btn "nyc-btn-primary" .saveUserStatus [.text "Update status"]]
    ],
    div "nyc-card nyc-card-stack" [
      div "nyc-card-title" [.text "Change password"],
      div "nyc-field" [
        el "label" [attr "for" "settings-old-pw"] [] [.text "Current password"],
        Forms.textInput {
          identity := "settings-old-pw"
          state := model.settingsOldPw
          handle := some ∘ .settingsOldPwInput
        } [idAttr "settings-old-pw", attr "type" "password"]
      ],
      div "nyc-field" [
        el "label" [attr "for" "settings-new-pw"] [] [.text "New password"],
        Forms.textInput {
          identity := "settings-new-pw"
          state := model.settingsNewPw
          handle := some ∘ .settingsNewPwInput
        } [idAttr "settings-new-pw", attr "type" "password"]
      ],
      div "" [btn "nyc-btn-primary" .submitChangePassword [.text "Change password"]]
    ]
  ]

-- Modals
private def viewModal (model : Model) : Html Msg :=
  let wrap (title : String) (body : List (Html Msg)) (actions : List (Html Msg)) : Html Msg :=
    div "nyc-modal-backdrop" [
      div "nyc-modal" ([
        div "nyc-modal-header" [
          el "h2" [] [] [.text title],
          btn "slack-thread-close" .closeModal [.text "×"] [attr "aria-label" "Close"]
        ]
      ] ++ body ++ [div "nyc-modal-actions" actions]) [attr "role" "dialog", attr "aria-modal" "true"] [onClickStop .noop]
    ] [] [onClick .closeModal]
  match model.modal with
  | .none => .fragment []
  | .createChannel name desc isPriv err =>
    wrap "Create a channel" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      div "nyc-field" [
        el "label" [attr "for" "create-ch-name"] [] [.text "Channel name"],
        Forms.textInput { identity := "create-ch-name", state := name, handle := some ∘ .createChannelName }
          [idAttr "create-ch-name", attr "placeholder" "e.g. lean-tactics"]
      ],
      div "nyc-field" [
        el "label" [attr "for" "create-ch-desc"] [] [.text "Description"],
        Forms.textInput { identity := "create-ch-desc", state := desc, handle := some ∘ .createChannelDesc }
          [idAttr "create-ch-desc", attr "placeholder" "What is this channel about?"]
      ],
      el "label" [cls "slack-thread-also-send"] [] [
        el "input" [attr "type" "checkbox", boolAttr "checked" isPriv] [onClick .toggleCreateChannelPrivate] [],
        .text "Private channel (invite only)"
      ]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-primary" .submitCreateChannel [.text "Create channel"] [idAttr "submit-create-channel"]
    ]
  | .channelSettings _ name desc isMuted err =>
    wrap "Channel settings" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      if model.selfIsAdmin then
        .fragment [
          div "nyc-field" [
            el "label" [attr "for" "edit-ch-name"] [] [.text "Name"],
            Forms.textInput { identity := "edit-ch-name", state := name, handle := some ∘ .channelSettingsName } [idAttr "edit-ch-name"]
          ],
          div "nyc-field" [
            el "label" [attr "for" "edit-ch-desc"] [] [.text "Description"],
            Forms.textInput { identity := "edit-ch-desc", state := desc, handle := some ∘ .channelSettingsDesc } [idAttr "edit-ch-desc"]
          ]
        ]
      else .fragment [],
      el "label" [cls "slack-thread-also-send"] [] [
        el "input" [attr "type" "checkbox", boolAttr "checked" isMuted] [onClick .toggleChannelSettingsMuted] [],
        .text "Mute notifications for this channel"
      ]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-primary" .submitChannelSettings [.text "Save"]
    ]
  | .moveMessage _ sid topic mode err =>
    wrap "Move message" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      div "nyc-field" [
        el "label" [] [] [.text "Destination channel"],
        div "nyc-theme-pills" ((State.subscribedChannels model).toList.map fun ch =>
          btn ("nyc-theme-pill" ++ if ch.id == sid then " is-active" else "") (.moveModalStream ch.id) [.text s!"#{ch.name}"])
      ],
      div "nyc-field" [
        el "label" [attr "for" "move-topic-input"] [] [.text "Thread topic (leave empty for general chat)"],
        Forms.textInput { identity := "move-topic-input", state := topic, handle := some ∘ .moveModalTopic } [idAttr "move-topic-input"]
      ],
      div "nyc-field" [
        el "label" [] [] [.text "Scope"],
        div "nyc-theme-pills" [
          btn ("nyc-theme-pill" ++ if mode == "change_one" then " is-active" else "") (.moveModalPropagate "change_one") [.text "Only this"],
          btn ("nyc-theme-pill" ++ if mode == "change_later" then " is-active" else "") (.moveModalPropagate "change_later") [.text "This & later"],
          btn ("nyc-theme-pill" ++ if mode == "change_all" then " is-active" else "") (.moveModalPropagate "change_all") [.text "Whole thread"]
        ]
      ]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-primary" .submitMoveMessage [.text "Move"] [idAttr "submit-move-msg"]
    ]
  | .scheduleMessage _ delayMin err =>
    wrap "Schedule message" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      div "nyc-card-meta" [.text "Choose when to send your drafted message:"],
      div "nyc-theme-pills" [
        btn ("nyc-theme-pill" ++ if delayMin == 5 then " is-active" else "") (.scheduleDelay 5) [.text "In 5 min"],
        btn ("nyc-theme-pill" ++ if delayMin == 30 then " is-active" else "") (.scheduleDelay 30) [.text "In 30 min"],
        btn ("nyc-theme-pill" ++ if delayMin == 60 then " is-active" else "") (.scheduleDelay 60) [.text "In 1 hour"]
      ]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-primary" .submitScheduledMessage [.text "Schedule send"] [idAttr "submit-schedule-msg"]
    ]
  | .reminder _ delayMin err =>
    wrap "Remind me" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      div "nyc-card-meta" [.text "Send a private reminder about this message:"],
      div "nyc-theme-pills" [
        btn ("nyc-theme-pill" ++ if delayMin == 10 then " is-active" else "") (.reminderDelay 10) [.text "In 10 min"],
        btn ("nyc-theme-pill" ++ if delayMin == 30 then " is-active" else "") (.reminderDelay 30) [.text "In 30 min"],
        btn ("nyc-theme-pill" ++ if delayMin == 120 then " is-active" else "") (.reminderDelay 120) [.text "In 2 hours"]
      ]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-primary" .submitReminder [.text "Set reminder"]
    ]
  | .readReceipts _ loading userIds =>
    wrap "Read receipts" [
      if loading then div "nyc-card-meta" [.text "Loading…"]
      else if userIds.isEmpty then div "nyc-card-meta" [.text "No one else has read this message yet."]
      else div "" (userIds.toList.map fun uid =>
        div "nyc-member-row" [avatarEl uid (State.userName model uid) "nyc-avatar-sm", .text (State.userName model uid)])
    ] [btn "nyc-btn-primary" .closeModal [.text "Done"]]
  | .emojiPicker msgId _ =>
    wrap "Add reaction" [
      div "nyc-emoji-grid" (Util.emojiCatalog.toList.map fun (ename, ecode, glyph) =>
        btn "nyc-emoji-cell" (.toggleReaction msgId ename ecode "unicode_emoji") [.text glyph] [attr "title" s!":{ename}:"])
    ] [btn "nyc-btn-subtle" .closeModal [.text "Close"]]
  | .deleteConfirm msgId =>
    wrap "Delete message?" [
      div "nyc-card-meta" [.text "This message will be permanently removed for everyone in the conversation."]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-danger" (.confirmDeleteMessage msgId) [.text "Delete"] [idAttr "confirm-delete-btn"]
    ]
  | .help =>
    wrap "NYC Lean Chat shortcuts" [
      div "nyc-card-meta" [.text "⌘K / Ctrl+K or / — Focus search"],
      div "nyc-card-meta" [.text "Enter — Send message (Shift+Enter for newline)"],
      div "nyc-card-meta" [.text "Esc — Close open thread, modal, or menu"],
      div "nyc-card-meta" [.text "Click Reply in thread on any channel message to start or open a Slack-style thread."]
    ] [btn "nyc-btn-primary" .closeModal [.text "Got it"]]

-- Middle Pane Header + Content
private def viewMainPane (model : Model) : Html Msg :=
  let (title, desc, chActions?) := match model.route with
    | .channel sid _ =>
      match State.findChannel model sid with
      | some ch => (s!"#{ch.name}", ch.description, some ch)
      | none => ("#channel", "", none)
    | .topic sid topic _ =>
      let chName := ((State.findChannel model sid).map Channel.name).getD "channel"
      (s!"#{chName} › {topic}", "", State.findChannel model sid)
    | .dm ids => (State.dmLabel model ids, "Direct message", none)
    | .mentions => ("Activity", "Mentions", none)
    | .saved => ("Saved", "Starred messages", none)
    | .search q => ("Search results", s!"Query: {q}", none)
    | .drafts => ("Drafts & Scheduled", "", none)
    | .channels _ => ("Channels", "Browse or create channels", none)
    | .settings => ("Settings", model.selfEmail, none)
  let showComposer :=
    model.newMessageActive || match model.route with
      | .channel _ _ | .topic _ _ _ | .dm _ => true
      | _ => false
  let composePlaceholder :=
    if model.newMessageActive && !model.newMessageRecipients.isEmpty then
      s!"Message {State.dmLabel model model.newMessageRecipients}"
    else match model.route with
      | .channel sid _ => s!"Message #{((State.findChannel model sid).map Channel.name).getD "channel"}"
      | .topic sid t _ => s!"Reply to #{((State.findChannel model sid).map Channel.name).getD "channel"} › {t}"
      | .dm ids => s!"Message {State.dmLabel model ids}"
      | _ => "Write a message…"
  let typingTarget := match model.route with
    | .channel sid _ => s!"stream:{sid}:"
    | .topic sid t _ => s!"stream:{sid}:{t.toLower}"
    | .dm ids => s!"dm:{Util.dmKey ids}"
    | _ => ""
  let typingTxt := if typingTarget.isEmpty then none else State.currentTypingText model typingTarget
  el "main" [cls "nyc-main"] [] [
    -- View Header (49px)
    div "nyc-view-header" [
      btn "nyc-mobile-back-btn" .toggleMobileSidebar [iconBack] [attr "aria-label" "Conversations"],
      div "nyc-view-title-group" [
        el "h1" [cls "nyc-view-title"] [] [.text title],
        if !desc.isEmpty then span "nyc-view-desc" desc else .fragment []
      ],
      div "slack-header-actions" (match chActions? with
        | some ch => [
            btn ("slack-header-btn" ++ if model.rightSidebarOpen then " is-active" else "")
              .toggleRightSidebar [iconUsers, .text (toString ch.subscribers.size)]
              [idAttr "members-toggle-btn", attr "title" "Toggle member list"],
            btn "slack-header-btn" (.openChannelSettings ch.id) [iconBell]
              [idAttr "channel-settings-btn", attr "title" "Channel settings & notifications", attr "aria-label" "Channel settings"]
          ]
        | none => [
            btn ("slack-header-btn" ++ if model.rightSidebarOpen then " is-active" else "")
              .toggleRightSidebar [iconUsers, .text (toString (model.users.filter UserProfile.isActive).size)]
              [idAttr "members-toggle-btn", attr "title" "Toggle people list"]
          ])
    ] [idAttr "message_view_header"],
    -- Optional status toast
    match model.statusBanner with
    | some banner =>
      div "nyc-status-banner" [
        .text banner,
        btn "" .dismissBanner [.text "×"] [attr "aria-label" "Dismiss"]
      ] [attr "role" "status"]
    | none => .fragment [],
    -- Optional New Message "To:" bar
    if model.newMessageActive then viewNewMessageBar model else .fragment [],
    -- Main body
    match model.route with
    | .channels tab => viewChannelsPage model tab
    | .drafts => viewDraftsPage model
    | .settings => viewSettingsPage model
    | _ => viewConversationFeed model,
    -- Typing bar + Always-open composer
    if showComposer then
      .fragment [
        div "nyc-typing-bar" [match typingTxt with | some t => .text t | none => .fragment []],
        viewComposer model "main" composePlaceholder model.composer model.composerFileInput
          model.composerSending model.composerError
          .composerInput .composerFilesInput .composerFormat .sendMainMessage [] true
      ]
    else .fragment []
  ]

def view (_ : Unit) (model : Model) : Html Msg :=
  if !model.bootstrapped then
    div "nyc-splash" [
      div "nyc-splash-card" [
        el "img" [attr "src" "/static/images/nyc-lean/apple.png", attr "alt" "NYC Lean Chat"] [] [],
        el "h1" [cls "nyc-splash-title"] [] [.text "NYC Lean Chat"],
        if !model.bootError.isEmpty then
          .fragment [
            div "nyc-splash-err" [.text model.bootError],
            btn "nyc-btn-primary" (.navigate .settings) [.text "Reload"]
          ]
        else
          div "nyc-card-meta" [.text "Connecting to workspace…"]
      ]
    ]
  else
    let shellCls := "nyc-shell" ++
      (if model.mobileShowSidebar then " mobile-sidebar-open" else "") ++
      (if model.mobileSearchOpen then " mobile-search-open" else "") ++
      (if model.threadPanel.isSome then " slack-thread-open" else "")
    div shellCls [
      viewTopbar model,
      viewRail model,
      div "nyc-workspace" [
        viewLeftSidebar model,
        viewMainPane model,
        match model.threadPanel with
        | some tp => viewThreadPanel model tp
        | none => if model.rightSidebarOpen then viewRightSidebar model else .fragment []
      ],
      btn "nyc-mobile-fab" .openNewMessage [.text "+"] [attr "aria-label" "New message"],
      viewModal model
    ] [idAttr "nyc-app"] [onClick .closePopovers]

end LipWeb.View
