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

private def svgIcon (viewBox : String) (paths : List String) (size : Nat := 18)
    (strokeWidth : String := "1.75") : Html Msg :=
  let pathNodes := paths.map fun d =>
    .element ⟨.svg, "path"⟩ [attr "d" d] [] [] []
  .element ⟨.svg, "svg"⟩
    [attr "viewBox" viewBox, attr "width" (toString size), attr "height" (toString size),
     attr "fill" "none", attr "stroke" "currentColor", attr "stroke-width" strokeWidth,
     attr "stroke-linecap" "round", attr "stroke-linejoin" "round", attr "aria-hidden" "true"]
    [] [] pathNodes

private def svgFilled (viewBox : String) (paths : List String) (size : Nat := 18) : Html Msg :=
  let pathNodes := paths.map fun d =>
    .element ⟨.svg, "path"⟩ [attr "d" d] [] [] []
  .element ⟨.svg, "svg"⟩
    [attr "viewBox" viewBox, attr "width" (toString size), attr "height" (toString size),
     attr "fill" "currentColor", attr "aria-hidden" "true"]
    [] [] pathNodes

private def emojiSpan (emojiName emojiCode : String) : Html Msg :=
  let glyph := Util.emojiGlyph emojiName emojiCode
  el "span" [cls s!"emoji emoji-{emojiCode}", attr "title" s!":{emojiName}:", attr "aria-label" s!":{emojiName}:"]
    [] [.text glyph]

-- Navigation & Action Icons (matching Lean Chat in Lean / Zulip Slack-mode iconography)
private def iconHome : Html Msg :=
  svgIcon "0 0 24 24" ["M3 10.5L12 3l9 7.5", "M5 9.5V20a1 1 0 0 0 1 1h12a1 1 0 0 0 1-1V9.5", "M9 21V13h6v8"] 18 "1.7"
private def iconDm : Html Msg :=
  svgIcon "0 0 24 24" ["M22 2L11 13", "M22 2l-7 20-4-9-9-4 20-7z"] 17 "1.7"
private def iconAt : Html Msg :=
  svgIcon "0 0 24 24" ["M16 12a4 4 0 1 1-8 0 4 4 0 0 1 8 0z", "M16 12v1.5a2.5 2.5 0 0 0 5 0V12a9 9 0 1 0-4.5 7.8"] 18 "1.7"
private def iconStar : Html Msg :=
  svgIcon "0 0 24 24" ["M12 2l3.1 6.3 6.9 1-5 4.9 1.2 6.8L12 17.8 5.8 21 7 14.2 2 9.3l6.9-1z"] 17 "1.7"
private def iconStarFilled : Html Msg :=
  svgFilled "0 0 24 24" ["M12 2l3.1 6.3 6.9 1-5 4.9 1.2 6.8L12 17.8 5.8 21 7 14.2 2 9.3l6.9-1z"] 16
private def iconDrafts : Html Msg :=
  svgIcon "0 0 24 24" ["M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z", "M14 2v6h6", "M8 13h8", "M8 17h5"] 17 "1.7"
private def iconSearch : Html Msg :=
  svgIcon "0 0 24 24" ["M11 18a7 7 0 1 0 0-14 7 7 0 0 0 0 14z", "M20 20l-3.6-3.6"] 15 "1.75"
private def iconHelp : Html Msg :=
  svgIcon "0 0 24 24" ["M12 22a10 10 0 1 0 0-20 10 10 0 0 0 0 20z", "M9.1 9a3 3 0 0 1 5.8 1c0 2-3 3-3 3", "M12 17h.01"] 17 "1.7"
private def iconGear : Html Msg :=
  svgIcon "0 0 24 24" ["M12 15a3 3 0 1 0 0-6 3 3 0 0 0 0 6z", "M19.4 15a1.65 1.65 0 0 0 .33 1.82l.06.06a2 2 0 1 1-2.83 2.83l-.06-.06a1.65 1.65 0 0 0-1.82-.33 1.65 1.65 0 0 0-1 1.51V21a2 2 0 1 1-4 0v-.09A1.65 1.65 0 0 0 9 19.4a1.65 1.65 0 0 0-1.82.33l-.06.06a2 2 0 1 1-2.83-2.83l-.06-.06a1.65 1.65 0 0 0 .33-1.82 1.65 1.65 0 0 0-1.51-1H3a2 2 0 1 1 0-4h.09A1.65 1.65 0 0 0 4.6 9a1.65 1.65 0 0 0-.33-1.82l-.06-.06a2 2 0 1 1 2.83-2.83l.06.06a1.65 1.65 0 0 0 1.82.33H9a1.65 1.65 0 0 0 1-1.51V3a2 2 0 1 1 4 0v.09a1.65 1.65 0 0 0 1 1.51 1.65 1.65 0 0 0 1.82-.33l.06-.06a2 2 0 1 1 2.83 2.83l-.06.06a1.65 1.65 0 0 0-.33 1.82V9a1.65 1.65 0 0 0 1.51 1H21a2 2 0 1 1 0 4h-.09a1.65 1.65 0 0 0-1.51 1z"] 17 "1.7"
private def iconCompose : Html Msg :=
  svgIcon "0 0 24 24" ["M11 4H4a2 2 0 0 0-2 2v14a2 2 0 0 0 2 2h14a2 2 0 0 0 2-2v-7", "M18.5 2.5a2.12 2.12 0 0 1 3 3L12 15l-4 1 1-4 9.5-9.5z"] 16 "1.7"
private def iconEdit : Html Msg :=
  svgIcon "0 0 24 24" ["M17 3a2.83 2.83 0 1 1 4 4L7.5 20.5 2 22l1.5-5.5Z"] 15 "1.7"
private def iconUsers : Html Msg :=
  svgIcon "0 0 24 24" ["M16 21v-2a4 4 0 0 0-4-4H5a4 4 0 0 0-4 4v2", "M8.5 11a4 4 0 1 0 0-8 4 4 0 0 0 0 8z", "M23 21v-2a4 4 0 0 0-3-3.87", "M16 3.13a4 4 0 0 1 0 7.75"] 17 "1.65"
private def iconBell : Html Msg :=
  svgIcon "0 0 24 24" ["M6 8a6 6 0 0 1 12 0c0 7 3 9 3 9H3s3-2 3-9", "M10.3 21a1.94 1.94 0 0 0 3.4 0"] 17 "1.7"
private def iconThread : Html Msg :=
  svgIcon "0 0 24 24" ["M21 11.5a8.4 8.4 0 0 1-.9 3.8 8.5 8.5 0 0 1-7.6 4.7 8.4 8.4 0 0 1-3.8-.9L3 21l1.9-5.7a8.4 8.4 0 0 1-.9-3.8 8.5 8.5 0 0 1 4.7-7.6 8.4 8.4 0 0 1 3.8-.9h.5a8.5 8.5 0 0 1 8 8v.5z"] 16 "1.7"
private def iconMoreVert : Html Msg :=
  svgFilled "0 0 24 24" [
    "M12 7a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",
    "M12 13.5a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",
    "M12 20a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z"
  ] 16
private def iconSendFilled : Html Msg :=
  svgFilled "0 0 24 24" ["M2.01 21L23 12 2.01 3 2 10l15 2-15 2z"] 17
private def iconClock : Html Msg :=
  svgIcon "0 0 24 24" ["M12 21.5a9.5 9.5 0 1 0 0-19 9.5 9.5 0 0 0 0 19z", "M12 6.5V12l3.5 2"] 17 "1.6"
private def iconBack : Html Msg :=
  svgIcon "0 0 24 24" ["M15 18l-6-6 6-6"] 22 "2"
private def iconClose : Html Msg :=
  svgIcon "0 0 24 24" ["M18 6L6 18", "M6 6l12 12"] 17 "1.8"
private def iconLock : Html Msg :=
  svgIcon "0 0 24 24" ["M19 11H5a2 2 0 0 0-2 2v7a2 2 0 0 0 2 2h14a2 2 0 0 0 2-2v-7a2 2 0 0 0-2-2z", "M7 11V7a5 5 0 0 1 10 0v4"] 13 "1.9"
private def iconGroupDots : Html Msg :=
  svgFilled "0 0 16 16" [
    "M5.5 5.5a1.7 1.7 0 1 0 0-3.4 1.7 1.7 0 0 0 0 3.4z",
    "M11 6.5a1.5 1.5 0 1 0 0-3 1.5 1.5 0 0 0 0 3z",
    "M7.2 12.2a1.7 1.7 0 1 0 0-3.4 1.7 1.7 0 0 0 0 3.4z"
  ] 14
private def iconGroupHeader : Html Msg :=
  svgIcon "0 0 24 24" ["M17 21v-2a4 4 0 0 0-4-4H5a4 4 0 0 0-4 4v2", "M9 11a4 4 0 1 0 0-8 4 4 0 0 0 0 8z", "M23 21v-2a4 4 0 0 0-3-3.87", "M16 3.13a4 4 0 0 1 0 7.75"] 18 "1.75"
private def iconUserHeader : Html Msg :=
  svgIcon "0 0 24 24" ["M20 21v-2a4 4 0 0 0-4-4H8a4 4 0 0 0-4 4v2", "M12 11a4 4 0 1 0 0-8 4 4 0 0 0 0 8z"] 18 "1.75"

-- Composer Formatting Icons (exact paths from Lean Chat in Lean custom CSS)
private def iconLink : Html Msg :=
  svgIcon "0 0 24 24" ["M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71", "M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"] 17 "1.6"
private def iconBold : Html Msg :=
  svgIcon "0 0 24 24" ["M6 12h9a4 4 0 0 1 0 8H7a1 1 0 0 1-1-1V5a1 1 0 0 1 1-1h7a4 4 0 0 1 0 8"] 17 "1.6"
private def iconItalic : Html Msg :=
  svgIcon "0 0 24 24" ["M19 4h-9", "M14 20H5", "M15 4 9 20"] 17 "1.6"
private def iconStrike : Html Msg :=
  svgIcon "0 0 24 24" ["M16 4H9a3 3 0 0 0-2.83 4", "M14 12a4 4 0 0 1 0 8H6", "M4 12h16"] 17 "1.6"
private def iconUl : Html Msg :=
  svgIcon "0 0 24 24" ["M8 6h13", "M8 12h13", "M8 18h13", "M3 6h.01", "M3 12h.01", "M3 18h.01"] 17 "1.6"
private def iconOl : Html Msg :=
  svgIcon "0 0 24 24" ["M10 6h11", "M10 12h11", "M10 18h11", "M4 6h1v4", "M4 10h2", "M6 18H4c0-1 2-2 2-3s-1-1.5-2-1"] 17 "1.6"
private def iconQuote : Html Msg :=
  svgIcon "0 0 24 24" ["M17 6H3", "M21 12H8", "M21 18H8", "M3 12v6"] 17 "1.6"
private def iconCodeBlock : Html Msg :=
  svgIcon "0 0 24 24" ["M4 5h16a1 1 0 0 1 1 1v12a1 1 0 0 1-1 1H4a1 1 0 0 1-1-1V6a1 1 0 0 1 1-1z", "M7 9h10", "M7 13h7", "M7 16h4"] 17 "1.5"
private def iconCode : Html Msg :=
  svgIcon "0 0 24 24" ["m16 18 6-6-6-6", "M8 6l-6 6 6 6"] 17 "1.6"
private def iconPreview : Html Msg :=
  svgIcon "0 0 24 24" ["M2 12s3.5-7 10-7 10 7 10 7-3.5 7-10 7-10-7-10-7Z", "M15 12a3 3 0 1 1-6 0 3 3 0 0 1 6 0z"] 17 "1.6"
private def iconQuestion : Html Msg :=
  svgIcon "0 0 24 24" ["M9 9a3 3 0 1 1 4.5 2.6c-.9.5-1.5 1.2-1.5 2.4", "M12 18h.01"] 17 "1.6"
private def iconSmile : Html Msg :=
  svgIcon "0 0 24 24" ["M12 21.5a9.5 9.5 0 1 0 0-19 9.5 9.5 0 0 0 0 19z", "M8 14s1.5 2 4 2 4-2 4-2", "M9 9.5h.01", "M15 9.5h.01"] 17 "1.6"
private def iconPlus : Html Msg :=
  svgIcon "0 0 24 24" ["M12 5v14", "M5 12h14"] 15 "2"

private def iconGoogle (size : Nat := 14) : Html Msg :=
  .element ⟨.svg, "svg"⟩
    [attr "viewBox" "0 0 18 18", attr "width" (toString size), attr "height" (toString size),
     attr "aria-hidden" "true", cls "nyc-google-icon"] [] [] [
    .element ⟨.svg, "path"⟩ [attr "fill" "#4285F4", attr "d" "M17.64 9.2c0-.64-.06-1.25-.16-1.84H9v3.48h4.84a4.14 4.14 0 0 1-1.8 2.72v2.26h2.92c1.7-1.57 2.68-3.88 2.68-6.62z"] [] [] [],
    .element ⟨.svg, "path"⟩ [attr "fill" "#34A853", attr "d" "M9 18c2.43 0 4.47-.8 5.96-2.18l-2.92-2.26c-.8.54-1.84.86-3.04.86-2.34 0-4.33-1.58-5.04-3.71H.96v2.33A9 9 0 0 0 9 18z"] [] [] [],
    .element ⟨.svg, "path"⟩ [attr "fill" "#FBBC05", attr "d" "M3.96 10.71a5.41 5.41 0 0 1 0-3.42V4.96H.96a9 9 0 0 0 0 8.08l3-2.33z"] [] [] [],
    .element ⟨.svg, "path"⟩ [attr "fill" "#EA4335", attr "d" "M9 3.58c1.32 0 2.51.45 3.44 1.35l2.58-2.59C13.46.89 11.43 0 9 0A9 9 0 0 0 .96 4.96l3 2.33C4.67 5.16 6.66 3.58 9 3.58z"] [] [] []
  ]

private def iconExternal : Html Msg :=
  svgIcon "0 0 24 24" ["M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6", "M15 3h6v6", "M10 14L21 3"] 14 "1.8"
private def iconSwitchAccount : Html Msg :=
  svgIcon "0 0 24 24" ["M16 3l4 4-4 4", "M20 7H4", "M8 21l-4-4 4-4", "M4 17h16"] 14 "1.8"
private def iconSignOut : Html Msg :=
  svgIcon "0 0 24 24" ["M9 21H5a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2h4", "M16 17l5-5-5-5", "M21 12H9"] 14 "1.8"
private def iconCopy : Html Msg :=
  svgIcon "0 0 24 24" ["M9 9h10a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H9a2 2 0 0 1-2-2v-8a2 2 0 0 1 2-2z", "M5 15H4a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2h8a2 2 0 0 1 2 2v1"] 14 "1.8"
private def iconRefresh : Html Msg :=
  svgIcon "0 0 24 24" ["M21 12a9 9 0 1 1-2.64-6.36", "M21 3v6h-6"] 14 "1.8"
private def iconShield : Html Msg :=
  svgIcon "0 0 24 24" ["M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z", "M9 12l2 2 4-4"] 15 "1.8"

private def avatarEl (userId : Nat) (fullName : String) (avatarUrl : String := "")
    (sizeCls : String := "") : Html Msg :=
  let bg := Util.avatarColor userId
  let initials := Util.userInitials fullName
  let hasPhoto := State.isCustomAvatarUrl avatarUrl
  let classes := "nyc-avatar" ++
    (if sizeCls.isEmpty then "" else " " ++ sizeCls) ++
    (if hasPhoto then " has-photo" else "")
  el "span" [cls classes, attr "style" s!"background:{bg}", attr "aria-hidden" "true"] [] ([
    .text initials
  ] ++ (if hasPhoto then [
    el "img" [cls "nyc-avatar-img", attr "src" avatarUrl, attr "alt" "",
      attr "loading" "lazy", attr "decoding" "async"] [] []
  ] else []))

private def userAvatar (model : Model) (userId : Nat) (fallbackName : String := "")
    (sizeCls : String := "") : Html Msg :=
  let name := if fallbackName.isEmpty then State.userName model userId else fallbackName
  avatarEl userId name (State.userAvatarUrl model userId) sizeCls

private def viewAccountPopover (model : Model) (posCls : String) : Html Msg :=
  let googleId? := State.googleIdentity? model
  let selfAvatar := State.userAvatarUrl model model.selfUserId
  let selfStatus := ((State.userStatusText model model.selfUserId).map UserStatus.statusText).getD ""
  let roleLabel? := State.selfRoleLabel model
  div s!"nyc-popover-menu nyc-account-popover {posCls}" ([
    -- Account Identity Header
    div "nyc-account-header" [
      div "nyc-account-avatar-wrap" [
        avatarEl model.selfUserId model.selfFullName selfAvatar "nyc-avatar-lg nyc-avatar-round",
        el "span" [cls "nyc-avatar-status-dot is-lg", attr "title" "Active"] [] []
      ],
      div "nyc-account-identity" [
        div "nyc-account-name-row" ([
          span "nyc-account-name" model.selfFullName
        ] ++ match roleLabel? with
          | some roleLbl => [span "nyc-role-pill" roleLbl]
          | none => []),
        div "nyc-account-email" [.text model.selfEmail],
        match googleId? with
        | some _ =>
          div "nyc-provider-pill" [
            iconGoogle 12,
            span "" (if model.hasPassword then "Google connected" else "Signed in with Google")
          ]
        | none => .fragment []
      ]
    ],
    if !selfStatus.isEmpty then
      div "nyc-account-status-line" [.text selfStatus]
    else .fragment [],
    -- Compact 3-way theme switcher
    div "nyc-account-theme-row" [
      span "nyc-account-theme-label" "Theme",
      div "nyc-theme-seg" [
        btn ("nyc-theme-seg-btn" ++ if model.colorScheme == 1 then " is-active" else "")
          (.setColorScheme 1) [.text "Auto"] [] true,
        btn ("nyc-theme-seg-btn" ++ if model.colorScheme == 3 then " is-active" else "")
          (.setColorScheme 3) [.text "Light"] [] true,
        btn ("nyc-theme-seg-btn" ++ if model.colorScheme == 2 then " is-active" else "")
          (.setColorScheme 2) [.text "Dark"] [] true
      ]
    ],
    div "nyc-popover-sep" [],
    btn "nyc-popover-item" (.navigate .settings) [
      el "span" [cls "nyc-popover-icon"] [] [iconGear],
      .text "Settings & Theme"
    ] [] true,
    btn "nyc-popover-item" .copySelfEmail [
      el "span" [cls "nyc-popover-icon"] [] [iconCopy],
      .text "Copy email address"
    ] [] true
  ] ++ (if googleId?.isSome then [
    div "nyc-popover-sep" [],
    el "a" [cls "nyc-popover-item nyc-popover-link", attr "href" "https://myaccount.google.com",
      attr "target" "_blank", attr "rel" "noopener noreferrer"] [onClickStop .closePopovers] [
      el "span" [cls "nyc-popover-icon"] [] [iconGoogle 14],
      span "nyc-popover-label" "Manage your Google Account",
      el "span" [cls "nyc-popover-trailing"] [] [iconExternal]
    ],
    btn "nyc-popover-item" (.startGoogleAuth "/" none) [
      el "span" [cls "nyc-popover-icon"] [] [iconSwitchAccount],
      .text "Switch Google account"
    ] [] true
  ] else if model.oauthStatus.googleEnabled then [
    div "nyc-popover-sep" [],
    btn "nyc-popover-item" .linkGoogleAccount [
      el "span" [cls "nyc-popover-icon"] [] [iconGoogle 14],
      .text "Connect Google account"
    ] [] true
  ] else []) ++ [
    div "nyc-popover-sep" [],
    btn "nyc-popover-item is-danger" .signOut [
      el "span" [cls "nyc-popover-icon"] [] [iconSignOut],
      .text "Sign out"
    ] [idAttr "sign-out-btn"] true
  ]) [attr "role" "menu", attr "aria-label" "Account menu"] [onClickStop .noop]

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
           attr "placeholder" "Search", attr "aria-label" "Search messages"],
        if hasSearch then
          btn "nyc-search-clear" .clearSearch [.text "×"] [attr "aria-label" "Clear search"]
        else .fragment []
      ]
    ],
    div "nyc-topbar-actions" [
      btn "nyc-topbar-btn" .openHelpModal [iconHelp] [attr "title" "Keyboard shortcuts & help", attr "aria-label" "Help"],
      btn "nyc-topbar-btn" .toggleGearMenu [iconGear] [idAttr "gear-menu-btn", attr "title" "Menu", attr "aria-label" "Menu"] true,
      btn ("nyc-topbar-avatar-btn" ++ if model.accountMenuAnchor == some .topbar then " is-open" else "")
        (.toggleAccountMenu .topbar) [
        userAvatar model model.selfUserId model.selfFullName "nyc-avatar-topbar nyc-avatar-round",
        el "span" [cls "nyc-avatar-status-dot", attr "aria-hidden" "true"] [] []
      ] [idAttr "topbar-account-btn",
         attr "title" s!"{model.selfFullName} ({model.selfEmail})",
         attr "aria-label" s!"Account menu · {model.selfFullName}",
         attr "aria-haspopup" "menu",
         attr "aria-expanded" (if model.accountMenuAnchor == some .topbar then "true" else "false")] true,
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
      else .fragment [],
      if model.accountMenuAnchor == some .topbar then
        viewAccountPopover model "nyc-popover-right"
      else .fragment []
    ]
  ]

-- Far-Left Navigation Rail (#slack-rail)
private def railItem (active : Bool) (viewKey label : String) (icon : Html Msg) (msg : Msg)
    (extraCls : String := "") : Html Msg :=
  let classes := "slack-rail-item" ++ (if active then " is-active" else "") ++
    (if extraCls.isEmpty then "" else " " ++ extraCls)
  btn classes msg [
    el "span" [cls "slack-rail-icon"] [] [icon],
    span "slack-rail-label" label
  ] [attr "data-rail-view" viewKey, attr "aria-label" label]

private def viewRail (model : Model) : Html Msg :=
  el "nav" [idAttr "slack-rail", cls "slack-rail", attr "aria-label" "Views"] [] [
    btn "slack-rail-brand" (.selectRail .home) [
      el "img" [attr "src" "/static/images/nyc-lean/mark.svg", attr "alt" model.realmName] [] []
    ] [attr "title" model.realmName],
    div "slack-rail-nav" [
      railItem (model.railTab == .home) "home" "Home" iconHome (.selectRail .home),
      railItem (model.railTab == .dms) "dms" "DMs" iconDm (.selectRail .dms),
      railItem (model.railTab == .mentions) "mentions" "Mentions" iconAt (.selectRail .mentions) "slack-rail-desktop-only",
      railItem (model.railTab == .saved) "saved" "Saved" iconStar (.selectRail .saved) "slack-rail-desktop-only",
      railItem (model.railTab == .drafts) "drafts" "Drafts" iconDrafts (.selectRail .drafts) "slack-rail-desktop-only",
      railItem (model.railTab == .mentions) "activity" "Activity" iconBell (.selectRail .mentions) "slack-rail-phone-only",
      railItem model.mobileSearchOpen "search" "Search" iconSearch .toggleMobileSearch "slack-rail-phone-only"
    ],
    div "slack-rail-bottom" [
      btn ("slack-rail-avatar-btn" ++ if model.accountMenuAnchor == some .rail then " is-open" else "")
        (.toggleAccountMenu .rail) [
        userAvatar model model.selfUserId model.selfFullName,
        el "span" [cls "nyc-avatar-status-dot", attr "aria-hidden" "true"] [] []
      ] [idAttr "personal-menu",
         attr "title" s!"{model.selfFullName} ({model.selfEmail})",
         attr "aria-label" "Personal menu",
         attr "aria-haspopup" "menu",
         attr "aria-expanded" (if model.accountMenuAnchor == some .rail then "true" else "false")] true,
      if model.accountMenuAnchor == some .rail then
        viewAccountPopover model "nyc-popover-up"
      else .fragment []
    ]
  ]

-- Left Sidebar (Channels + DMs OR Dedicated DM List View)
private def viewDmSidebarList (model : Model) : Html Msg :=
  let filter := Util.trimStr (editingText model.dmFilter)
  let items := model.recentDms.filter fun d =>
    filter.isEmpty || Util.containsCI (State.dmLabel model d.userIds) filter
  let activeKey := match model.route with | .dm ids => some (Util.dmKey ids) | _ => none
  div "nyc-sidebar-scroll slack-dm-scroll" [
    if items.isEmpty then
      div "slack-dm-empty" [.text (if filter.isEmpty then "No direct messages yet." else "No matching conversations.")]
    else
      .keyed "dm-sidebar-list" (items.toList.map fun d =>
        let key := Util.dmKey d.userIds
        let isActive := activeKey == some key
        let unread := State.dmUnreadCount model d.userIds
        let label := State.dmLabel model d.userIds
        let preview? := State.dmPreviewMessage model d.userIds
        let previewStr := preview?.map (State.dmPreviewText model) |>.getD "Open conversation"
        let timeStr := preview?.map (fun m => Util.formatRelativeDmTime m.timestamp model.serverTimestamp model.tzOffsetMinutes) |>.getD ""
        let classes := "slack-dm-row" ++ (if isActive then " is-active" else "") ++ (if unread > 0 then " is-unread" else "")
        let avatars :=
          if d.userIds.size >= 2 then
            let u1 := d.userIds[0]!
            let u2 := d.userIds[1]!
            div "slack-dm-avatars slack-dm-avatars-group" [
              userAvatar model u1,
              userAvatar model u2 "" "nyc-avatar-second"
            ]
          else
            let u1 := d.userIds[0]?.getD model.selfUserId
            div "slack-dm-avatars" [userAvatar model u1]
        (key, btn classes (.navigate (.dm d.userIds)) [
          avatars,
          div "slack-dm-text" [
            div "slack-dm-heading" [
              span "slack-dm-name" label,
              if !timeStr.isEmpty then span "slack-dm-time" timeStr else .fragment []
            ],
            div "slack-dm-preview-line" [
              span "slack-dm-preview" previewStr,
              if unread > 0 then span "slack-dm-unread" (toString unread) else .fragment []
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
  let totalDmUnreads := State.totalDmUnreads model
  div "nyc-sidebar-scroll" [
    div "nyc-sidebar-section-label" [.text "Channels"],
    .keyed "sidebar-channels" (subs.toList.map fun ch =>
      let isActive := activeStreamId == some ch.id
      let unread := if ch.isMuted then 0 else State.channelUnreadCount model ch.id
      let classes := "nyc-sidebar-row" ++
        (if isActive then " is-active" else "") ++
        (if unread > 0 then " is-unread" else "") ++
        (if ch.isMuted then " is-muted" else "")
      (toString ch.id, btn classes (.navigate (.channel ch.id none)) [
        if ch.isPrivate then el "span" [cls "nyc-sidebar-hash"] [] [iconLock] else span "nyc-sidebar-hash" "#",
        span "nyc-sidebar-row-name" ch.name,
        if unread > 0 then span "nyc-unread-count" (toString unread)
        else if isActive then el "span" [cls "nyc-sidebar-row-menu"] [] [iconMoreVert]
        else .fragment []
      ] [attr "data-channel-id" (toString ch.id)])),
    btn "nyc-add-channels-btn" (.navigate (.channels "available")) [
      span "nyc-add-plus" "+",
      .text "Add channels"
    ] [idAttr "add-channels-btn"],
    div "nyc-sidebar-section-label nyc-sidebar-dm-header" [
      .text "Direct messages",
      if totalDmUnreads > 0 then span "nyc-unread-count" (toString totalDmUnreads) else .fragment []
    ],
    .keyed "sidebar-dms" (dms.toList.map fun d =>
      let key := Util.dmKey d.userIds
      let isActive := activeDmKey == some key
      let unread := State.dmUnreadCount model d.userIds
      let classes := "nyc-sidebar-row" ++ (if isActive then " is-active" else "") ++ (if unread > 0 then " is-unread" else "")
      let dmMark :=
        if d.userIds.size >= 2 then
          el "span" [cls "nyc-dm-marker nyc-dm-marker-group"] [] [iconGroupDots]
        else
          let uid := d.userIds[0]?.getD model.selfUserId
          let st := State.userPresenceStatus model uid
          el "span" [cls s!"nyc-dm-marker nyc-dm-presence-{st}"] [] []
      (key, btn classes (.navigate (.dm d.userIds)) [
        dmMark,
        span "nyc-sidebar-row-name" (State.dmLabel model d.userIds),
        if unread > 0 then span "nyc-unread-count" (toString unread) else .fragment []
      ]))
  ]

private def viewLeftSidebar (model : Model) : Html Msg :=
  let inDms := model.railTab == .dms
  el "aside" [idAttr "left-sidebar", cls "nyc-sidebar", attr "aria-label" "Conversations"] [] [
    div "nyc-sidebar-header" [
      el "img" [cls "nyc-brand-mobile-logo", attr "src" "/static/images/nyc-lean/mark.svg", attr "alt" ""] [] [],
      span "nyc-brand-name" (if inDms then "Direct messages" else model.realmName),
      btn ("slack-new-message-button" ++ if model.newMessageActive then " is-active" else "")
        .openNewMessage [iconCompose]
        [idAttr "new-message-btn", attr "title" "New message", attr "aria-label" "New message"],
      div "nyc-mobile-account-wrap" [
        btn ("nyc-mobile-account-btn" ++ if model.accountMenuAnchor == some .mobile then " is-open" else "")
          (.toggleAccountMenu .mobile) [
          userAvatar model model.selfUserId model.selfFullName "nyc-avatar-topbar nyc-avatar-round",
          el "span" [cls "nyc-avatar-status-dot", attr "aria-hidden" "true"] [] []
        ] [idAttr "mobile-account-btn", attr "aria-label" s!"Account menu · {model.selfFullName}",
           attr "aria-haspopup" "menu",
           attr "aria-expanded" (if model.accountMenuAnchor == some .mobile then "true" else "false")] true,
        if model.accountMenuAnchor == some .mobile then
          viewAccountPopover model "nyc-popover-right"
        else .fragment []
      ]
    ],
    div ("nyc-sidebar-filter" ++ if inDms then " is-dm-filter" else "") [
      if inDms then
        Forms.textInput {
          identity := "dm-filter"
          state := model.dmFilter
          handle := some ∘ .dmFilterInput
        } [idAttr "dm-filter-input", cls "slack-dm-list-filter", attr "type" "search",
           attr "placeholder" "Find a DM…", attr "aria-label" "Find a DM"]
      else
        div "nyc-sidebar-search-wrap" [
          el "span" [cls "nyc-sidebar-search-icon"] [] [iconSearch],
          Forms.textInput {
            identity := "sidebar-filter"
            state := model.sidebarFilter
            handle := some ∘ .sidebarFilterInput
          } [idAttr "sidebar-filter-input", attr "type" "search",
             attr "placeholder" "Find a conversation...", attr "aria-label" "Find a conversation"]
        ]
    ],
    if inDms then viewDmSidebarList model else viewHomeSidebarList model
  ]

-- Message Row (shared between Main Feed and Thread Panel)
private def viewMessageRow (model : Model) (msg : Message) (showSender : Bool) (inThread : Bool)
    (summary? : Option ThreadSummary) (isOpenThreadRoot : Bool) : Html Msg :=
  let reactions := Util.groupReactions msg.reactions model.selfUserId
  let starred := State.isMessageStarred model msg.id
  let isMentioned := msg.flags.contains "mentioned" || msg.flags.contains "wildcard_mentioned"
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
  let timeText := Util.formatTime msg.timestamp model.tzOffsetMinutes
  let rowClasses := "nyc-message-row" ++
    (if showSender then " has-sender" else "") ++
    (if isMentioned && !inThread then " is-mentioned" else "") ++
    (if isOpenThreadRoot then " slack-open-thread-root" else "") ++
    (if isMenuOpen then " has-open-menu" else "")
  let scopePrefix := if inThread then "thread" else "feed"
  div rowClasses [
    -- Avatar / hover timestamp gutter
    div "nyc-msg-avatar-col" [
      if showSender then
        let url := State.userAvatarUrl model msg.senderId
        let effectiveUrl := if url.isEmpty then msg.avatarUrl else url
        avatarEl msg.senderId msg.senderFullName effectiveUrl
      else span "nyc-msg-hover-time" timeText
    ],
    -- Sender header
    if showSender then
      div "nyc-msg-header" [
        span "nyc-msg-sender" msg.senderFullName,
        span "nyc-msg-time" timeText,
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
    -- Reactions (reactor names when 1-2 reactors, count when 3+, Google sprite emojis)
    if !reactions.isEmpty then
      div "nyc-reactions" [
        .keyed s!"{scopePrefix}-rx-{msg.id}" (reactions.toList.map fun g =>
          let key := s!"{g.emojiCode}:{g.reactionType}"
          let who := String.intercalate ", " (g.userIds.toList.map (State.userName model))
          let displayLabel := if g.userIds.size <= 2 then who else toString g.userIds.size
          (key, btn ("nyc-reaction-pill" ++ if g.reacted then " is-reacted" else "")
            (.toggleReaction msg.id g.emojiName g.emojiCode g.reactionType)
            [emojiSpan g.emojiName g.emojiCode, span "nyc-reaction-count" displayLabel]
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
          (s.replierIds.toList.map fun uid => userAvatar model uid "" "nyc-avatar-sm"),
        span "slack-thread-summary-count" label,
        if s.unreadCount > 0 then span "slack-thread-summary-unread" s!"{s.unreadCount} new" else .fragment [],
        span "slack-thread-summary-view" "View thread ›"
      ] [attr "data-thread-topic" s.topic],
    -- Floating hover action toolbar (matching NYC Lean order: 🎉 👍 🙂 | ✎ ☺ 💬 ⋮ ☆)
    div "nyc-hover-actions" ([
      .fragment (Util.quickReactions.toList.map fun (ename, ecode, _) =>
        btn "nyc-action-btn" (.toggleReaction msg.id ename ecode "unicode_emoji") [emojiSpan ename ecode]
          [attr "title" s!"React with :{ename}:", attr "aria-label" s!"React {ename}"] true)
    ] ++ (if canEdit then [
      btn "nyc-action-btn" (.startEditMessage msg.id inThread false) [iconEdit]
        [attr "title" "Edit message", attr "aria-label" "Edit message"] true
    ] else []) ++ [
      btn "nyc-action-btn" (.openEmojiPicker msg.id inThread) [iconSmile]
        [attr "title" "Add reaction", attr "aria-label" "Add reaction"] true
    ] ++ (if !inThread && msg.msgType == "stream" then [
      btn "nyc-action-btn" (.replyInThread msg.id) [iconThread]
        [attr "title" "Reply in thread", attr "aria-label" "Reply in thread", attr "data-action" "reply-in-thread"] true
    ] else []) ++ [
      btn "nyc-action-btn" (.toggleActionMenu msg.id inThread) [iconMoreVert]
        [attr "title" "More actions", attr "aria-label" "More actions", attr "data-action" "more-actions"] true,
      btn ("nyc-action-btn" ++ if starred then " is-starred" else "") (.toggleStar msg.id)
        [if starred then iconStarFilled else iconStar]
        [attr "title" (if starred then "Unstar message" else "Star message"), attr "aria-label" "Star message"] true,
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
  ] [attr "data-message-id" (toString msg.id), attr "tabindex" "-1"]

-- Composer Box (Main or Thread, matching reference split-toolbar & thread card layouts)
private def viewComposer (model : Model) (target identitySuffix placeholder : String)
    (state : Forms.EditingState) (fileState : Forms.EditingState) (sending : Bool) (errText : String)
    (onInput : Forms.Input → Msg) (onFiles : Forms.Input → Msg) (onFormat : String → Msg)
    (onSend : Msg) (insideFooter : List (Html Msg) := []) (showPreview : Bool := false) : Html Msg :=
  let isMain := target == "main"
  let inputId := if isMain then "main-compose-input" else "thread-compose-input"
  let sendId := if isMain then "main-send-btn" else "thread-send-btn"
  let fileId := if isMain then "main-file-upload" else "thread-file-upload"
  let textVal := editingText state
  let canSend := !sending && !(Util.trimStr textVal).isEmpty
  let modifiers : List Immediate.FieldTest := if model.enterSends then []
    else [.any [.equals .controlKey "true", .equals .metaKey "true"]]
  let keyDownSend : EventBinding Msg := {
    eventType := .keyDown
    -- The browser must cancel the textarea edit synchronously, before Wasm
    -- dispatches the send. Shift+Enter and IME confirmation remain native.
    immediate := .rules [.make .preventDefault (fun _ => none) {
      all := [.equals .key "Enter", .equals .composing "false", .equals .shiftKey "false"] ++ modifiers }]
    handle := fun ev =>
      if ev.key == "Enter" && !ev.composing && !ev.modifiers.shiftKey &&
          (model.enterSends || ev.modifiers.controlKey || ev.modifiers.metaKey) then
        some onSend
      else none
  }
  let fmtButtons : List (Html Msg) :=
    if isMain then [
      btn "nyc-fmt-btn" (onFormat "link") [iconLink] [attr "title" "Add link", attr "aria-label" "Add link"],
      btn "nyc-fmt-btn" (onFormat "bold") [iconBold] [attr "title" "Bold", attr "aria-label" "Bold"],
      btn "nyc-fmt-btn" (onFormat "italic") [iconItalic] [attr "title" "Italic", attr "aria-label" "Italic"],
      btn "nyc-fmt-btn" (onFormat "strike") [iconStrike] [attr "title" "Strikethrough", attr "aria-label" "Strikethrough"],
      span "nyc-fmt-sep" "",
      btn "nyc-fmt-btn" (onFormat "ul") [iconUl] [attr "title" "Bulleted list", attr "aria-label" "Bulleted list"],
      btn "nyc-fmt-btn" (onFormat "ol") [iconOl] [attr "title" "Numbered list", attr "aria-label" "Numbered list"],
      span "nyc-fmt-sep" "",
      btn "nyc-fmt-btn" (onFormat "quote") [iconQuote] [attr "title" "Quote", attr "aria-label" "Quote"],
      btn "nyc-fmt-btn" (onFormat "codeblock") [iconCodeBlock] [attr "title" "Code block", attr "aria-label" "Code block"],
      btn "nyc-fmt-btn" (onFormat "code") [iconCode] [attr "title" "Inline code", attr "aria-label" "Inline code"],
      btn ("nyc-fmt-btn" ++ if model.composerPreview.isSome then " is-active" else "")
        .toggleComposerPreview [iconPreview] [attr "title" "Preview message", attr "aria-label" "Preview message"],
      btn "nyc-fmt-btn" .openHelpModal [iconQuestion] [attr "title" "Formatting help", attr "aria-label" "Formatting help"]
    ] else [
      btn "nyc-fmt-btn" (onFormat "bold") [iconBold] [attr "title" "Bold", attr "aria-label" "Bold"],
      btn "nyc-fmt-btn" (onFormat "italic") [iconItalic] [attr "title" "Italic", attr "aria-label" "Italic"],
      btn "nyc-fmt-btn" (onFormat "strike") [iconStrike] [attr "title" "Strikethrough", attr "aria-label" "Strikethrough"],
      btn "nyc-fmt-btn" (onFormat "link") [iconLink] [attr "title" "Link", attr "aria-label" "Link"],
      btn "nyc-fmt-btn" (onFormat "ol") [iconOl] [attr "title" "Numbered list", attr "aria-label" "Numbered list"],
      btn "nyc-fmt-btn" (onFormat "ul") [iconUl] [attr "title" "Bulleted list", attr "aria-label" "Bulleted list"],
      btn "nyc-fmt-btn" (onFormat "quote") [iconQuote] [attr "title" "Quote", attr "aria-label" "Quote"],
      btn "nyc-fmt-btn" (onFormat "code") [iconCode] [attr "title" "Code", attr "aria-label" "Code"]
    ]
  div ("nyc-compose-wrap" ++ if isMain then " is-main" else " is-thread") [
    -- @Mention picker popover
    if model.mentionPickerTarget == some target then
      div "nyc-picker-popover" (
        (model.users.filter (·.isActive)).toList.map fun u =>
          btn "nyc-popover-item" (.insertMention target u) [
            avatarEl u.id u.fullName u.avatarUrl "nyc-avatar-xs",
            .text u.fullName
          ] [] true
      )
    else .fragment [],
    -- Emoji insertion picker popover
    if model.emojiInsertTarget == some target then
      div "nyc-picker-popover" [
        div "nyc-emoji-grid" (
          Util.emojiCatalog.toList.map fun (ename, ecode, _) =>
            btn "nyc-emoji-cell" (.insertEmoji target ename) [emojiSpan ename ecode] [attr "title" s!":{ename}:"] true
        )
      ]
    else .fragment [],
    if !errText.isEmpty then div "nyc-compose-error" [.text errText] else .fragment [],
    div ("nyc-compose-card" ++ if isMain then "" else " slack-thread-form") [
      -- Top formatting toolbar
      div ("nyc-compose-format-bar" ++ if isMain then "" else " slack-thread-formatting") fmtButtons,
      -- Textarea with Enter-to-send handler on wrapper
      div "" [
        Forms.textArea {
          -- Each conversation has its own edit history and observation serial.
          identity := inputId ++ identitySuffix
          state
          handle := some ∘ onInput
        } [idAttr inputId, cls ("nyc-compose-textarea" ++ if isMain then "" else " slack-thread-textarea"),
           attr "rows" (if isMain then "2" else "1"),
           attr "placeholder" placeholder, attr "aria-label" placeholder]
      ] [] [keyDownSend],
      -- Optional markdown preview
      if showPreview then
        match model.composerPreview with
        | some html => div "nyc-compose-preview" [rawContent "compose-preview" html]
        | none => .fragment []
      else .fragment [],
      -- Optional inside-form footer (e.g., "Also send to #general" checkbox in thread form)
      .fragment insideFooter,
      -- Hidden file input
      Forms.fileInput {
        identity := fileId
        state := fileState
        handle := some ∘ onFiles
      } [idAttr fileId, cls "nyc-hidden-file-input", boolAttr "multiple" true],
      -- Bottom action bar
      div "nyc-compose-bottom-bar" ([
        btn "nyc-attach-btn" (.triggerUpload target) [iconPlus]
          [attr "title" (if !model.uploading.isEmpty then "Uploading…" else "Upload files"), attr "aria-label" "Upload files"],
        btn "nyc-fmt-btn" (.toggleEmojiInsert target) [iconSmile] [attr "title" "Add emoji", attr "aria-label" "Add emoji"] true,
        btn "nyc-fmt-btn nyc-desktop-only-btn" (.openScheduleModal (!isMain)) [iconClock]
          [attr "title" "Schedule send", attr "aria-label" "Schedule send", attr "data-action" "schedule-send",
           boolAttr "disabled" (sending || (!isMain && model.threadPanel.any (·.alsoSendToChannel)))]
      ] ++ (if isMain then [
        btn "nyc-fmt-btn nyc-desktop-only-btn" .saveCurrentDraft [iconDrafts]
          [idAttr "save-draft-btn", attr "title" "Save draft", attr "aria-label" "Save draft", boolAttr "disabled" sending],
        btn "nyc-fmt-btn nyc-desktop-only-btn" (.toggleMentionPicker target) [iconAt]
          [attr "title" "Mention someone", attr "aria-label" "Mention someone"] true
      ] else [
        btn "nyc-fmt-btn" (.toggleMentionPicker target) [iconAt]
          [attr "title" "Mention someone", attr "aria-label" "Mention someone"] true
      ]) ++ [
        div "nyc-compose-send-group" ([
          btn "nyc-send-btn" onSend [iconSendFilled]
            [idAttr sendId, boolAttr "disabled" (!canSend), attr "title" "Send", attr "aria-label" "Send"]
        ] ++ (if isMain then [
          btn "nyc-fmt-btn nyc-send-more-btn" .openHelpModal [iconMoreVert]
            [attr "title" "Send options", attr "aria-label" "Send options"]
        ] else []))
      ])
    ]
  ]

-- New Message "To:" Bar
private def viewNewMessageBar (model : Model) (isEmpty : Bool) : Html Msg :=
  let query := editingText model.newMessageInput
  let suggestions := State.newMessageSuggestions model query
  let inputKeyDown : EventBinding Msg := {
    eventType := .keyDown
    handle := fun ev =>
      if ev.key == "Escape" then some .closeNewMessage
      else if ev.key == "Enter" && !ev.composing then some .pickFirstNewMessageSuggestion
      else none
  }
  div ("slack-new-message-bar" ++ if isEmpty then " is-empty" else "") [
    div "slack-new-message-to-row" [
      span "slack-new-message-to-label" "To:",
      .fragment (model.newMessageRecipients.toList.map fun uid =>
        div "slack-new-message-recipient" [
          userAvatar model uid "" "nyc-avatar-xs",
          .text (State.userName model uid),
          btn "slack-new-message-recipient-remove" (.removeNewMessageRecipient uid) [.text "×"]
            [attr "aria-label" "Remove recipient"]
        ]),
      div "slack-new-message-input-wrap" [
        Forms.textInput {
          identity := "slack-new-message-input"
          state := model.newMessageInput
          handle := some ∘ .newMessageInput
        } [idAttr "slack-new-message-input", cls "slack-new-message-input",
           attr "placeholder" "#a-channel or @somebody", attr "aria-label" "New message recipient"]
      ] [] [inputKeyDown]
    ],
    if !suggestions.isEmpty then
      div "slack-new-message-suggestions" (suggestions.toList.zipIdx.map fun (item, idx) =>
        let rowCls := "slack-new-message-suggestion" ++ (if idx == 0 then " is-highlighted" else "")
        match item with
        | .channel ch =>
          btn rowCls (.pickNewMessageChannel ch.id) [
            el "span" [cls "slack-new-message-suggestion-mark"] []
              [if ch.isPrivate then iconLock else .text "#"],
            span "slack-new-message-suggestion-name" ch.name,
            span "slack-new-message-suggestion-hint" "Enter"
          ]
        | .user u =>
          btn rowCls (.addNewMessageRecipient u.id) [
            avatarEl u.id u.fullName u.avatarUrl "nyc-avatar-xs",
            span "slack-new-message-suggestion-name" u.fullName,
            span "slack-new-message-suggestion-hint" "Enter"
          ])
    else div "slack-new-message-suggestions" [
      div "slack-new-message-no-suggestions" [.text "No matches"]
    ]
  ] [idAttr "slack-new-message-bar"]

-- Middle Conversation Feed
private def viewConversationFeed (model : Model) : Html Msg :=
  let visible := State.visibleFeedMessages model
  let showContext := match model.route with
    | .near _ | .mentions | .saved | .search _ => true
    | _ => false
  let openThreadRootId : Option Nat := model.threadPanel.bind fun tp =>
    tp.rootMessageId.or (tp.messages[0]?.map (·.id))
  let channelIntro : Html Msg := match model.route with
    | .channel sid _ =>
      if model.feedFoundOldest then
        match State.findChannel model sid with
        | some ch =>
          let creatorName? := ch.creatorId.map (State.userName model)
          let dateStr := Util.formatLongDate ch.dateCreated model.tzOffsetMinutes
          let introText : List (Html Msg) :=
            match creatorName? with
            | some cname =>
              if !dateStr.isEmpty then [
                el "strong" [] [] [.text cname],
                .text s!" created this channel on {dateStr}. This is the very beginning of the ",
                el "strong" [] [] [.text s!"# {ch.name}"],
                .text " channel."
              ] else [
                .text "This is the very beginning of the ",
                el "strong" [] [] [.text s!"# {ch.name}"],
                .text " channel."
              ]
            | none => [
              .text "This is the very beginning of the ",
              el "strong" [] [] [.text s!"# {ch.name}"],
              .text " channel."
            ]
          div "slack-channel-intro" [
            el "h2" [cls "slack-channel-intro-name"] [] [.text s!"# {ch.name}"],
            el "p" [cls "slack-channel-intro-text"] [] introText,
            if !ch.description.isEmpty then
              div "slack-channel-intro-description" [.text ch.description]
            else .fragment []
          ]
        | none => .fragment []
      else .fragment []
    | _ => .fragment []
  let rows : List (String × Html Msg) := Id.run do
    let mut acc : List (String × Html Msg) := []
    let newer := ("newer", div "nyc-load-older" [
      btn "nyc-btn-subtle" .loadNewerHistory
        [.text (if model.feedLoad == .newer then "Loading…" else "Load newer messages")]
        [boolAttr "disabled" model.feedLoading]
    ])
    let mut gap := if model.feedFoundNewest then none else model.newestHistoryAnchor
    let mut prevDay : Option Nat := none
    let mut prevSender : Option Nat := none
    let mut prevTs : Nat := 0
    let mut prevHadSummary : Bool := false
    for msg in visible do
      -- Keep the gap visible before any out-of-order live deliveries.
      if gap.any (· < msg.id) then
        acc := newer :: acc
        gap := none
        prevSender := none
      let dKey := Util.dayKey msg.timestamp model.tzOffsetMinutes
      let showDivider := match prevDay with
        | some pd => pd != dKey
        | none => false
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
              btn "" (.navigate (.channel sid (some msg.id))) [.text s!"# {chName}"],
              if !model.isEmptyTopic msg.subject then
                .fragment [.text " › ", btn "" (.openThread sid msg.subject (some msg.id)) [.text msg.subject]]
              else .fragment []
            ]
          | none =>
            let dmIds := Util.normalizeDmIds model.selfUserId msg.dmUserIds
            div "nyc-msg-context" [
              btn "" (.navigate (.dm dmIds)) [.text s!"DM · {State.dmLabel model dmIds}"]
            ]
        else .fragment []
      let itemNode := .fragment [
        if showDivider then
          div "nyc-date-divider" [span "nyc-date-pill" (Util.formatDateDivider msg.timestamp model.tzOffsetMinutes)]
        else .fragment [],
        contextBar,
        viewMessageRow model msg needSender false summary? isOpenRoot
      ]
      acc := (toString msg.id, itemNode) :: acc
      prevDay := some dKey
      prevSender := some msg.senderId
      prevTs := msg.timestamp
      prevHadSummary := summary?.isSome
    if gap.isSome then acc := newer :: acc
    return acc.reverse
  div "nyc-feed" [
    if !model.feedFoundOldest && model.feedHistoryAnchor.isSome then
      div "nyc-load-older" [
        btn "nyc-btn-subtle" .loadOlderFeed
          [.text (if model.feedLoad == .older then "Loading…" else "Load earlier messages")]
          [boolAttr "disabled" model.feedLoading]
      ]
    else .fragment [],
    channelIntro,
    if !model.feedError.isEmpty then
      div "nyc-load-older" [span "nyc-compose-error" model.feedError]
    else .fragment [],
    if model.feedLoading && rows.isEmpty then
      div "nyc-load-older" [span "nyc-card-meta" "Loading messages…"]
    else if rows.isEmpty && model.feedError.isEmpty then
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
        span "slack-thread-channel" s!"# {chName}"
      ],
      btn "slack-thread-close" .closeThread [iconClose] [idAttr "thread-close-btn", attr "aria-label" "Close thread"]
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
    viewComposer model "thread" s!"#{tp.panelId}" "Reply to thread…" tp.composer tp.fileInput tp.sending tp.error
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
      btn "slack-thread-close" .toggleRightSidebar [iconClose] [attr "aria-label" "Close members"]
    ],
    div "nyc-right-list" (sorted.toList.map fun (u : UserProfile) =>
      let st := State.userPresenceStatus model u.id
      let dotCls := s!"nyc-presence-dot nyc-presence-{st}"
      let statusTxt := ((State.userStatusText model u.id).map UserStatus.statusText).getD ""
      btn "nyc-member-row" (.navigate (.dm #[u.id])) [
        el "span" [cls dotCls, attr "title" st] [] [],
        avatarEl u.id u.fullName u.avatarUrl "nyc-avatar-sm",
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
        let memberLabel := if ch.memberCount == 1 then "1 member" else s!"{ch.memberCount} members"
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text ((if ch.isPrivate then "🔒 " else "# ") ++ ch.name)],
            div "nyc-card-meta" [.text (if ch.description.isEmpty then memberLabel else s!"{ch.description} · {memberLabel}")]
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

private def deliveryStatus (failed : Bool) : Html Msg :=
  if failed then span "nyc-compose-error" "Delivery failed" else span "nyc-card-meta" "Pending"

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
            div "nyc-card-title" [.text s!"{targetName} · {Util.formatShortDateTime sm.scheduledDeliveryTimestamp model.tzOffsetMinutes}"],
            deliveryStatus sm.failed,
            div "nyc-card-meta" [.text sm.content]
          ],
          btn "nyc-btn-subtle" (.deleteScheduled sm.id) [.text (if sm.failed then "Remove" else "Cancel")]
        ]),
    el "h3" [attr "style" "margin-top:24px"] [] [.text s!"Reminders ({model.reminders.size})"],
    if model.reminders.isEmpty then
      div "nyc-card" [span "nyc-card-meta" "No reminders scheduled."]
    else
      .fragment (model.reminders.toList.map fun r =>
        div "nyc-card" [
          div "" [
            div "nyc-card-title" [.text (Util.formatShortDateTime r.scheduledDeliveryTimestamp model.tzOffsetMinutes)],
            deliveryStatus r.failed,
            div "nyc-card-meta" [.text r.content]
          ],
          btn "nyc-btn-subtle" (.deleteReminder r.id) [.text "Remove"]
        ])
  ]

private def viewSettingsPage (model : Model) : Html Msg :=
  let googleId? := State.googleIdentity? model
  let googleGrant? := State.googleGrant? model
  let selfAvatar := State.userAvatarUrl model model.selfUserId
  let roleLabel? := State.selfRoleLabel model
  let showConnectedAccounts := model.oauthStatus.googleEnabled || !model.oauthStatus.identities.isEmpty
  div "nyc-page-scroll" ([
    if !model.settingsMessage.isEmpty then
      div "nyc-card" [.text model.settingsMessage]
    else .fragment [],
    div "nyc-card nyc-card-stack" [
      div "nyc-settings-profile-hero" [
        avatarEl model.selfUserId model.selfFullName selfAvatar "nyc-avatar-xl nyc-avatar-round",
        div "nyc-settings-profile-meta" [
          div "nyc-account-name-row" ([
            span "nyc-settings-profile-name" model.selfFullName
          ] ++ match roleLabel? with
            | some roleLbl => [span "nyc-role-pill" roleLbl]
            | none => []),
          div "nyc-card-meta" [.text model.selfEmail],
          match googleId? with
          | some _ =>
            div "nyc-provider-pill" [
              iconGoogle 12,
              span "" (if model.hasPassword then "Google account connected" else "Signed in with Google")
            ]
          | none => .fragment []
        ]
      ],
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
    ]
  ] ++ (if showConnectedAccounts then [
    div "nyc-card nyc-card-stack" ([
      div "nyc-card-title" [.text "Connected accounts"],
      div "nyc-oauth-row" [
        div "nyc-oauth-provider-info" [
          el "span" [cls "nyc-oauth-emblem"] [] [iconGoogle 20],
          div "" [
            div "nyc-oauth-provider-title" [
              .text "Google",
              match googleId? with
              | some _ => span "nyc-status-pill is-connected" "Connected"
              | none => span "nyc-status-pill" "Not connected"
            ],
            div "nyc-card-meta" [.text (match googleId? with
              | some ext =>
                let linkedDate := if ext.linkedAt > 0 then
                  s!" · Linked {Util.formatLongDate ext.linkedAt model.tzOffsetMinutes}"
                else ""
                s!"{ext.email}{linkedDate}"
              | none => s!"Connect a Google account verified for {model.selfEmail}.")]
          ]
        ]
      ]
    ] ++ (match googleGrant? with
      | some grant =>
        [div "nyc-oauth-scopes-row" ([
          span "nyc-card-meta" "Granted scopes:"
        ] ++ (grant.scopes.toList.map fun s => span "nyc-scope-pill" s))]
      | none => []) ++ [
      div "nyc-oauth-actions" (match googleId? with
        | some ext => [
            btn "nyc-btn-subtle nyc-btn-icon" (.startGoogleAuth "/#settings" (some ext.email)) [
              iconRefresh, .text "Sync profile from Google"
            ] [idAttr "sync-google-profile-btn"],
            btn "nyc-btn-subtle nyc-btn-icon" (.startGoogleAuth "/" none) [
              iconSwitchAccount, .text "Switch account"
            ],
            el "a" [cls "nyc-btn-subtle nyc-btn-icon nyc-btn-link",
              attr "href" "https://myaccount.google.com",
              attr "target" "_blank", attr "rel" "noopener noreferrer"] [] [
              .text "Manage Google Account", iconExternal
            ]
          ] ++ (if googleGrant?.isSome then [
            btn "nyc-btn-subtle is-danger-outline" .revokeGoogleGrant
              [.text (if model.revokingGoogle then "Revoking…" else "Revoke OAuth token")]
              [idAttr "revoke-google-btn", boolAttr "disabled" model.revokingGoogle]
          ] else if model.oauthStatus.googleEnabled then [
            btn "nyc-btn-subtle is-danger-outline" .linkGoogleAccount [.text "Replace linked Google account"]
              [idAttr "replace-google-btn"],
            span "nyc-card-meta" s!"Use a Google account verified for {model.selfEmail}."
          ] else [])
        | none => [
            btn "nyc-btn-primary nyc-btn-icon" .linkGoogleAccount [
              iconGoogle 14, .text "Connect Google account"
            ] [idAttr "connect-google-btn"]
          ])
    ]) [idAttr "settings-connected-accounts"]
  ] else []) ++ [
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
    if model.hasPassword then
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
    else
      div "nyc-card nyc-card-stack" [
        div "nyc-card-title nyc-title-with-icon" [iconShield, .text "Sign-in & security"],
        div "nyc-card-meta" [.text "Your account uses Google OAuth sign-in with no local password. Manage your password, passkeys, and 2-Step Verification in your Google Account."],
        div "nyc-oauth-actions" [
          el "a" [cls "nyc-btn-subtle nyc-btn-icon nyc-btn-link",
            attr "href" "https://myaccount.google.com/security",
            attr "target" "_blank", attr "rel" "noopener noreferrer"] [] [
            .text "Google Security settings", iconExternal
          ]
        ]
      ] [idAttr "settings-oauth-security"]
  ])

-- Modals
private def viewModal (model : Model) : Html Msg :=
  let wrap (title : String) (body : List (Html Msg)) (actions : List (Html Msg)) : Html Msg :=
    div "nyc-modal-backdrop" [
      div "nyc-modal" ([
        div "nyc-modal-header" [
          el "h2" [] [] [.text title],
          btn "slack-thread-close" .closeModal [iconClose] [attr "aria-label" "Close"]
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
        el "label" [attr "for" "move-topic-input"] [] [.text s!"Thread topic (leave empty for {model.emptyTopicDisplayName})"],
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
  | .scheduleMessage submitted delayMin err =>
    let channelName (sid : Nat) :=
      (State.findChannel model sid).map (fun c => s!"#{c.name}") |>.getD s!"Channel {sid}"
    let destination := match submitted.route with
      | .dm ids => State.dmHeaderLabel model ids
      | .channel sid _ => channelName sid
      | .topic sid topic _ => s!"{channelName sid} › {topic}"
      | _ => ""
    wrap "Schedule message" [
      if !err.isEmpty then div "nyc-compose-error" [.text err] else .fragment [],
      div "nyc-card-meta" [.text s!"Send to {destination}"],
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
        div "nyc-member-row" [userAvatar model uid "" "nyc-avatar-sm", .text (State.userName model uid)])
    ] [btn "nyc-btn-primary" .closeModal [.text "Done"]]
  | .emojiPicker msgId _ =>
    wrap "Add reaction" [
      div "nyc-emoji-grid" (Util.emojiCatalog.toList.map fun (ename, ecode, _) =>
        btn "nyc-emoji-cell" (.toggleReaction msgId ename ecode "unicode_emoji") [emojiSpan ename ecode] [attr "title" s!":{ename}:"])
    ] [btn "nyc-btn-subtle" .closeModal [.text "Close"]]
  | .deleteConfirm msgId =>
    wrap "Delete message?" [
      div "nyc-card-meta" [.text "This message will be permanently removed for everyone in the conversation."]
    ] [
      btn "nyc-btn-subtle" .closeModal [.text "Cancel"],
      btn "nyc-btn-danger" (.confirmDeleteMessage msgId) [.text "Delete"] [idAttr "confirm-delete-btn"]
    ]
  | .help =>
    wrap s!"{model.realmName} shortcuts" [
      div "nyc-card-meta" [.text "⌘K / Ctrl+K or / — Focus search"],
      div "nyc-card-meta" [.text "Enter — Send message (Shift+Enter for newline)"],
      div "nyc-card-meta" [.text "Esc — Close open thread, modal, or menu"],
      div "nyc-card-meta" [.text "Click Reply in thread on any channel message to start or open a Slack-style thread."]
    ] [btn "nyc-btn-primary" .closeModal [.text "Got it"]]

-- Middle Pane Header + Content
private def viewMainPane (model : Model) : Html Msg :=
  let newMsgEmpty := model.newMessageActive && model.newMessageRecipients.isEmpty
  let (titleNodes, desc, chActions?) : List (Html Msg) × String × Option Channel :=
    if newMsgEmpty then
      ([.text "New message"], "", none)
    else match model.route with
      | .channel sid _ =>
        match State.findChannel model sid with
        | some ch =>
          let prefixNode := if ch.isPrivate then
            el "span" [cls "nyc-header-hash"] [] [iconLock]
          else
            span "nyc-header-hash" "#"
          ([prefixNode, .text ch.name], ch.description, some ch)
        | none => ([span "nyc-header-hash" "#", .text "channel"], "", none)
      | .topic sid topic _ =>
        let chName := ((State.findChannel model sid).map Channel.name).getD "channel"
        ([span "nyc-header-hash" "#", .text s!"{chName} › {topic}"], "", State.findChannel model sid)
      | .dm ids =>
        let dmIcon := el "span" [cls "nyc-header-dm-icon"] []
          [if ids.size >= 2 then iconGroupHeader else iconUserHeader]
        ([dmIcon, .text (State.dmHeaderLabel model ids)], "", none)
      | .near _ => ([.text "Message context"], "", none)
      | .mentions => ([.text "Activity"], "", none)
      | .saved => ([.text "Saved"], "", none)
      | .search q => ([.text "Search results"], s!"Query: {q}", none)
      | .drafts => ([.text "Drafts & Scheduled"], "", none)
      | .channels _ => ([.text "Channels"], "Browse or create channels", none)
      | .settings => ([.text "Settings"], model.selfEmail, none)
  let showComposer :=
    if newMsgEmpty then false
    else model.newMessageActive || match model.route with
      | .channel _ _ | .topic _ _ _ | .dm _ => true
      | _ => false
  let composePlaceholder :=
    if model.newMessageActive && !model.newMessageRecipients.isEmpty then
      s!"Message {State.dmHeaderLabel model model.newMessageRecipients}"
    else match model.route with
      | .channel sid _ => s!"Message #{((State.findChannel model sid).map Channel.name).getD "channel"}"
      | .topic sid t _ => s!"Reply to #{((State.findChannel model sid).map Channel.name).getD "channel"} › {t}"
      | .dm ids => s!"Message {State.dmHeaderLabel model ids}"
      | _ => "Write a message…"
  let typingTarget := match model.route with
    | .channel sid _ => s!"stream:{sid}:"
    | .topic sid t _ => s!"stream:{sid}:{model.topicKey t}"
    | .dm ids => s!"dm:{Util.dmKey ids}"
    | _ => ""
  let typingTxt := if typingTarget.isEmpty then none else State.currentTypingText model typingTarget
  let hasAnyUnreads := State.totalAllUnreads model > 0
  el "main" [cls "nyc-main"] [] [
    -- View Header (49px)
    div "nyc-view-header" [
      btn ("nyc-mobile-back-btn" ++ if hasAnyUnreads then " has-unreads" else "")
        .toggleMobileSidebar [iconBack] [attr "aria-label" "Conversations"],
      div "nyc-view-title-group" [
        el "h1" [cls "nyc-view-title"] [] titleNodes,
        if !desc.isEmpty then span "nyc-view-desc" desc else .fragment []
      ],
      match chActions? with
      | some ch =>
        div "slack-header-actions" [
          btn ("slack-header-btn" ++ if model.rightSidebarOpen then " is-active" else "")
            .toggleRightSidebar [iconUsers, .text (toString ch.memberCount)]
            [idAttr "members-toggle-btn", attr "title" "Toggle member list"],
          btn "slack-header-btn" (.openChannelSettings ch.id) [iconBell]
            [idAttr "channel-settings-btn", attr "title" "Channel settings & notifications", attr "aria-label" "Channel settings"]
        ]
      | none => .fragment []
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
    if model.newMessageActive then viewNewMessageBar model newMsgEmpty else .fragment [],
    -- Main body (hidden when New Message has no recipients yet, matching reference)
    if newMsgEmpty then .fragment []
    else match model.route with
      | .channels tab => viewChannelsPage model tab
      | .drafts => viewDraftsPage model
      | .settings => viewSettingsPage model
      | _ => viewConversationFeed model,
    -- Typing bar + Always-open composer
    if showComposer then
      .fragment [
        match typingTxt with
        | some t => div "nyc-typing-bar" [.text t]
        | none => .fragment [],
        viewComposer model "main" (Util.routeHash model.composerRoute #[]) composePlaceholder
          model.composer model.composerFileInput model.composerSending model.composerError
          .composerInput .composerFilesInput .composerFormat .sendMainMessage [] true
      ]
    else .fragment []
  ]

def view (_ : Unit) (model : Model) : Html Msg :=
  if !model.bootstrapped then
    div "nyc-splash" [
      div "nyc-splash-card" [
        el "img" [attr "src" "/static/images/nyc-lean/logo.svg", attr "alt" "Lean Chat in Lean"] [] [],
        el "h1" [cls "nyc-splash-title"] [] [.text "Lean Chat in Lean"],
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
    let isMobileActivity := model.route == .mentions
    let newMsgEmpty := model.newMessageActive && model.newMessageRecipients.isEmpty
    let shellCls := "nyc-shell" ++
      (if model.mobileShowSidebar then " mobile-sidebar-open" else "") ++
      (if isMobileActivity then " mobile-activity" else "") ++
      (if model.mobileSearchOpen then " mobile-search-open" else "") ++
      (if model.threadPanel.isSome then " slack-thread-open" else "") ++
      (if newMsgEmpty then " slack-new-message-empty" else "")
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
      btn "nyc-mobile-fab" .openNewMessage [iconPlus] [attr "aria-label" "New message"],
      viewModal model
    ] [idAttr "nyc-app"] [onClick .closePopovers]

end LipWeb.View
