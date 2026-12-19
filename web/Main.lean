import Browser.Application.Model
import LipWeb.Api
import LipWeb.Model
import LipWeb.Msg
import LipWeb.State
import LipWeb.Update
import LipWeb.View
import Wasm.Application
import Wasm.Browser
import Wasm.BrowserEvents
import Wasm.Http

open Web

namespace LipWeb

def pageTitle (model : Model) : String :=
  if !model.bootstrapped then model.realmName
  else
    let heading := match model.route with
      | .channel sid _ => "#" ++ (((State.findChannel model sid).map Channel.name).getD "channel")
      | .topic sid t _ => "#" ++ (((State.findChannel model sid).map Channel.name).getD "channel") ++ " › " ++ t
      | .dm ids => State.dmLabel model ids
      | .near _ => "Message context"
      | .mentions => "Activity"
      | .saved => "Saved"
      | .search q => s!"Search: {q}"
      | .drafts => "Drafts"
      | .channels _ => "Channels"
      | .settings => "Settings"
    s!"{heading} - {model.realmName}"

def keyboardRules (model : Model) : Array (Browser.Application.KeyboardRule Msg) :=
  let escMsg : Option Msg :=
    match model.modal with
    | .none =>
      if model.openActionMenu.isSome || model.accountMenuAnchor.isSome || model.gearMenuOpen ||
          model.mentionPickerTarget.isSome || model.emojiInsertTarget.isSome then
        some .closePopovers
      else if model.threadPanel.isSome then some .closeThread
      else if model.newMessageActive then some .closeNewMessage
      else none
    | _ => some .closeModal
  let escRule : Array (Browser.Application.KeyboardRule Msg) := match escMsg with
    | some m => #[{
        pattern := { keys := #["Escape"], composing := some false, repeated := some false }
        result := { preventDefault := true, stopPropagation := true, commands := #[.send m] }
      }]
    | none => #[]
  let searchShortcut (ctrl metaKey : Bool) : Browser.Application.KeyboardRule Msg := {
    pattern := { keys := #["k", "K"], control := some ctrl, metaKey := some metaKey, composing := some false, repeated := some false }
    result := { preventDefault := true, commands := #[.focus "#global-search"] }
  }
  let slashShortcut : Browser.Application.KeyboardRule Msg := {
    pattern := { keys := #["/"], control := some false, metaKey := some false, alt := some false, editing := some false, composing := some false, repeated := some false }
    result := { preventDefault := true, commands := #[.focus "#global-search"] }
  }
  escRule ++ #[searchShortcut true false, searchShortcut false true, slashShortcut]

def component : Component Api.AppEffects Unit Model Msg Unit (Html Msg) where
  init _ := {}
  receive _ _ state := .stay state
  activate := Update.activate
  update := Update.update
  view := View.view

def application : Browser.Application.Description Unit (ComponentState Unit Model) Msg Unit where
  host := "#app"
  props _ := ()
  presentation current := { title := pageTitle current.state }
  keyboardRules current := keyboardRules current.state
  httpProviders := #["Web.Http.provider"]

def settings : Web.Wasm.Application.Settings Api.AppEffects Unit Model Msg Unit where
  component := component
  interpreter := Web.Wasm.EffectInterpreter.sum Web.Wasm.Http.interpreter
    (Web.Wasm.EffectInterpreter.sum Web.Wasm.Browser.interpreter Web.Wasm.Browser.Events.interpreter)
  application := application

end LipWeb
