import Browser.Application.Model
import Syntax.Html
import Wasm.Application
import Wasm.Browser
import Wasm.BrowserEvents
import Wasm.Http

open Web
open scoped Web.Syntax

namespace LipWeb

abbrev AppEffects :=
  Web.Http.effects.sum (Web.Wasm.Browser.effects.sum Web.Wasm.Browser.Events.effects)

structure Model where
  ready : Bool := true

inductive Msg where
  | noop

def component : Component AppEffects Unit Model Msg Unit (Html Msg) where
  init _ := {}
  receive _ _ state := .stay state
  update _ state _ := .stay state
  view _ _ := html! main [id := "nyc-app"] { "NYC Lean Chat" }

def application : Browser.Application.Description Unit (ComponentState Unit Model) Msg Unit where
  host := "#app"
  props _ := ()
  presentation _ := { title := "NYC Lean Chat" }
  httpProviders := #["Web.Http.provider"]

def settings : Web.Wasm.Application.Settings AppEffects Unit Model Msg Unit where
  component := component
  interpreter := Web.Wasm.EffectInterpreter.sum Web.Wasm.Http.interpreter
    (Web.Wasm.EffectInterpreter.sum Web.Wasm.Browser.interpreter Web.Wasm.Browser.Events.interpreter)
  application := application

end LipWeb
