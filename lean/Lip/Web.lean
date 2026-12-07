import Lean

namespace Lip.Web
open Lean

def htmlEscape (value : String) : String :=
  value.replace "&" "&amp;" |>.replace "<" "&lt;" |>.replace ">" "&gt;"
    |>.replace "\"" "&quot;" |>.replace "'" "&#39;"

/-- Page metadata consumed by the Zulip 13.3 application before it initializes. -/
def pageParams (stateData : Json) (realmDescription : String := "") : Json :=
  Json.mkObj
    [("page_type", toJson "home"),
     ("development_environment", toJson false),
     ("request_language", toJson "en"),
     ("apps_page_url", toJson "https://zulip.com/apps/"),
     ("corporate_enabled", toJson false),
     ("embedded_bots_enabled", toJson false),
     ("furthest_read_time", Json.null),
     ("insecure_desktop_app", toJson false),
     ("is_spectator", toJson false),
     ("language_list", toJson #[Json.mkObj [("code", toJson "en"), ("locale", toJson "en"),
       ("name", toJson "English")]]),
     ("login_page", toJson "/login/"),
     ("no_event_queue", toJson (stateData == Json.null)),
     ("presence_history_limit_days_for_web_app", toJson (14 : Nat)),
     ("promote_sponsoring_zulip", toJson false),
     ("realm_rendered_description", toJson realmDescription),
     ("show_try_zulip_modal", toJson false),
     ("state_data", stateData),
     ("test_suite", toJson false),
     ("translation_data", Json.mkObj []),
     ("two_fa_enabled", toJson false),
     ("two_fa_enabled_user", toJson false),
     ("warn_no_email", toJson false),
     ("non_workplace_pricing_eligible", toJson false),
     ("is_cloud_realm_with_discounted_plan", toJson false)]

/-- Render a prepared application shell. Passing null as state data delegates registration to
the web application's ordinary POST /json/register initialization path. -/
def home (template : String) (stateData : Json) (realmName baseUrl csrf : String) :
    Except String String := do
  let [before, after] := template.splitOn "__LIP_PAGE_PARAMS__"
    | throw "The web shell must contain one __LIP_PAGE_PARAMS__ marker"
  let fill (part : String) :=
    part.replace "__LIP_BASE_URL__" (htmlEscape baseUrl)
      |>.replace "__LIP_CSRF_TOKEN__" (htmlEscape csrf)
      |>.replace "__LIP_REALM_NAME__" (htmlEscape realmName)
  let params := pageParams stateData
  return fill before ++ htmlEscape params.compress ++ fill after

end Lip.Web
