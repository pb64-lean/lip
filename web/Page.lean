import Render.Page

namespace LipWeb

def document : Web.Render.Document :=
  let base := Web.Render.Document.application "Lean Chat in Lean" "app" [
    .themeColor "#083450",
    .colorScheme .lightDark,
  ]
  { base with
    head :=
      .link (Web.Render.Document.Link.icon "/static/favicon.svg" (some "image/svg+xml")) ::
      .stylesheet "/static/fonts.css" ::
      .stylesheet "/static/emoji.css" ::
      base.head
  }

end LipWeb
