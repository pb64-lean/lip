export default function createNycHost(scope: { defer(cleanup: () => void): unknown }) {
  const applyColorScheme = (scheme: number) => {
    const root = document.documentElement;
    root.classList.remove("nyc-theme-light", "nyc-theme-dark", "nyc-theme-auto");
    if (scheme === 2) {
      root.classList.add("nyc-theme-dark");
      root.style.colorScheme = "dark";
    } else if (scheme === 3) {
      root.classList.add("nyc-theme-light");
      root.style.colorScheme = "light";
    } else {
      root.classList.add("nyc-theme-auto");
      root.style.colorScheme = "light dark";
    }
  };

  scope.defer(() => {});

  return {
    subscriptions: new Map([
      ["lip.hashchange", (_payload: string, context: { emit(payload: unknown): void }) => {
        const emit = () => context.emit(window.location.hash || "");
        window.addEventListener("hashchange", emit);
        emit();
        return () => window.removeEventListener("hashchange", emit);
      }],
    ]),
    extensions: new Map<string, (payload: string) => string | Promise<string>>([
      ["lip.hash.get", () => JSON.stringify(window.location.hash || "")],
      ["lip.hash.set", (payload: string) => {
        const raw = JSON.parse(payload) as { hash: string; replace?: boolean };
        const next = raw.hash.startsWith("#") ? raw.hash : `#${raw.hash}`;
        if (window.location.hash !== next) {
          if (raw.replace) {
            const url = new URL(window.location.href);
            url.hash = next;
            window.history.replaceState(null, "", url.toString());
          } else {
            window.location.hash = next;
          }
        }
        return JSON.stringify(window.location.hash || "");
      }],
      ["lip.dom.scrollToBottom", (payload: string) => {
        const selector = JSON.parse(payload) as string;
        requestAnimationFrame(() => {
          const el = document.querySelector(selector);
          if (el) el.scrollTop = el.scrollHeight;
        });
        return "true";
      }],
      ["lip.dom.focus", (payload: string) => {
        const selector = JSON.parse(payload) as string;
        requestAnimationFrame(() => {
          const el = document.querySelector(selector) as HTMLElement | null;
          el?.focus();
        });
        return "true";
      }],
      ["lip.dom.click", (payload: string) => {
        const selector = JSON.parse(payload) as string;
        const el = document.querySelector(selector) as HTMLElement | null;
        el?.click();
        return JSON.stringify(Boolean(el));
      }],
      ["lip.dom.hasFocus", () => JSON.stringify(document.hasFocus() && !document.hidden)],
      ["lip.dom.applyColorScheme", (payload: string) => {
        const scheme = JSON.parse(payload) as number;
        applyColorScheme(scheme);
        return "true";
      }],
      ["lip.clipboard.writeText", async (payload: string) => {
        const text = JSON.parse(payload) as string;
        try {
          if (navigator.clipboard?.writeText) {
            await navigator.clipboard.writeText(text);
          }
          return "true";
        } catch {
          return "false";
        }
      }],
      ["lip.nav.redirect", (payload: string) => {
        const url = JSON.parse(payload) as string;
        window.location.assign(url);
        return "true";
      }],
      ["lip.time.tzOffsetMinutes", () => JSON.stringify(new Date().getTimezoneOffset())],
    ]),
  };
}
