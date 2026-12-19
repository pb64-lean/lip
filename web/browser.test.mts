import assert from "node:assert/strict";
import { execFile, spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtemp, mkdir, readFile, rm, writeFile } from "node:fs/promises";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { promisify } from "node:util";
import { pathToFileURL } from "node:url";
import test from "node:test";
import type { Browser, Page } from "playwright-core";

const execFileAsync = promisify(execFile);

interface BrowserConfig {
  browsers: string;
  driver: string;
  playwright: string;
  mesa?: string;
}

async function loadPlaywright() {
  const cfg = JSON.parse(await readFile(process.env.LEAN_WEB_BROWSER_TOOLS!, "utf8")) as BrowserConfig;
  process.env.PLAYWRIGHT_BROWSERS_PATH = cfg.browsers;
  process.env.PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS = "1";
  if (process.platform === "linux") {
    process.env.PLAYWRIGHT_HOST_PLATFORM_OVERRIDE = `ubuntu24.04-${process.arch === "arm64" ? "arm64" : "x64"}`;
  }
  if (cfg.mesa) {
    process.env.LIBGL_ALWAYS_SOFTWARE = "1";
    process.env.__EGL_VENDOR_LIBRARY_FILENAMES = cfg.mesa + "/share/glvnd/egl_vendor.d/50_mesa.json";
    process.env.LD_LIBRARY_PATH = cfg.mesa + "/lib";
  }
  return (await import(pathToFileURL(cfg.driver).href)) as typeof import("playwright-core");
}

function resolveRunfile(relPath: string): string {
  return resolve(process.cwd(), relPath);
}

interface PgTools {
  initdb: string;
  postgres: string;
  pg_isready: string;
  pg_ctl: string;
  psql: string;
}

async function pickFreePort(): Promise<number> {
  return await new Promise<number>((resolvePort, rejectPort) => {
    const srv = createServer();
    srv.unref();
    srv.once("error", rejectPort);
    srv.listen(0, "127.0.0.1", () => {
      const addr = srv.address();
      const port = typeof addr === "object" && addr ? addr.port : 0;
      srv.close(err => (err ? rejectPort(err) : resolvePort(port)));
    });
  });
}

async function startPostgres(dir: string) {
  const manifest = JSON.parse(await readFile(resolveRunfile(process.env.LIP_PG_TOOLS!), "utf8")) as PgTools;
  const initdb = resolveRunfile(manifest.initdb);
  const postgres = resolveRunfile(manifest.postgres);
  const pgIsReady = resolveRunfile(manifest.pg_isready);
  const pgCtl = resolveRunfile(manifest.pg_ctl);
  const psql = resolveRunfile(manifest.psql);

  const pgData = join(dir, "pgdata");
  const pgEnv = { ...process.env, TZ: "UTC", LC_ALL: "C" };
  await execFileAsync(initdb, ["-D", pgData, "--no-locale", "--encoding=UTF8", "--auth=trust", "--username=postgres"], {
    env: pgEnv,
  });

  const port = await pickFreePort();
  let pgLog = "";
  const pgProc = spawn(
    postgres,
    [
      "-D", pgData,
      "-c", "listen_addresses=127.0.0.1",
      "-c", "unix_socket_directories=",
      "-p", String(port),
      "-c", "timezone=UTC",
      "-c", "max_connections=16",
    ],
    { env: pgEnv, stdio: ["ignore", "pipe", "pipe"] }
  );
  pgProc.stdout.on("data", chunk => { pgLog += String(chunk); });
  pgProc.stderr.on("data", chunk => { pgLog += String(chunk); });

  let ready = false;
  for (let attempt = 0; attempt < 150; attempt++) {
    if (pgProc.exitCode !== null) {
      throw new Error(`PostgreSQL exited early (${pgProc.exitCode}): ${pgLog}`);
    }
    try {
      await execFileAsync(pgIsReady, ["-q", "-h", "127.0.0.1", "-p", String(port), "-U", "postgres"], { env: pgEnv });
      ready = true;
      break;
    } catch {
      await new Promise(r => setTimeout(r, 50));
    }
  }
  if (!ready) {
    pgProc.kill("SIGKILL");
    throw new Error(`PostgreSQL did not become ready on 127.0.0.1:${port}: ${pgLog}`);
  }

  return {
    databaseUrl: `postgres://postgres@127.0.0.1:${port}/postgres?sslmode=disable`,
    async execSql(sql: string) {
      await execFileAsync(psql, ["-v", "ON_ERROR_STOP=1", "-h", "127.0.0.1", "-p", String(port), "-U", "postgres", "-d", "postgres", "-c", sql], {
        env: pgEnv,
      });
    },
    async stop() {
      if (pgProc.exitCode === null) {
        const exited = once(pgProc, "exit");
        try {
          await execFileAsync(pgCtl, ["-D", pgData, "-m", "fast", "-w", "stop"], { env: pgEnv });
        } catch {
          pgProc.kill("SIGTERM");
        }
        await exited;
      }
    },
  };
}

async function startLipServer(opts: { googleOAuth?: boolean; seedSql?: string } = {}) {
  const dir = await mkdtemp(join(tmpdir(), "lip-wasm-e2e-"));
  const uploadsDir = join(dir, "uploads");
  const lipBin = resolveRunfile(process.env.LIP_BIN!);
  const webRoot = resolveRunfile(process.env.LIP_WEB_SITE!);
  let pg: Awaited<ReturnType<typeof startPostgres>> | undefined;
  let child: ReturnType<typeof spawn> | undefined;
  async function close() {
    try {
      if (child?.pid && child.exitCode === null && child.signalCode === null) {
        const done = once(child, "exit");
        child.kill("SIGTERM");
        const timer = setTimeout(() => child?.kill("SIGKILL"), 5000);
        try {
          await done;
        } finally {
          clearTimeout(timer);
        }
      }
    } finally {
      try {
        await pg?.stop();
      } finally {
        await rm(dir, { recursive: true, force: true });
      }
    }
  }

  try {
    pg = await startPostgres(dir);
    await execFileAsync(lipBin, ["add-user", "--realm", "Lean Chat in Lean", "alice@nyc.lean", "Alice Admin"], {
      env: { ...process.env, LIP_DATABASE_URL: pg.databaseUrl, LIP_PASSWORD: "alice-password-123" },
    });
    await execFileAsync(lipBin, ["add-user", "--realm", "Lean Chat in Lean", "bob@nyc.lean", "Bob Builder"], {
      env: { ...process.env, LIP_DATABASE_URL: pg.databaseUrl, LIP_PASSWORD: "bob-password-123" },
    });
    if (opts.seedSql) {
      await pg.execSql(opts.seedSql);
    }

    const serveEnv: NodeJS.ProcessEnv = { ...process.env, LIP_DATABASE_URL: pg.databaseUrl };
    const serveArgs = ["serve", "--host", "127.0.0.1", "--port", "0", "--uploads", uploadsDir, "--web-root", webRoot];
    if (opts.googleOAuth) {
      serveArgs.push("--google-client-id", "test-google-client-id");
      serveEnv.LIP_GOOGLE_CLIENT_SECRET = "test-google-client-secret";
      serveEnv.LIP_OAUTH_TOKEN_KEY = "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f";
    }

    const lip = spawn(
      lipBin,
      serveArgs,
      { env: serveEnv, stdio: ["ignore", "pipe", "pipe"] }
    );

    child = lip;
    let stdout = "";
    let stderr = "";
    lip.stderr.on("data", chunk => { stderr += String(chunk); });

    const url = await new Promise<string>((resolveUrl, rejectUrl) => {
      const timer = setTimeout(() => rejectUrl(new Error(`Lip startup timed out. stdout=${stdout} stderr=${stderr}`)), 15000);
      lip.once("error", error => {
        clearTimeout(timer);
        rejectUrl(error);
      });
      lip.once("exit", code => {
        clearTimeout(timer);
        rejectUrl(new Error(`Lip exited early (${code}). stderr=${stderr}`));
      });
      lip.stdout.on("data", chunk => {
        stdout += String(chunk);
        const m = stdout.match(/Lip listening on (http:\/\/[^\s]+)/);
        if (m) {
          clearTimeout(timer);
          resolveUrl(m[1]!);
        }
      });
    });

    return { url, dir, close };
  } catch (err) {
    await close();
    throw err;
  }
}

function attachErrorCollector(page: Page, label: string, errors: string[]) {
  page.on("pageerror", err => {
    const line = `[${label}] pageerror: ${err.message}`;
    errors.push(line);
    process.stderr.write(line + "\n");
  });
  page.on("console", msg => {
    if (msg.type() === "error") {
      const line = `[${label}] console.error: ${msg.text()}`;
      errors.push(line);
      process.stderr.write(line + "\n");
    }
  });
  page.on("requestfailed", req => {
    process.stderr.write(`[${label}] requestfailed: ${req.method()} ${req.url()} (${req.failure()?.errorText})\n`);
  });
}

async function signIn(page: Page, url: string, email: string, password: string) {
  await page.addInitScript(() => {
    (globalThis as { __cspViolations?: string[] }).__cspViolations = [];
    document.addEventListener("securitypolicyviolation", e => {
      (globalThis as { __cspViolations?: string[] }).__cspViolations?.push(`${e.violatedDirective}:${e.blockedURI}`);
    });
  });
  await page.goto(`${url}/login/`);
  await page.locator('input[name="username"]').fill(email);
  await page.locator('input[name="password"]').fill(password);
  const wasmResp = page.waitForResponse(r => r.url().includes(".wasm"));
  await page.locator('button[type="submit"]').click();
  const resp = await wasmResp;
  assert.equal(resp.status(), 200, "WASM bundle must return HTTP 200");
  assert.equal(resp.headers()["content-type"], "application/wasm");
  await page.locator("#nyc-app").waitFor({ timeout: 20000 });
}

// Tiny valid 1x1 PNG (orange pixel) for inline image upload test
const TINY_PNG = Buffer.from(
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==",
  "base64"
);

test("Lean Chat in Lean lean-wasm frontend: full multi-user E2E workflow", { timeout: 120000 }, async () => {
  const pw = await loadPlaywright();
  const server = await startLipServer();
  let browser: Browser | undefined;
  const errors: string[] = [];
  const shotsDir = process.env.TEST_UNDECLARED_OUTPUTS_DIR || join(server.dir, "shots");
  try {
    await mkdir(shotsDir, { recursive: true });
    browser = await pw.chromium.launch({ headless: true });
    const aliceCtx = await browser.newContext({ viewport: { width: 1440, height: 920 } });
    const bobCtx = await browser.newContext({ viewport: { width: 1440, height: 920 } });
    const alice = await aliceCtx.newPage();
    const bob = await bobCtx.newPage();
    alice.setDefaultTimeout(15000);
    bob.setDefaultTimeout(15000);
    attachErrorCollector(alice, "alice", errors);
    attachErrorCollector(bob, "bob", errors);

    // 1. Both users sign in through /login/
    await signIn(alice, server.url, "alice@nyc.lean", "alice-password-123");
    await signIn(bob, server.url, "bob@nyc.lean", "bob-password-123");

    // 2. Alice creates #general channel via UI modal
    await alice.locator("#open-create-channel-btn").click();
    await alice.locator("#create-ch-name").fill("general");
    await alice.locator("#create-ch-desc").fill("Main Lean Chat in Lean channel");
    await alice.locator("#submit-create-channel").click();
    await alice.locator('[data-channel-id]').filter({ hasText: "general" }).waitFor();
    await alice.locator('[data-channel-id]').filter({ hasText: "general" }).click();
    await alice.locator("#message_view_header h1").filter({ hasText: "#general" }).waitFor();

    // Bob sees #general in Channels browser with accurate member count (live stream.create + fresh never_subscribed bootstrap), joins, and opens it
    await bob.locator(".nyc-card-meta").filter({ hasText: "Main Lean Chat in Lean channel · 1 member" }).waitFor();
    await bob.reload();
    await bob.locator("#nyc-app").waitFor({ timeout: 20000 });
    await bob.locator(".nyc-card-meta").filter({ hasText: "Main Lean Chat in Lean channel · 1 member" }).waitFor();
    await bob.getByRole("button", { name: "Join" }).first().click();
    await bob.locator(".nyc-card-meta").filter({ hasText: "Main Lean Chat in Lean channel · 2 members" }).waitFor();
    await bob.locator('[data-channel-id]').filter({ hasText: "general" }).waitFor();
    await bob.locator('[data-channel-id]').filter({ hasText: "general" }).click();
    await bob.locator("#message_view_header h1").filter({ hasText: "#general" }).waitFor();
    await bob.locator("#members-toggle-btn").filter({ hasText: "2" }).waitFor();

    // 3. Live channel messaging + Markdown rendering
    await alice.locator("#main-compose-input").fill("Hello **NYC Lean**! :tada:");
    await alice.locator("#main-send-btn").click();
    await alice.locator("#message_feed_container strong").filter({ hasText: "NYC Lean" }).waitFor();
    await bob.locator("#message_feed_container strong").filter({ hasText: "NYC Lean" }).waitFor();

    // 4. Bob posts a message in general chat; Alice starts a Slack-style thread on it
    await bob.locator("#main-compose-input").fill("Should we meet for proof engineering on Thursday?");
    await bob.locator("#main-send-btn").click();
    const bobMsgInAlice = alice.locator('#message_feed_container .nyc-message-row').filter({
      hasText: "Should we meet for proof engineering on Thursday?",
    });
    await bobMsgInAlice.waitFor();
    await bobMsgInAlice.hover();
    await bobMsgInAlice.locator('[data-action="reply-in-thread"]').click();

    // Thread panel opens and Alice sends a thread reply
    await alice.locator("#slack-thread-panel").waitFor();
    await alice.locator("#thread-compose-input").fill("Count me in for Thursday!");
    await alice.locator("#thread-send-btn").click();
    await alice.locator("#slack-thread-messages").filter({ hasText: "Count me in for Thursday!" }).waitFor();

    // Bob sees collapsed thread summary live in #general, opens it, and replies with "Also send to #general"
    const summary = bob.locator(".slack-thread-summary").filter({ hasText: "1 reply" });
    await summary.waitFor();
    await summary.click();
    await bob.locator("#slack-thread-panel").waitFor();
    await bob.locator("#slack-thread-messages").filter({ hasText: "Count me in for Thursday!" }).waitFor();
    await bob.locator("#thread-also-send").click();
    await bob.locator("#thread-compose-input").fill("Awesome, booked the room for 7pm!");
    await bob.locator("#thread-send-btn").click();
    await alice.locator("#slack-thread-messages").filter({ hasText: "Awesome, booked the room for 7pm!" }).waitFor();
    await alice.locator("#message_feed_container").filter({ hasText: "Awesome, booked the room for 7pm!" }).waitFor();

    // 5. Reactions, Star/Saved, and Inline Edit
    const firstMsgBob = bob.locator("#message_feed_container .nyc-message-row").first();
    await firstMsgBob.hover();
    await firstMsgBob.locator('button[aria-label="React thumbs_up"]').click();
    await alice.locator(".nyc-reaction-pill").filter({ hasText: "👍" }).waitFor();

    const firstMsgAlice = alice.locator("#message_feed_container .nyc-message-row").first();
    await firstMsgAlice.hover();
    await firstMsgAlice.locator('button[aria-label="Star message"]').click();
    await firstMsgAlice.locator('button[aria-label="More actions"]').click();
    await alice.getByRole("button", { name: "Edit message" }).click();
    await alice.locator("#feed-edit-input").fill("Hello **NYC Lean** (updated)! :rocket:");
    await alice.locator("#feed-edit-save").click();
    await bob.locator("#message_feed_container").filter({ hasText: "(updated)" }).waitFor();

    // 6. File upload (inline PNG image)
    const imgPath = join(server.dir, "nyc-dot.png");
    await writeFile(imgPath, TINY_PNG);
    await alice.locator("#main-file-upload").setInputFiles(imgPath);
    await alice.waitForFunction(() => {
      const el = document.querySelector("#main-compose-input") as HTMLTextAreaElement | null;
      return Boolean(el && el.value.includes("/user_uploads/1/"));
    });
    await alice.locator("#main-send-btn").click();
    const inlineImg = bob.locator('#message_feed_container .message_inline_image img').first();
    await inlineImg.waitFor();
    await bob.waitForFunction(() => {
      const img = document.querySelector("#message_feed_container .message_inline_image img") as HTMLImageElement | null;
      return Boolean(img && img.complete && img.naturalWidth > 0);
    });

    // Capture desktop Light screenshot (with thread panel open!)
    await alice.screenshot({ path: join(shotsDir, "desktop-light-thread.png") });

    // 7. New Message "To:" screen + DMs rail view
    await alice.locator("#thread-close-btn").click();
    await alice.locator("#new-message-btn").click();
    await alice.locator("#slack-new-message-bar").waitFor();
    await alice.locator(".slack-new-message-suggestion").filter({ hasText: "Bob Builder" }).click();
    await alice.locator("#main-compose-input").fill("Hey Bob, direct message check!");
    await alice.locator("#main-send-btn").click();
    await alice.locator("#message_feed_container").filter({ hasText: "Hey Bob, direct message check!" }).waitFor();

    await bob.locator('[data-rail-view="dms"]').click();
    await bob.locator("#slack-dm-list .slack-dm-row").filter({ hasText: "Alice Admin" }).waitFor();
    await bob.locator("#slack-dm-list .slack-dm-row").filter({ hasText: "Alice Admin" }).click();
    await bob.locator("#message_feed_container").filter({ hasText: "Hey Bob, direct message check!" }).waitFor();

    // 8. Saved, Mentions, Search, Drafts & Scheduled send
    await alice.locator('[data-rail-view="saved"]').click();
    await alice.locator("#message_feed_container").filter({ hasText: "(updated)" }).waitFor();

    await alice.locator('[data-channel-id]').filter({ hasText: "general" }).click();
    await alice.locator("#main-compose-input").fill("Ping @**Bob Builder|2** check this out");
    await alice.locator("#main-send-btn").click();
    await bob.locator('[data-rail-view="mentions"]').click();
    await bob.locator("#message_feed_container").filter({ hasText: "check this out" }).waitFor();

    await alice.locator("#global-search").fill("booked");
    await alice.locator("#global-search").press("Enter");
    await alice.locator("#message_feed_container").filter({ hasText: "booked the room" }).waitFor();

    // Draft + Scheduled send
    await alice.locator('[data-channel-id]').filter({ hasText: "general" }).click();
    await alice.locator("#main-compose-input").fill("My saved draft note");
    await alice.locator("#save-draft-btn").click();
    await alice.locator("#main-compose-input").fill("Scheduled reminder message");
    await alice.locator('[data-action="schedule-send"]').click();
    await alice.locator("#submit-schedule-msg").click();
    await alice.locator('[data-rail-view="drafts"]').click();
    await alice.locator(".nyc-page-scroll").filter({ hasText: "My saved draft note" }).waitFor();
    await alice.locator(".nyc-page-scroll").filter({ hasText: "Scheduled reminder message" }).waitFor();

    // 9. Dark Theme switching + Desktop Dark screenshot
    await alice.locator("#personal-menu").click();
    await alice.getByRole("button", { name: "Settings & Theme" }).click();
    await alice.locator("#theme-dark").click();
    await alice.waitForFunction(() => document.documentElement.classList.contains("nyc-theme-dark"));
    await alice.locator('[data-channel-id]').filter({ hasText: "general" }).click();
    await alice.locator("#members-toggle-btn").click();
    await alice.locator("#right-sidebar").waitFor();
    await alice.screenshot({ path: join(shotsDir, "desktop-dark-members.png") });

    // 10. Mobile <768px viewport: chat view hides pill/FAB, sidebar shows floating pill rail + FAB
    await alice.setViewportSize({ width: 390, height: 844 });
    await alice.locator("#right-sidebar .slack-thread-close").click();
    await alice.locator("#right-sidebar").waitFor({ state: "detached" });
    await alice.locator(".nyc-mobile-fab").waitFor({ state: "hidden" });
    await alice.screenshot({ path: join(shotsDir, "mobile-390.png") });
    await alice.locator(".nyc-mobile-back-btn").click();
    await alice.locator("#left-sidebar").waitFor({ state: "visible" });
    await alice.locator(".nyc-mobile-fab").waitFor({ state: "visible" });
    await alice.screenshot({ path: join(shotsDir, "mobile-sidebar-390.png") });

    // Assert zero console/page/CSP errors across both users
    const aliceCsp = await alice.evaluate(() => (globalThis as { __cspViolations?: string[] }).__cspViolations ?? []);
    const bobCsp = await bob.evaluate(() => (globalThis as { __cspViolations?: string[] }).__cspViolations ?? []);
    assert.deepEqual(aliceCsp, [], `Alice CSP violations: ${aliceCsp.join(", ")}`);
    assert.deepEqual(bobCsp, [], `Bob CSP violations: ${bobCsp.join(", ")}`);
    assert.deepEqual(errors, [], `Browser errors:\n${errors.join("\n")}`);
  } finally {
    try {
      await browser?.close();
    } finally {
      await server.close();
    }
  }
});

test("Google OAuth user profile image, account popover, and Settings affordances", { timeout: 60000 }, async () => {
  const pw = await loadPlaywright();
  const futureExp = Math.floor(Date.now() / 1000) + 86400;
  const seedSql = `
    UPDATE lip.users
      SET password_hash = '',
          avatar_url = 'https://lh3.googleusercontent.com/a/test-google-photo'
      WHERE id = 1;
    INSERT INTO lip.external_identities (issuer, subject, provider, email, user_id, linked_at)
      VALUES ('https://accounts.google.com', 'sub-alice-google', 'google', 'alice@nyc.lean', 1, 1765070000);
    INSERT INTO lip.oauth_grants (provider, user_id, issuer, subject, scopes, encrypted_token, expires_at, updated_at)
      VALUES ('google', 1, 'https://accounts.google.com', 'sub-alice-google', ARRAY['openid', 'email', 'profile'], 'enc-placeholder', ${futureExp}, 1765070000);
    INSERT INTO lip.sessions (token, csrf, user_id, expires_at)
      VALUES ('google-e2e-session-token', '0123456789abcdef0123456789abcdef', 1, ${futureExp});
  `;
  const server = await startLipServer({ googleOAuth: true, seedSql });
  let browser: Browser | undefined;
  const errors: string[] = [];
  const shotsDir = process.env.TEST_UNDECLARED_OUTPUTS_DIR || join(server.dir, "shots");
  try {
    await mkdir(shotsDir, { recursive: true });
    browser = await pw.chromium.launch({ headless: true });
    const ctx = await browser.newContext({ viewport: { width: 1440, height: 920 } });
    const parsedUrl = new URL(server.url);
    await ctx.addCookies([{
      name: "sessionid",
      value: "google-e2e-session-token",
      domain: parsedUrl.hostname,
      path: "/",
      httpOnly: true,
    }]);
    const page = await ctx.newPage();
    page.setDefaultTimeout(15000);
    attachErrorCollector(page, "google-user", errors);
    await page.addInitScript(() => {
      (globalThis as { __cspViolations?: string[] }).__cspViolations = [];
      document.addEventListener("securitypolicyviolation", e => {
        (globalThis as { __cspViolations?: string[] }).__cspViolations?.push(`${e.violatedDirective}:${e.blockedURI}`);
      });
    });

    await page.goto(`${server.url}/login/`);
    await page.waitForFunction(() => {
      const img = document.querySelector(".brand img") as HTMLImageElement | null;
      return Boolean(img && img.src.endsWith("/static/images/nyc-lean/logo.svg") && img.complete && img.naturalWidth > 0);
    });
    await page.screenshot({ path: join(shotsDir, "login-page.png") });

    await page.goto(`${server.url}/`);
    await page.locator("#nyc-app").waitFor({ timeout: 20000 });
    await page.waitForFunction(() => {
      const img = document.querySelector(".slack-rail-brand img") as HTMLImageElement | null;
      return Boolean(img && img.src.endsWith("/static/images/nyc-lean/mark.svg") && img.complete && img.naturalWidth > 0);
    });

    // 1. Top-right circular profile button displays same-origin /avatar/1?v=... image (loaded, zero broken images)
    const topbarAvatarImg = page.locator("#topbar-account-btn img.nyc-avatar-img");
    await topbarAvatarImg.waitFor();
    const avatarSrc = await topbarAvatarImg.getAttribute("src");
    assert.ok(avatarSrc && avatarSrc.startsWith("/avatar/1?v="), `Expected same-origin /avatar/1?v=... src, got ${avatarSrc}`);
    await page.waitForFunction(() => {
      const img = document.querySelector("#topbar-account-btn img.nyc-avatar-img") as HTMLImageElement | null;
      return Boolean(img && img.complete && img.naturalWidth > 0);
    });

    // 2. Clicking top-right profile button opens idiomatic Google Account Popover
    await page.locator("#topbar-account-btn").click();
    const popover = page.locator(".nyc-account-popover");
    await popover.waitFor();
    await popover.filter({ hasText: "Alice Admin" }).waitFor();
    await popover.filter({ hasText: "Owner" }).waitFor();
    await popover.filter({ hasText: "Signed in with Google" }).waitFor();
    const manageHref = await popover.getByRole("link", { name: /Manage your Google Account/ }).getAttribute("href");
    assert.equal(manageHref, "https://myaccount.google.com");
    await popover.getByRole("button", { name: "Switch Google account" }).waitFor();
    await page.screenshot({ path: join(shotsDir, "google-account-popover.png") });

    // 3. Settings page shows profile hero, Connected Accounts (Google) with scopes + actions, and passwordless security note
    await popover.getByRole("button", { name: "Settings & Theme" }).click();
    const connectedCard = page.locator("#settings-connected-accounts");
    await connectedCard.waitFor();
    await connectedCard.filter({ hasText: "Connected" }).waitFor();
    await connectedCard.filter({ hasText: "alice@nyc.lean" }).waitFor();
    await connectedCard.filter({ hasText: "openid" }).waitFor();
    await connectedCard.locator("#sync-google-profile-btn").waitFor();
    await connectedCard.locator("#revoke-google-btn").waitFor();
    await page.locator("#settings-oauth-security").filter({ hasText: "Google OAuth sign-in" }).waitFor();
    await page.screenshot({ path: join(shotsDir, "google-settings.png") });

    // Assert zero CSP or browser errors
    const csp = await page.evaluate(() => (globalThis as { __cspViolations?: string[] }).__cspViolations ?? []);
    assert.deepEqual(csp, [], `Google user CSP violations: ${csp.join(", ")}`);
    assert.deepEqual(errors, [], `Browser errors:\n${errors.join("\n")}`);
  } finally {
    try {
      await browser?.close();
    } finally {
      await server.close();
    }
  }
});

test("Wasm waits for delivery and logout confirmations", { timeout: 90000 }, async () => {
  const pw = await loadPlaywright();
  const server = await startLipServer();
  let browser: Browser | undefined;
  try {
    browser = await pw.chromium.launch({ headless: true });
    const page = await browser.newPage({ viewport: { width: 1440, height: 920 } });
    page.setDefaultTimeout(15000);
    await signIn(page, server.url, "alice@nyc.lean", "alice-password-123");
    await page.locator("#open-create-channel-btn").click();
    await page.locator("#create-ch-name").fill("confirmations");
    await page.locator("#submit-create-channel").click();
    await page.locator("[data-channel-id]").filter({ hasText: "confirmations" }).click();
    const main = page.locator("#main-compose-input");
    const banner = page.locator(".nyc-status-banner");
    await main.fill("Schedule tests");
    await page.locator("#main-send-btn").click();
    const root = page.locator("#message_feed_container .nyc-message-row").filter({ hasText: "Schedule tests" });
    await root.waitFor();

    // Leave a private draft open while switching directly to the public thread.
    await page.locator("#add-channels-btn").click();
    await page.locator("#open-create-channel-btn").click();
    await page.locator("#create-ch-name").fill("staff");
    await page.getByRole("checkbox", { name: "Private channel (invite only)" }).check();
    await page.locator("#submit-create-channel").click();
    await page.locator("[data-channel-id]").filter({ hasText: "staff" }).click();
    await main.fill("Staff meeting");
    await page.locator("#main-send-btn").click();
    const privateRoot = page.locator("#message_feed_container .nyc-message-row").filter({ hasText: "Staff meeting" });
    await privateRoot.hover();
    await privateRoot.locator('[data-action="reply-in-thread"]').click();
    const thread = page.locator("#thread-compose-input");
    await thread.fill("Private staff draft");
    await page.locator("[data-channel-id]").filter({ hasText: "confirmations" }).click();
    await root.hover();
    assert.equal(await thread.inputValue(), "Private staff draft");
    await root.locator('[data-action="reply-in-thread"]').click();
    await page.locator("#slack-thread-messages").filter({ hasText: "Schedule tests" }).waitFor();
    assert.equal(await thread.inputValue(), "");
    await thread.pressSequentially("Reply later");
    assert.equal(await thread.inputValue(), "Reply later");
    await main.fill("Send later");

    // A missing server timestamp must leave the draft intact without submitting a guessed time.
    const dialog = page.getByRole("dialog");
    const scheduleError = dialog.locator(".nyc-compose-error");
    const submitSchedule = dialog.locator("#submit-schedule-msg");
    const schedule = async (target: "main" | "thread") => {
      await page.locator(`.nyc-compose-wrap.is-${target} [data-action="schedule-send"]`).click();
      await submitSchedule.click();
    };
    const scheduled = "**/json/scheduled_messages";
    const clock = "**/json/realm/presence";
    await page.route(clock, route => route.fulfill({ json: { result: "success" } }), { times: 1 });
    await schedule("main");
    await scheduleError.filter({ hasText: "Could not get the current server time" }).waitFor();
    assert.equal(await main.inputValue(), "Send later");
    await dialog.getByRole("button", { name: "Cancel" }).click();

    // Supply a different clock reading each time so a cached timestamp fails the assertions.
    let now = Math.floor(Date.now() / 1000) + 86400;
    await page.route(clock, route => route.fulfill({ json: { result: "success", server_timestamp: now } }));
    const denyNextSchedule = () => page.route(scheduled, route => route.fulfill({
      status: 403, json: { result: "error", msg: "Scheduling denied" },
    }), { times: 1 });
    await denyNextSchedule();
    await schedule("thread");
    await scheduleError.filter({ hasText: "Scheduling denied" }).waitFor();
    assert.equal(await thread.inputValue(), "Reply later");
    now += 3600;
    const threadPost = page.waitForRequest(scheduled);
    await submitSchedule.click();
    const threadBody = new URLSearchParams((await threadPost).postData()!);
    assert.equal(threadBody.get("scheduled_delivery_timestamp"), String(now + 30 * 60));
    assert.equal(threadBody.get("topic"), "Schedule tests");
    assert.equal(threadBody.get("content"), "Reply later");
    await banner.filter({ hasText: "Message scheduled" }).waitFor();
    assert.equal(await thread.inputValue(), "");
    assert.equal(await main.inputValue(), "Send later");

    // Hold the request while editing the next draft. Its confirmation only covers the first draft.
    await banner.getByRole("button", { name: "Dismiss" }).click();
    now += 3600;
    let resume!: () => void;
    const gate = new Promise<void>(resolve => { resume = resolve; });
    await page.route(scheduled, async route => {
      await gate;
      await route.continue();
    }, { times: 1 });
    const mainPost = page.waitForRequest(scheduled);
    await schedule("main");
    const mainBody = new URLSearchParams((await mainPost).postData()!);
    assert.equal(mainBody.get("scheduled_delivery_timestamp"), String(now + 30 * 60));
    assert.equal(mainBody.get("content"), "Send later");
    assert.equal(await main.inputValue(), "Send later");
    await main.fill("New unsent text");
    resume();
    await banner.filter({ hasText: "Message scheduled" }).waitFor();
    assert.equal(await main.inputValue(), "New unsent text");

    now += 3600;
    await root.hover();
    await root.locator('button[aria-label="More actions"]').click();
    await page.getByRole("button", { name: "Remind me" }).click();
    const reminder = page.waitForRequest("**/json/reminders");
    await page.getByRole("button", { name: "Set reminder" }).click();
    const reminderBody = new URLSearchParams((await reminder).postData()!);
    assert.equal(reminderBody.get("scheduled_delivery_timestamp"), String(now + 30 * 60));
    await banner.filter({ hasText: "Reminder set" }).waitFor();

    // Back changes the conversation behind the dialog. The draft still belongs to Bob.
    await page.locator("#thread-close-btn").click();
    await page.locator("#new-message-btn").click();
    await page.locator(".slack-new-message-suggestion").filter({ hasText: "Bob Builder" }).click();
    await page.waitForURL("**/#narrow/dm/2");
    assert.equal(await main.inputValue(), "");
    await main.fill("Private reminder for Bob");
    await page.locator('.nyc-compose-wrap.is-main [data-action="schedule-send"]').click();
    await submitSchedule.waitFor();
    await page.goBack();
    await page.locator("#message_view_header h1").filter({ hasText: "#confirmations" }).waitFor();
    assert.equal(await main.inputValue(), "New unsent text");
    await dialog.getByRole("button", { name: "In 5 min" }).click();
    const submitPrivateSchedule = async () => {
      await dialog.filter({ hasText: "Bob Builder" }).waitFor();
      const privatePost = page.waitForRequest(scheduled);
      await submitSchedule.click();
      const privateBody = new URLSearchParams((await privatePost).postData()!);
      assert.equal(privateBody.get("type"), "direct");
      assert.equal(privateBody.get("to"), "[2]");
      assert.equal(privateBody.get("content"), "Private reminder for Bob");
      assert.equal(privateBody.get("scheduled_delivery_timestamp"), String(now + 5 * 60));
    };
    await denyNextSchedule();
    await submitPrivateSchedule();
    await scheduleError.filter({ hasText: "Scheduling denied" }).waitFor();
    assert.equal(await main.inputValue(), "New unsent text");
    now += 3600;
    await submitPrivateSchedule();
    await banner.filter({ hasText: "Message scheduled" }).waitFor();
    await dialog.waitFor({ state: "hidden" });
    assert.equal(await main.inputValue(), "New unsent text");
    await page.goForward();
    await page.locator("#message_view_header h1").filter({ hasText: "Bob Builder" }).waitFor();
    assert.equal(await main.inputValue(), "");

    const logout = "**/accounts/logout/";
    const signOut = async () => {
      await page.locator("#topbar-account-btn").click();
      await page.locator("#sign-out-btn").click();
    };
    const beforeLogout = page.url();
    await page.route(logout, route => route.fulfill({ status: 403 }), { times: 1 });
    await signOut();
    await banner.filter({ hasText: "Sign out failed. HTTP 403" }).waitFor();
    assert.equal(page.url(), beforeLogout);
    await banner.getByRole("button", { name: "Dismiss" }).click();
    await page.route(logout, route => route.abort(), { times: 1 });
    await signOut();
    await banner.filter({ hasText: "Sign out failed." }).waitFor();
    assert.equal(page.url(), beforeLogout);
    const response = page.waitForResponse(logout);
    await signOut();
    assert.equal((await response).status(), 200);
    await page.waitForURL(`${server.url}/login/`);
    assert.ok(!(await page.context().cookies()).some(cookie => cookie.name === "sessionid"));
  } finally {
    try {
      await browser?.close();
    } finally {
      await server.close();
    }
  }
});

test("Enter, thread links, partial uploads and delivery status", { timeout: 90000 }, async () => {
  const pw = await loadPlaywright();
  const future = Math.floor(Date.now() / 1000) + 86400;
  const server = await startLipServer({ seedSql: `
    INSERT INTO lip.scheduled_messages (id,user_id,recipient_kind,direct_user_ids,content,delivery_at,failed)
      VALUES (1,1,'direct',ARRAY[1,2],'Failed scheduled item',${future},TRUE),
             (2,1,'direct',ARRAY[1,2],'Pending scheduled item',${future},FALSE);
    INSERT INTO lip.reminders (id,user_id,message_id,scheduled_at,note,failed)
      VALUES (1,1,1,${future},'Failed reminder item',TRUE),
             (2,1,1,${future},'Pending reminder item',FALSE);
  ` });
  let browser: Browser | undefined;
  try {
    browser = await pw.chromium.launch({ headless: true });
    const page = await browser.newPage({ viewport: { width: 1440, height: 920 } });
    page.setDefaultTimeout(15000);
    await signIn(page, server.url, "alice@nyc.lean", "alice-password-123");
    await page.locator('[data-rail-view="drafts"]').click();
    for (const kind of ["scheduled", "reminder"]) {
      for (const status of ["Failed", "Pending"]) {
        const card = page.locator(".nyc-card").filter({ hasText: `${status} ${kind} item` });
        await card.getByText(status === "Failed" ? "Delivery failed" : "Pending", { exact: true }).waitFor();
        assert.equal(await card.getByText(status === "Failed" ? "Pending" : "Delivery failed", { exact: true }).count(), 0);
      }
    }
    await page.locator('[data-rail-view="home"]').click();
    await page.locator("#open-create-channel-btn").click();
    await page.locator("#create-ch-name").fill("keyboard");
    await page.locator("#submit-create-channel").click();
    await page.locator("[data-channel-id]").filter({ hasText: "keyboard" }).click();
    const main = page.locator("#main-compose-input");
    const posts: string[] = [];
    page.on("request", request => {
      if (request.method() === "POST" && new URL(request.url()).pathname === "/json/messages") {
        posts.push(new URLSearchParams(request.postData()!).get("content")!);
      }
    });
    await main.fill("hello");
    await main.press("Shift+Enter");
    assert.equal(await main.inputValue(), "hello\n");
    await main.fill("hello");
    assert.equal(await main.evaluate(el => el.dispatchEvent(new KeyboardEvent("keydown", {
      bubbles: true, cancelable: true, key: "Enter", isComposing: true,
    }))), true);
    await main.press("Enter");
    await page.locator("#message_feed_container .nyc-message-row").filter({ hasText: "hello" }).waitFor();
    await page.waitForFunction(() => (document.querySelector("#main-compose-input") as HTMLTextAreaElement).value === "");
    await main.press("Enter");
    await main.fill("general chat");
    await main.press("Enter");
    const root = page.locator("#message_feed_container .nyc-message-row").filter({ hasText: "general chat" });
    await root.hover();
    await root.locator('[data-action="reply-in-thread"]').click();
    const thread = page.locator("#thread-compose-input");
    await thread.fill("named thread reply");
    await thread.press("Enter");
    const reply = page.locator("#slack-thread-messages .nyc-message-row").filter({ hasText: "named thread reply" });
    const id = await reply.getAttribute("data-message-id");
    assert.ok(id);
    await page.waitForFunction(() => (document.querySelector("#thread-compose-input") as HTMLTextAreaElement).value === "");
    assert.deepEqual(posts, ["hello", "general chat", "named thread reply"]);

    let uploads = 0;
    await page.route("**/json/user_uploads", route => {
      uploads++;
      return uploads === 2
        ? route.fulfill({ status: 503, json: { result: "error", msg: "Second upload failed" } })
        : route.continue();
    });
    await page.locator("#main-file-upload").setInputFiles(["first", "second", "third"].map(name =>
      ({ name: name + ".txt", mimeType: "text/plain", buffer: Buffer.from(name) })));
    await page.getByText("Second upload failed", { exact: true }).waitFor();
    assert.equal(uploads, 2);
    assert.match(await main.inputValue(), /^\[first\.txt\]\(\/user_uploads\/1\/[^)]+\)$/);

    for (const hash of [`#narrow/channel/1-keyboard/topic/general%20chat%20(2)/near/${id}`, `#narrow/near/${id}`]) {
      await page.goto("about:blank");
      const history = page.waitForRequest(r => new URL(r.url()).pathname === "/json/messages" &&
        new URL(r.url()).searchParams.has("anchor"));
      await page.goto(server.url + "/" + hash);
      assert.equal(new URL((await history).url()).searchParams.get("anchor"), id);
      await page.locator(`#message_feed_container [data-message-id="${id}"]:focus`).filter({ hasText: "named thread reply" }).waitFor();
      assert.equal(decodeURIComponent(new URL(page.url()).hash), decodeURIComponent(hash));
    }
  } finally {
    try {
      await browser?.close();
    } finally {
      await server.close();
    }
  }
});
