"""Assemble a self-contained Lip web root combining wasm_application dist/public and static assets."""

def _lip_web_site_impl(ctx):
    out = ctx.actions.declare_directory(ctx.label.name)
    dist_dir = ctx.file.dist
    static_files = ctx.files.static
    commands = [
        "set -euo pipefail",
        'rm -rf "$1" && mkdir -p "$1/static"',
        'cp -RL "$2/public/." "$1/"',
        # Content-hash unhashed WASM & glue filenames in manifest so browsers never serve stale immutable caches
        'MANIFEST="$1/assets/dist_bundle.manifest.json"',
        'if [ -f "$MANIFEST" ]; then',
        '  WASM_HASH=$(sed -n \'/"sha256"/,/}/s/.*"wasm":[[:space:]]*"\\([0-9a-f]\\{12\\}\\).*/\\1/p\' "$MANIFEST" | head -n 1)',
        '  GLUE_HASH=$(sed -n \'/"sha256"/,/}/s/.*"glue":[[:space:]]*"\\([0-9a-f]\\{12\\}\\).*/\\1/p\' "$MANIFEST" | head -n 1)',
        '  if [ -n "$WASM_HASH" ] && [ -f "$1/assets/dist_bundle.wasm" ]; then',
        '    mv "$1/assets/dist_bundle.wasm" "$1/assets/dist_bundle.${WASM_HASH}.wasm"',
        '    sed -i "s|\\"wasm\\":[[:space:]]*\\"dist_bundle\\.wasm\\"|\\"wasm\\": \\"dist_bundle.${WASM_HASH}.wasm\\"|" "$MANIFEST"',
        '  fi',
        '  if [ -n "$GLUE_HASH" ] && [ -f "$1/assets/dist_bundle.mjs" ]; then',
        '    mv "$1/assets/dist_bundle.mjs" "$1/assets/dist_bundle.${GLUE_HASH}.mjs"',
        '    sed -i "s|\\"glue\\":[[:space:]]*\\"dist_bundle\\.mjs\\"|\\"glue\\": \\"dist_bundle.${GLUE_HASH}.mjs\\"|" "$MANIFEST"',
        '  fi',
        'fi',
    ]
    for f in static_files:
        # Strip leading package path "web/static/"
        rel = f.short_path
        prefix = ctx.label.package + "/static/" if ctx.label.package else "static/"
        if rel.startswith(prefix):
            rel = rel[len(prefix):]
        dest_dir = rel.rsplit("/", 1)[0] if "/" in rel else ""
        if dest_dir:
            commands.append('mkdir -p "$1/static/%s" && cp -L "%s" "$1/static/%s"' % (dest_dir, f.path, rel))
        else:
            commands.append('cp -L "%s" "$1/static/%s"' % (f.path, rel))
    ctx.actions.run_shell(
        inputs = [dist_dir] + static_files,
        outputs = [out],
        arguments = [out.path, dist_dir.path],
        command = "\n".join(commands),
        mnemonic = "LipWebSite",
        use_default_shell_env = True,
    )
    return [DefaultInfo(files = depset([out]))]

lip_web_site = rule(
    implementation = _lip_web_site_impl,
    attrs = {
        "dist": attr.label(allow_single_file = True, mandatory = True),
        "static": attr.label_list(allow_files = True, mandatory = True),
    },
)

def _pg_tools_manifest_impl(ctx):
    out = ctx.actions.declare_file(ctx.label.name + ".json")
    tools = {}
    for name in ["initdb", "postgres", "pg_isready", "pg_ctl", "psql"]:
        matches = [f for f in ctx.files.postgres if f.basename == name and f.dirname.endswith("/bin")]
        if len(matches) != 1:
            fail("PostgreSQL toolchain must contain bin/%s (found %s)" % (name, len(matches)))
        tools[name] = matches[0].short_path
    ctx.actions.write(out, json.encode(tools))
    return [DefaultInfo(
        files = depset([out]),
        runfiles = ctx.runfiles(files = [out] + ctx.files.postgres),
    )]

pg_tools_manifest = rule(
    implementation = _pg_tools_manifest_impl,
    attrs = {
        "postgres": attr.label(allow_files = True, mandatory = True),
    },
)
