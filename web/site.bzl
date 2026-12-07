"""Assemble a self-contained Lip web root combining wasm_application dist/public and static assets."""

def _lip_web_site_impl(ctx):
    out = ctx.actions.declare_directory(ctx.label.name)
    dist_dir = ctx.file.dist
    static_files = ctx.files.static
    commands = [
        "set -euo pipefail",
        'rm -rf "$1" && mkdir -p "$1/static"',
        'cp -RL "$2/public/." "$1/"',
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
    )
    return [DefaultInfo(files = depset([out]))]

lip_web_site = rule(
    implementation = _lip_web_site_impl,
    attrs = {
        "dist": attr.label(allow_single_file = True, mandatory = True),
        "static": attr.label_list(allow_files = True, mandatory = True),
    },
)
