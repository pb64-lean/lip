#!/usr/bin/env python3
"""Prepare the browser shell and static assets from an extracted Zulip release."""

import argparse
import hashlib
import json
import shutil
import tempfile
from pathlib import Path
from types import SimpleNamespace
from urllib.request import urlopen

from jinja2 import Environment, FileSystemLoader, select_autoescape
from markupsafe import Markup


NYC_LEAN_ASSET_ROOT = "https://chat.lean.nyc/static/"
NYC_LEAN_MANIFEST = Path(__file__).with_name("nyc-lean-web-assets.json")


def download_assets(directory: Path, assets: dict[str, str]) -> None:
    for relative_path, expected in assets.items():
        with urlopen(NYC_LEAN_ASSET_ROOT + relative_path, timeout=30) as response:
            data = response.read()
        if hashlib.sha256(data).hexdigest() != expected:
            raise ValueError(f"NYC Lean asset checksum mismatch for {relative_path}")
        destination = directory / relative_path
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.write_bytes(data)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("release", type=Path, help="extracted Zulip 13.3 release or equivalent build")
    parser.add_argument("destination", type=Path, help="new directory for home.html and static/")
    parser.add_argument("--nyc-lean", action="store_true", help="overlay the pinned NYC Lean web assets")
    args = parser.parse_args()

    release = args.release.resolve(strict=True)
    manifest = json.loads((release / "webpack-stats-production.json").read_text(encoding="utf-8"))
    chunks = manifest["chunks"]["app"]
    static_dir = release / "prod-static" / "serve"
    overlays = {}
    if args.nyc_lean:
        nyc_lean_manifest = json.loads(NYC_LEAN_MANIFEST.read_text(encoding="utf-8"))
        replacements = nyc_lean_manifest["entry_replacements"]
        if not replacements.keys() <= set(chunks):
            parser.error("--nyc-lean expects the stock Zulip 13.3 release's app bundle")
        chunks = [replacements.get(filename, filename) for filename in chunks]
        overlays = nyc_lean_manifest["assets"]
    if args.destination.exists():
        parser.error("the destination already exists")

    environment = Environment(
        loader=FileSystemLoader(release / "templates"),
        autoescape=select_autoescape(),
        extensions=["jinja2.ext.i18n"],
    )
    environment.install_null_translations(newstyle=True)
    environment.globals.update(
        static=lambda path: f"/static/{path}",
        webpack_entry=lambda entry: (
            [f"/static/webpack-bundles/{name}" for name in chunks] if entry == "app" else []
        ),
    )
    shell = environment.get_template("zerver/app/index.html").render(
        LANGUAGE_CODE="en",
        color_scheme=1,
        csrf_input=Markup(
            '<input type="hidden" name="csrfmiddlewaretoken" value="__LIP_CSRF_TOKEN__">'
        ),
        default_page_params={},
        realm_name="__LIP_REALM_NAME__",
        user_profile=SimpleNamespace(realm=SimpleNamespace(name="__LIP_REALM_NAME__")),
    )
    original_params = "data-params='{}'"
    if shell.count(original_params) != 1:
        parser.error("the app template does not contain the expected page-params attribute")
    shell = shell.replace(original_params, "data-params='__LIP_PAGE_PARAMS__'")

    args.destination.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".lip-web-", dir=args.destination.parent) as staging:
        prepared = Path(staging) / "web"
        shutil.copytree(static_dir, prepared / "static")
        download_assets(prepared / "static", overlays)
        for filename in chunks:
            if not (prepared / "static" / "webpack-bundles" / filename).is_file():
                parser.error(f"the app bundle is missing {filename}")
        (prepared / "home.html").write_text(shell, encoding="utf-8")
        prepared.rename(args.destination)


if __name__ == "__main__":
    main()
