#!/usr/bin/env python3
"""Prepare the browser shell and static assets from an extracted Zulip release."""

import argparse
import json
import shutil
from pathlib import Path
from types import SimpleNamespace

from jinja2 import Environment, FileSystemLoader, select_autoescape
from markupsafe import Markup


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("release", type=Path, help="extracted Zulip 13.3 release or equivalent build")
    parser.add_argument("destination", type=Path, help="new directory for home.html and static/")
    args = parser.parse_args()

    release = args.release.resolve(strict=True)
    manifest = json.loads((release / "webpack-stats-production.json").read_text(encoding="utf-8"))
    chunks = manifest["chunks"]["app"]
    static_dir = release / "prod-static" / "serve"
    for filename in chunks:
        if not (static_dir / "webpack-bundles" / filename).is_file():
            parser.error(f"the app bundle is missing {filename}")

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

    args.destination.mkdir(parents=True)
    shutil.copytree(static_dir, args.destination / "static")
    (args.destination / "home.html").write_text(shell, encoding="utf-8")


if __name__ == "__main__":
    main()
