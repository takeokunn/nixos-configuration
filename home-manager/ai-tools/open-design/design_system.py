import argparse
import json
import os
import re
import shutil
import sys
from pathlib import Path

ID = re.compile(r"[a-z0-9][a-z0-9-]*")
MARKER = ".registered-by-open-design-register"
BLOCK = re.compile(r"([^{};]+)\{([^{}]*)\}")
COMMENT = re.compile(r"/\*.*?\*/", re.S)
PROPERTY = re.compile(r"(--[\w-]+)\s*:\s*([^;}]+)")
URL = re.compile(r"url\([^)]*\)")
CLASS = re.compile(r"\.[A-Za-z_][\w-]*")


def tokens_by_block(css):
    out = []
    for selector, body in BLOCK.findall(COMMENT.sub("", css)):
        props = [(n, " ".join(v.split())) for n, v in PROPERTY.findall(body)]
        if props:
            out.append((" ".join(selector.split()), props))
    return out


def design_md(name, tokens_css, components_css):
    lines = [
        f"# {name}",
        "",
        "> Category: Product",
        "> Surface: web",
        "",
        f"The existing design system of {name}. Every screen must be built from it. The values below are copied from the "
        "product's own stylesheet; none is a suggestion.",
        "",
        "## Rules",
        "",
        "- Paste `tokens.css` verbatim into the page and reference colors, fonts, sizes, radii, and spacing only through "
        "its custom properties. A color, font family, or size that is not in the tables is a deviation.",
        "- Build each element from the component classes listed below, with their markup structure. Add a new class "
        "only when no listed class fits, and compose it from the same tokens.",
        "- Keep the product's themes. Do not add a theme, a gradient, or a new accent color.",
        "- If a needed value is missing here, say so in the final message instead of inventing one.",
        "",
        "## Tokens",
        "",
    ]
    for selector, props in tokens_by_block(tokens_css):
        lines += [f"### `{selector}`", "", "| Property | Value |", "|---|---|"]
        lines += [f"| `{n}` | `{v}` |" for n, v in props]
        lines.append("")
    if components_css:
        classes = sorted(set(CLASS.findall(URL.sub("", COMMENT.sub("", components_css)))))
        lines += [
            "## Components",
            "",
            "Classes defined by the product: " + ", ".join(f"`{c}`" for c in classes) + ".",
            "",
            "The product's component stylesheet, to paste after `tokens.css`:",
            "",
            "```css",
            components_css.strip(),
            "```",
            "",
        ]
    return "\n".join(lines)


def register(args):
    if not ID.fullmatch(args.id):
        sys.exit("id must match [a-z0-9][a-z0-9-]*, the form the daemon resolves")
    root = Path(os.environ.get("OD_DATA_DIR", Path.home() / ".od")) / "design-systems"
    dest = root / args.id
    if dest.exists() and not (dest / MARKER).exists():
        sys.exit(f"{dest} exists and was not created by this command; choose another id")
    tokens_css = args.tokens.read_text()
    components_css = args.components.read_text() if args.components else ""
    if not tokens_by_block(tokens_css):
        sys.exit(f"no CSS custom property found in {args.tokens}")
    if dest.exists():
        shutil.rmtree(dest)
    dest.mkdir(parents=True)
    (dest / MARKER).write_text("")
    (dest / "metadata.json").write_text(json.dumps({"title": args.name or args.id, "category": "Product", "surface": "web", "status": "published"}))
    (dest / "tokens.css").write_text(tokens_css)
    (dest / "DESIGN.md").write_text(design_md(args.name or args.id, tokens_css, components_css))
    print(dest)


def main(argv=None):
    parser = argparse.ArgumentParser(description="Register a product's own stylesheet as an Open Design design system.")
    parser.add_argument("id")
    parser.add_argument("--tokens", type=Path, required=True, help="stylesheet holding the custom properties")
    parser.add_argument("--components", type=Path, help="stylesheet holding the component classes")
    parser.add_argument("--name")
    register(parser.parse_args(argv))


if __name__ == "__main__":
    main()
