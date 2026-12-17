import argparse
from contextlib import contextmanager
import functools
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import json
import math
import os
import re
import sys
import threading
from urllib.parse import quote
from pathlib import Path

COMMENT_RE = re.compile(r"/\*.*?\*/", re.S)
DARK_RULE_RE = re.compile(
    r"@media[^{]*\(\s*prefers-color-scheme\s*:\s*dark\s*\)"
    r"|data-theme\s*=\s*[\"']?dark[\"']?"
    r"|(?:^|[\s,{};]|:root|html|body)\.dark(?![-\w])",
    re.I,
)
DATA_THEME_DARK_RE = re.compile(r"data-theme\s*=\s*[\"']?dark[\"']?", re.I)
BODY_DATA_THEME_DARK_RE = re.compile(r"body\s*\[\s*data-theme\s*=\s*[\"']?dark[\"']?", re.I)
CLASS_DARK_RE = re.compile(r"(?:^|[\s,{};]|:root|html|body)\.dark(?![-\w])", re.I)
BLOCKING_AXE_IMPACTS = frozenset({"serious", "critical"})
MIN_TARGET_PX = 24.0


def _strip_comments(css: str) -> str:
    return COMMENT_RE.sub("", css)


def has_dark_theme_rules(css_texts: list[str]) -> bool:
    return any(bool(DARK_RULE_RE.search(_strip_comments(css))) for css in css_texts if css)


def uses_data_theme_dark(css_texts: list[str]) -> bool:
    return any(bool(DATA_THEME_DARK_RE.search(_strip_comments(css))) for css in css_texts if css)


def uses_body_data_theme_dark(css_texts: list[str]) -> bool:
    return any(bool(BODY_DATA_THEME_DARK_RE.search(_strip_comments(css))) for css in css_texts if css)


def uses_class_dark(css_texts: list[str]) -> bool:
    return any(bool(CLASS_DARK_RE.search(_strip_comments(css))) for css in css_texts if css)


def merge_allowed_themes(light_allowed: dict, dark_allowed: dict) -> dict:
    """Merge light and prefers-color-scheme:dark CONFORMANCE theme maps while keeping per-theme separation."""
    has_dark_eval = any(bool(v) for v in dark_allowed.get("themes", {}).values())
    themes: dict[str, dict[str, str]] = {
        k: dict(v)
        for k, v in light_allowed.get("themes", {}).items()
        if not (has_dark_eval and k == "@(prefers-color-scheme: dark)")
    }
    for k, vals in dark_allowed.get("themes", {}).items():
        if not vals:
            continue
        dest_key = "@prefers-dark" if k in ("", "@(prefers-color-scheme: dark)") else k
        merged = dict(themes.get(dest_key, {}))
        merged.update(vals)
        themes[dest_key] = merged
    fonts = sorted(set(light_allowed.get("fonts", [])) | set(dark_allowed.get("fonts", [])))
    return {"themes": themes, "fonts": fonts}


def find_target_size_violations(controls: list[dict]) -> list[dict]:
    """Check WCAG 2.2 SC 2.5.8 Target Size (Minimum): >= 24x24 CSS px, or 24 px spacing exception."""
    enriched = []
    for c in controls:
        left = float(c["left"])
        top = float(c["top"])
        width = float(c["width"])
        height = float(c["height"])
        if width <= 0 or height <= 0:
            continue
        undersized = width < MIN_TARGET_PX - 0.5 or height < MIN_TARGET_PX - 0.5
        enriched.append(
            {
                "label": str(c.get("label", "control")),
                "left": left,
                "top": top,
                "right": left + width,
                "bottom": top + height,
                "width": round(width, 1),
                "height": round(height, 1),
                "cx": left + width / 2.0,
                "cy": top + height / 2.0,
                "undersized": undersized,
            }
        )

    radius = MIN_TARGET_PX / 2.0
    violations = []
    for i, a in enumerate(enriched):
        if not a["undersized"]:
            continue
        crowded = False
        for j, b in enumerate(enriched):
            if i == j:
                continue
            qx = min(max(a["cx"], b["left"]), b["right"])
            qy = min(max(a["cy"], b["top"]), b["bottom"])
            if math.hypot(a["cx"] - qx, a["cy"] - qy) < radius - 1e-6:
                crowded = True
                break
            if b["undersized"] and math.hypot(a["cx"] - b["cx"], a["cy"] - b["cy"]) < MIN_TARGET_PX - 1e-6:
                crowded = True
                break
        if crowded:
            violations.append({"label": a["label"], "width": a["width"], "height": a["height"]})
    return violations


def viewport_is_clean(v: dict, require_conformance: bool) -> bool:
    if v["overlaps"] != 0 or v["clipped"] != 0 or bool(v["hOverflow"]) or v["consoleErrors"] != 0:
        return False
    if len(v.get("targetSizeViolations", [])) != 0:
        return False
    if any(item.get("impact") in BLOCKING_AXE_IMPACTS for item in v.get("axe", [])):
        return False
    if require_conformance:
        conf = v.get("conformance")
        if not conf or not conf.get("conformant", False):
            return False
    return True


def summarize_viewports(viewports: dict[str, dict], dark_detected: bool, require_conformance: bool) -> dict:
    desktop = viewports["desktop"]
    required_keys = ["desktop", "narrow"] + (["dark"] if dark_detected else [])
    clean = all(key in viewports and viewport_is_clean(viewports[key], require_conformance) for key in required_keys)
    return {
        "overlaps": desktop["overlaps"],
        "pairs": desktop["pairs"],
        "clipped": desktop["clipped"],
        "hOverflow": desktop["hOverflow"],
        "axe": desktop["axe"],
        "consoleErrors": desktop["consoleErrors"],
        "targetSizeViolations": desktop["targetSizeViolations"],
        **({"conformance": desktop["conformance"]} if "conformance" in desktop else {}),
        "darkDetected": dark_detected,
        "viewports": viewports,
        "clean": clean,
    }


@contextmanager
def serve_directory(root_dir: Path):
    class QuietHandler(SimpleHTTPRequestHandler):
        def do_GET(self):
            if self.path.split("?", 1)[0] == "/favicon.ico" and not (root_dir / "favicon.ico").is_file():
                self.send_response(204)
                self.end_headers()
                return
            super().do_GET()

        def log_message(self, format, *args):  # noqa: A002
            return

    handler = functools.partial(QuietHandler, directory=str(root_dir))
    server = ThreadingHTTPServer(("127.0.0.1", 0), handler)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_address[1]}"
    finally:
        server.shutdown()
        server.server_close()
        thread.join(timeout=2)


NORMALIZE = '''
const ctx = document.createElement("canvas").getContext("2d", {willReadFrequently: true});
const opaque = (c) => c
  .replace(/\\s*\\/\\s*[\\d.]+%?\\s*\\)$/, ")")
  .replace(/^(rgb|hsl)a\\(([^,()]+),([^,()]+),([^,()]+),[^()]+\\)$/, "$1($2,$3,$4)");
const clear = (c) => /(,\\s*0(\\.0+)?\\s*\\)|\\/\\s*0(\\.0+)?%?\\s*\\))$/.test(c) || c === "transparent";
const norm = (c) => {
  if (clear(c)) return null;
  ctx.clearRect(0, 0, 1, 1);
  ctx.fillStyle = "#000";
  ctx.fillStyle = opaque(c);
  ctx.fillRect(0, 0, 1, 1);
  const d = ctx.getImageData(0, 0, 1, 1).data;
  return d[3] === 0 ? null : d[0] + "," + d[1] + "," + d[2];
};
const COLOR_FUNCTION = /(?:rgba?|hsla?|hwb|lab|lch|oklab|oklch|color)\\([^()]*\\)/g;
'''

CONFORMANCE = NORMALIZE + '''
return ((css) => {
  const sentinel = "rgb(1, 2, 3)";
  const probe = document.createElement("span");
  document.body.append(probe);
  const resolve = (value) => {
    probe.style.color = sentinel;
    probe.style.color = value;
    const out = getComputedStyle(probe).color;
    return out === sentinel ? null : out;
  };
  const sheet = document.createElement("style");
  sheet.textContent = css;
  document.head.append(sheet);
  const themes = {"": {}}, fonts = new Set(), root = document.documentElement;
  const primary = (list) => list.split(",")[0].trim().replace(/^["\']|["\']$/g, "").toLowerCase();
  const visit = (rules, cond) => {
    for (const rule of rules) {
      if (rule.cssRules && !rule.style) { visit(rule.cssRules, rule.conditionText ? "@" + rule.conditionText : cond); continue; }
      if (!rule.style) continue;
      const names = [...rule.style].filter((n) => n.startsWith("--"));
      if (!names.length) continue;
      const themed = (rule.selectorText || "").match(/data-theme=["']?([^"'\\]]+)["']?/i);
      const classDark = !themed && /(?:^|[\\s,}])(?::root|html|body)?\\.dark(?=$|[\\s,{.:#\\[])/i.test(rule.selectorText || "");
      if (themed) { root.setAttribute("data-theme", themed[1]); document.body.setAttribute("data-theme", themed[1]); }
      if (classDark) { root.classList.add("dark"); document.body.classList.add("dark"); }
      for (const n of names) {
        const value = rule.style.getPropertyValue(n).trim();
        const resolved = getComputedStyle(probe).getPropertyValue(n).trim() || getComputedStyle(document.body).getPropertyValue(n).trim() || getComputedStyle(root).getPropertyValue(n).trim();
        const c = resolve(resolved || value);
        const key = themed ? themed[1] : (classDark ? "class-dark" : cond);
        themes[key] = themes[key] || {};
        if (c && norm(c)) themes[key][n] = norm(c);
        if (/font|family/i.test(n) && !/size|weight|style|height|spacing/i.test(n)) fonts.add(primary(value));
      }
      if (themed) { root.removeAttribute("data-theme"); document.body.removeAttribute("data-theme"); }
      if (classDark) { root.classList.remove("dark"); document.body.classList.remove("dark"); }
    }
  };
  visit(sheet.sheet.cssRules, "");
  sheet.remove(); probe.remove();
  return {themes, fonts: [...fonts]};
})(arguments[0]);
'''

AUDIT = NORMALIZE + '''
return ((allowed) => {
  const fonts = new Set(allowed.fonts);
  const seen = [], offFonts = new Map();
  const label = (e) => e.tagName.toLowerCase() + (typeof e.className === "string" && e.className.trim() ? "." + e.className.trim().split(/\\s+/)[0] : "");
  const note = (map, key, e) => { const v = map.get(key) || {count: 0, sample: label(e)}; v.count++; map.set(key, v); };
  const check = (value, e) => {
    for (const c of value.match(COLOR_FUNCTION) || []) { const k = norm(c); if (k) seen.push([c, k, e]); }
  };
  for (const e of [document.documentElement, document.body, ...document.body.querySelectorAll("*")]) {
    if (getComputedStyle(e).display !== "contents" && !e.checkVisibility({visibilityProperty: true})) continue;
    for (const pseudo of [null, "::before", "::after"]) {
      const s = getComputedStyle(e, pseudo);
      if (pseudo && s.content === "none") continue;
      const hasText = pseudo ? true : e.matches("input,textarea,select") || [...e.childNodes].some((n) => n.nodeType === 3 && n.textContent.trim());
      check(s.backgroundColor, e);
      check(s.backgroundImage, e);
      if (hasText) check(s.color, e);
      for (const side of ["Top", "Right", "Bottom", "Left"]) if (parseFloat(s["border" + side + "Width"]) > 0 && s["border" + side + "Style"] !== "none") check(s["border" + side + "Color"], e);
      if (parseFloat(s.outlineWidth) > 0 && s.outlineStyle !== "none") check(s.outlineColor, e);
      check(s.boxShadow, e);
      check(s.textShadow, e);
      check(s.filter, e);
      check(s.caretColor, e);
      if (e instanceof SVGElement) { check(s.stopColor, e); check(s.floodColor, e); }
      if (hasText && s.textDecorationLine !== "none") check(s.textDecorationColor, e);
      if (e instanceof SVGElement) { if (s.fill !== "none") check(s.fill, e); if (s.stroke !== "none") check(s.stroke, e); }
      if (hasText && fonts.size) {
        const first = s.fontFamily.split(",")[0].trim().replace(/^["\']|["\']$/g, "").toLowerCase();
        if (!fonts.has(first)) note(offFonts, first, e);
      }
    }
  }
  const base = allowed.themes[""];
  const names = Object.keys(allowed.themes).filter((k) => k !== "");
  const sets = (names.length ? ["", ...names] : [""]).map((k) => new Set(k === ""
    ? Object.values(base)
    : [...Object.entries(base).filter(([n]) => !(n in allowed.themes[k])).map(([, c]) => c), ...Object.values(allowed.themes[k])]));
  let best = null;
  for (const set of sets) {
    const off = new Map();
    for (const [c, k, e] of seen) if (!set.has(k)) note(off, c, e);
    const total = [...off.values()].reduce((n, v) => n + v.count, 0);
    if (!best || total < best.total) best = {off, total};
  }
  const offColors = best.off;
  const list = (m) => [...m].map(([value, v]) => ({value, ...v})).sort((a, b) => b.count - a.count);
  return {offPalette: list(offColors), offFonts: list(offFonts)};
})(arguments[0]);
'''

LAYOUT_AND_CONTROLS_JS = '''() => {
  const isSrOnly = (e, s, r) => {
    if (s.clip === 'rect(0px, 0px, 0px, 0px)' || s.clipPath === 'inset(50%)') return true;
    if (r.width <= 2 && r.height <= 2 && (parseFloat(s.opacity) === 0 || s.overflow !== 'visible' || s.overflowX !== 'visible' || s.overflowY !== 'visible' || s.clip !== 'auto' || (s.clipPath && s.clipPath !== 'none'))) return true;
    return false;
  };
  const clip = (r, e) => {
    let x1=Math.max(0,r.left), y1=Math.max(0,r.top), x2=Math.min(innerWidth,r.right), y2=Math.min(innerHeight,r.bottom);
    for (let p=e; p; p=p.parentElement) {
      const s=getComputedStyle(p), b=p.getBoundingClientRect();
      if (s.overflowX !== 'visible') {x1=Math.max(x1,b.left); x2=Math.min(x2,b.right)}
      if (s.overflowY !== 'visible') {y1=Math.max(y1,b.top); y2=Math.min(y2,b.bottom)}
    }
    return {left:x1,top:y1,right:x2,bottom:y2};
  };
  const items=[];
  const walker=document.createTreeWalker(document.body,NodeFilter.SHOW_TEXT);
  while(walker.nextNode()) {
    const node=walker.currentNode, e=node.parentElement, s=getComputedStyle(e);
    if (!node.textContent.trim() || s.visibility==='hidden' || s.display==='none') continue;
    if (isSrOnly(e, s, e.getBoundingClientRect())) continue;
    const r=document.createRange(); r.selectNodeContents(node);
    for(const box of r.getClientRects()) {const b=clip(box,e); if(b.right-b.left>2 && b.bottom-b.top>2) items.push({e,b,label:node.textContent.trim().slice(0,30)});}
  }
  for(const e of document.querySelectorAll('img,svg,canvas')) {
    if(e.closest('svg') && e.tagName.toLowerCase()!=='svg') continue;
    const s=getComputedStyle(e); if(s.visibility==='hidden'||s.display==='none') continue;
    const b=clip(e.getBoundingClientRect(),e); if(b.right-b.left>2&&b.bottom-b.top>2) items.push({e,b,label:e.tagName});
  }
  const pairs=[];
  for(let i=0;i<items.length;i++) for(let j=i+1;j<items.length;j++) {
    const a=items[i],c=items[j]; if(a.e===c.e||a.e.contains(c.e)||c.e.contains(a.e)) continue;
    if(Math.min(a.b.right,c.b.right)-Math.max(a.b.left,c.b.left)>0 && Math.min(a.b.bottom,c.b.bottom)-Math.max(a.b.top,c.b.top)>0) pairs.push([a.label,c.label]);
  }
  const clipped=[...document.querySelectorAll('body *')].filter(e=>{
    const s=getComputedStyle(e);
    if (isSrOnly(e, s, e.getBoundingClientRect())) return false;
    return e.children.length===0 && e.textContent.trim() && e.scrollWidth>e.clientWidth+1 && (s.overflow!=='visible'||s.textOverflow==='ellipsis');
  }).length;
  const selector = 'a[href],button,input:not([type="hidden"]),select,textarea,summary,[role="button"],[role="link"],[role="tab"],[role="checkbox"],[role="switch"],[role="menuitem"],[role="radio"],[role="option"]';
  const controls = [];
  for (const e of document.querySelectorAll(selector)) {
    if (e.disabled || e.getAttribute('aria-disabled') === 'true') continue;
    const s = getComputedStyle(e);
    if (s.display === 'contents' || s.pointerEvents === 'none' || !e.checkVisibility({visibilityProperty: true})) continue;
    const r = e.getBoundingClientRect();
    if (r.width <= 0 || r.height <= 0 || isSrOnly(e, s, r)) continue;
    const proseBlock = e.matches('a[href]') && s.display === 'inline' && !e.closest('nav,[role="navigation"]')
      ? e.closest('p,li,dd,blockquote,td,figcaption')
      : null;
    if (proseBlock) {
      const clone = proseBlock.cloneNode(true);
      for (const ctrl of clone.querySelectorAll('a[href],button,input,select,textarea')) ctrl.remove();
      const nonLinkLen = (clone.textContent || '').replace(/[|\\s/•·,.;:!?()-]+/g, '').length;
      if (nonLinkLen >= 8) continue;
    }
    const lbl = (e.getAttribute('aria-label') || e.textContent || e.tagName).trim().slice(0, 30) || e.tagName.toLowerCase();
    controls.push({label: lbl, left: r.left, top: r.top, width: r.width, height: r.height});
  }
  const cssTexts = [...document.querySelectorAll('style')].map(s => s.textContent || '');
  const collectSheet = (sh, seen) => {
    if (!sh || seen.has(sh)) return;
    seen.add(sh);
    try {
      for (const r of sh.cssRules) {
        cssTexts.push(r.cssText);
        if (r.styleSheet) collectSheet(r.styleSheet, seen);
      }
    } catch (_) {}
  };
  const seenSheets = new Set();
  for (const sheet of document.styleSheets) collectSheet(sheet, seenSheets);
  const bg = getComputedStyle(document.body).backgroundColor + '|' + getComputedStyle(document.documentElement).backgroundColor;
  return {
    layout: {overlaps:pairs.length,pairs,clipped,hOverflow:document.documentElement.scrollWidth>innerWidth},
    controls,
    cssTexts,
    bg,
  };
}'''


def parse_args(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("html", type=Path)
    parser.add_argument("screenshot", type=Path)
    parser.add_argument("--narrow-screenshot", type=Path, default=None)
    parser.add_argument("--dark-screenshot", type=Path, default=None)
    parser.add_argument(
        "--tokens",
        type=Path,
        action="append",
        default=[],
        help="product stylesheet whose custom properties are the allowed colors and fonts",
    )
    return parser.parse_args(argv)


def extract_allowed(browser, tokens_css: str) -> dict:
    eval_expr = "(css) => { const arguments_ = [css]; return (function(){ " + CONFORMANCE.replace("arguments[0]", "arguments_[0]") + " })(); }"
    p_light = browser.new_page(color_scheme="light")
    p_light.set_content("<!doctype html><html><body></body></html>")
    light_allowed = p_light.evaluate(eval_expr, tokens_css)
    p_light.close()

    p_dark = browser.new_page(color_scheme="dark")
    p_dark.set_content("<!doctype html><html><body></body></html>")
    dark_allowed = p_dark.evaluate(eval_expr, tokens_css)
    p_dark.close()

    return merge_allowed_themes(light_allowed, dark_allowed)


def measure_page(
    browser,
    url: str,
    width: int,
    height: int,
    scheme: str,
    screenshot_path: Path | None,
    allowed,
    force_data_theme: bool = False,
    force_body_data_theme: bool = False,
    force_class_dark: bool = False,
):
    page = browser.new_page(viewport={"width": width, "height": height}, color_scheme=scheme)
    page.clock.set_fixed_time("2026-12-14T00:00:00Z")
    errors = []
    page.on("console", lambda message: errors.append(message.text) if message.type == "error" else None)
    page.goto(url, wait_until="networkidle")
    if force_data_theme or force_class_dark:
        page.evaluate(
            "() => { const s = document.createElement('style'); s.setAttribute('data-od-no-transition', ''); s.textContent = '*,*::before,*::after{transition:none!important;animation:none!important}'; document.head.append(s); }"
        )
    if force_data_theme:
        page.evaluate(
            "(bodyToo) => { document.documentElement.setAttribute('data-theme', 'dark'); if (bodyToo || document.body.hasAttribute('data-theme')) document.body.setAttribute('data-theme', 'dark'); }",
            force_body_data_theme,
        )
    if force_class_dark:
        page.evaluate(
            "() => { document.documentElement.classList.remove('light'); document.documentElement.classList.add('dark'); document.body.classList.remove('light'); document.body.classList.add('dark'); }"
        )
    if force_data_theme or force_class_dark:
        page.evaluate("() => { void document.documentElement.offsetHeight; }")
    if screenshot_path is not None:
        screenshot_path.parent.mkdir(parents=True, exist_ok=True)
        page.screenshot(path=str(screenshot_path))
    info = page.evaluate(LAYOUT_AND_CONTROLS_JS)
    page.add_script_tag(path=os.environ["OPEN_DESIGN_AXE"])
    axe = page.evaluate(
        "async () => (await axe.run(document, {runOnly:{type:'tag',values:['wcag2a','wcag2aa','wcag21a','wcag21aa','wcag22aa']}})).violations.map(v=>({id:v.id,impact:v.impact,nodes:v.nodes.length}))"
    )
    result = {
        **info["layout"],
        "axe": axe,
        "consoleErrors": len(errors),
        "targetSizeViolations": find_target_size_violations(info["controls"]),
    }
    if allowed is not None:
        conformance = {
            **page.evaluate(
                "(allowed) => { const arguments_ = [allowed]; return (function(){ "
                + AUDIT.replace("arguments[0]", "arguments_[0]")
                + " })(); }",
                allowed,
            ),
            "allowedColors": len({c for colors in allowed["themes"].values() for c in colors.values()}),
            "allowedFonts": allowed["fonts"],
        }
        conformance["conformant"] = not conformance["offPalette"] and not conformance["offFonts"]
        result["conformance"] = conformance
    page.close()
    return result, info["cssTexts"], info["bg"]


def main(argv=None) -> None:
    from playwright.sync_api import sync_playwright

    args = parse_args(argv)
    for path in args.tokens:
        if not path.is_file():
            sys.exit(f"--tokens file not found: {path}")
    tokens_css = "\n".join(path.read_text() for path in args.tokens)
    html_resolved = args.html.resolve(strict=True)

    with serve_directory(html_resolved.parent) as base_url, sync_playwright() as playwright:
        url = f"{base_url}/{quote(html_resolved.name)}"
        browser = playwright.chromium.launch(channel="chrome", headless=True)
        allowed = None
        if args.tokens:
            allowed = extract_allowed(browser, tokens_css)
            if not any(allowed["themes"].values()):
                browser.close()
                sys.exit("no color could be resolved from the --tokens stylesheets")

        desktop, page_css, light_bg = measure_page(browser, url, 1440, 900, "light", args.screenshot, allowed)
        narrow, _, _ = measure_page(browser, url, 390, 844, "light", args.narrow_screenshot, allowed)
        all_css = [*page_css, tokens_css]
        dark_detected = has_dark_theme_rules(all_css)
        viewports = {"desktop": desktop, "narrow": narrow}
        if dark_detected:
            dark, _, dark_bg = measure_page(browser, url, 1440, 900, "dark", args.dark_screenshot, allowed)
            want_dt = uses_data_theme_dark(all_css)
            want_body_dt = uses_body_data_theme_dark(all_css)
            want_cls = uses_class_dark(all_css)
            if dark_bg == light_bg and (want_dt or want_cls):
                dark, _, _ = measure_page(
                    browser,
                    url,
                    1440,
                    900,
                    "dark",
                    args.dark_screenshot,
                    allowed,
                    force_data_theme=want_dt,
                    force_body_data_theme=want_body_dt,
                    force_class_dark=want_cls,
                )
            viewports["dark"] = dark
        browser.close()

    summary = summarize_viewports(viewports, dark_detected, require_conformance=bool(args.tokens))
    print(json.dumps(summary, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
