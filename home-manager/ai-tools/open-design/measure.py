import argparse
import json
import os
import sys
from pathlib import Path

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
      const themed = (rule.selectorText || "").match(/data-theme="([^"]+)"/);
      if (themed) root.setAttribute("data-theme", themed[1]);
      for (const n of names) {
        const value = rule.style.getPropertyValue(n).trim();
        const resolved = getComputedStyle(root).getPropertyValue(n).trim();
        const c = resolve(resolved || value);
        const key = themed ? themed[1] : cond;
        themes[key] = themes[key] || {};
        if (c && norm(c)) themes[key][n] = norm(c);
        if (/font|family/i.test(n) && !/size|weight|style|height|spacing/i.test(n)) fonts.add(primary(value));
      }
      if (themed) root.removeAttribute("data-theme");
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

def main(argv=None):
    from playwright.sync_api import sync_playwright

    parser = argparse.ArgumentParser()
    parser.add_argument("html", type=Path)
    parser.add_argument("screenshot", type=Path)
    parser.add_argument("--tokens", type=Path, action="append", default=[], help="product stylesheet whose custom properties are the allowed colors and fonts")
    args = parser.parse_args(argv)
    for path in args.tokens:
        if not path.is_file():
            sys.exit(f"--tokens file not found: {path}")
    tokens_css = "\n".join(path.read_text() for path in args.tokens)

    with sync_playwright() as playwright:
        browser = playwright.chromium.launch(channel="chrome", headless=True)
        page = browser.new_page(viewport={"width": 1440, "height": 900}, color_scheme="light")
        page.clock.set_fixed_time("2026-12-14T00:00:00Z")
        errors = []
        page.on("console", lambda message: errors.append(message.text) if message.type == "error" else None)
        page.goto(args.html.resolve(strict=True).as_uri(), wait_until="networkidle")
        page.screenshot(path=str(args.screenshot))
        layout = page.evaluate('''() => {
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
          const clipped=[...document.querySelectorAll('body *')].filter(e=>{const s=getComputedStyle(e);return e.children.length===0 && e.textContent.trim() && e.scrollWidth>e.clientWidth+1 && (s.overflow!=='visible'||s.textOverflow==='ellipsis')}).length;
          return {overlaps:pairs.length,pairs,clipped,hOverflow:document.documentElement.scrollWidth>innerWidth};
        }''')
        page.add_script_tag(path=os.environ["OPEN_DESIGN_AXE"])
        axe = page.evaluate("async () => (await axe.run(document, {runOnly:{type:'tag',values:['wcag2a','wcag2aa','wcag21a','wcag21aa','wcag22aa']}})).violations.map(v=>({id:v.id,impact:v.impact,nodes:v.nodes.length}))")
        conformance = None
        if args.tokens:
            scratch = browser.new_page()
            scratch.set_content("<!doctype html><html><body></body></html>")
            allowed = scratch.evaluate("(css) => { const arguments_ = [css]; return (function(){ " + CONFORMANCE.replace("arguments[0]", "arguments_[0]") + " })(); }", tokens_css)
            scratch.close()
            if not any(allowed["themes"].values()):
                sys.exit("no color could be resolved from the --tokens stylesheets")
            conformance = {**page.evaluate("(allowed) => { const arguments_ = [allowed]; return (function(){ " + AUDIT.replace("arguments[0]", "arguments_[0]") + " })(); }", allowed), "allowedColors": len({c for colors in allowed["themes"].values() for c in colors}), "allowedFonts": allowed["fonts"]}
            conformance["conformant"] = not conformance["offPalette"] and not conformance["offFonts"]
        browser.close()
        print(json.dumps({**layout, "axe": axe, "consoleErrors": len(errors), **({"conformance": conformance} if conformance else {})}, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
